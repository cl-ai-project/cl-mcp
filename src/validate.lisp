;;;; src/validate.lisp

(defpackage #:cl-mcp/src/validate
  (:use #:cl)
  (:import-from #:cl-mcp/src/source-lexer #:mask-script-header)
  (:import-from #:cl-mcp/src/fs
                #:fs-read-file
                #:fs-resolve-read-path
                #:fs-window-start)
  ;; The edit tools' parser itself, not the hook fs installs at load time:
  ;; a direct dependency so the verdict is there in any image that has this
  ;; file, not only when lisp-edit-form-core happened to load first.
  (:import-from #:cl-mcp/src/lisp-edit-form-core
                #:%file-unparseable-by-edit-tools-p
                #:%resolve-named-readtable
                #:%nonstandard-readtable-p)
  (:import-from #:cl-mcp/src/paren-diagnostics
                #:*repair-lines-limit*
                #:diagnose-delimiters
                #:format-delimiter-diagnosis
                #:format-overwrite-recovery
                #:next-top-level-hint-line
                #:unreadable-dispatch-position
                #:format-misplaced-comma
                #:format-unreadable-dispatch)
  (:import-from #:cl-mcp/src/cst
                #:text-reached-in-readtable)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result #:text-content
                #:arg-validation-error #:json-bool)
  (:import-from #:cl-mcp/src/tools/define-tool
                #:define-tool)
  (:import-from #:cl-mcp/src/utils/paths
                #:native-path-namestring)
  (:import-from #:cl-mcp/src/source-reader
                #:source-read)
  (:import-from #:cl-mcp/src/utils/lenient-read
                #:call-with-lenient-packages)
  (:import-from #:cl-mcp/src/utils/sanitize
                #:sanitize-error-message)
  (:import-from #:cl-mcp/src/utils/nesting
                #:lisp-too-deep-p
                #:+max-lisp-nesting+)
  (:export #:lisp-check-parens
           #:*check-parens-max-bytes*))

(in-package #:cl-mcp/src/validate)

(defparameter *check-parens-max-bytes* (* 2 1024 1024)
  "Maximum number of characters lisp-check-parens will scan in one call.")

(defun %maybe-add-lisp-edit-guidance (result kind &key overwritable false-positive no-tool)
  "Attach machine-readable remediation hints for broken Lisp delimiters.
The default next step is lisp-edit-form, which repairs and writes a form.
When OVERWRITABLE -- the file was judged by the edit tools' own parser (the
same verdict fs-write-file's guard uses) to require a whole-file repair --
the structural tools cannot reach the broken form, so the next
step is the overwrite path: lisp-read-file (raw mode) to confirm the line,
fs-read-file for the exact full text, apply the fix, fs-write-file with
allow_unparseable_overwrite. Keying this on the parser rather than on the
scan keeps the three tools' verdicts consistent: a file that parses (a
symbol such as a[b), fails for a reader-level reason (#?), or was only
read in part never receives an instruction the guard would then refuse.
When FALSE-POSITIVE -- that parser accepts the input -- only next_tool is
set (lisp-edit-form can still edit the file); no fix_code or required_args,
since they would name a fix for input that needs none. When NO-TOOL -- a
delimiter-broken file outside the project root, which neither fs-write-file
nor the structural tools can touch -- nothing is set: the prose is the
whole answer, and a next_tool would only send the caller into a loop."
  (when (and (not no-tool)
             (or overwritable
                 (member kind '("extra-close" "mismatch" "unclosed"
                                "unclosed-string" "unclosed-block-comment")
                         :test #'string=)))
    (cond
      (overwritable
       (setf (gethash "fix_code" result) "overwrite_with_allow_unparseable"
             (gethash "next_tool" result) "fs-write-file"
             (gethash "required_args" result)
             (vector "path" "content" "allow_unparseable_overwrite")))
      (false-positive
       (setf (gethash "next_tool" result) "lisp-edit-form"))
      (t
       (setf (gethash "fix_code" result) "use_lisp_edit_form"
             (gethash "next_tool" result) "lisp-edit-form"
             (gethash "required_args" result)
             (vector "file_path" "form_type" "form_name" "operation" "content")))))
  result)

(defun %custom-readtable-p (text)
  "Return T if TEXT contains a named-readtable activation.
When a custom readtable is active, the standard CL reader would produce
false-positive reader errors on valid custom syntax."
  (not (null (search "in-readtable" text))))

(defun %parens-reading-withheld-p (text)
  "Return T when TEXT's parens must not be read with standard syntax for the
reparent note (issue #183): the reader reaches a top-level IN-READTABLE form
(TEXT-REACHED-IN-READTABLE) whose readtable changes the syntax. The policy is
lisp-edit-form's (%NONSTANDARD-READTABLE-P), so the two tools describe the same
conflict: :standard, or any readtable that reads like it, keeps the note. A
designator that does not resolve here is treated as nonstandard -- nothing
says its parens mean what the standard reader thinks."
  (let ((designator (text-reached-in-readtable text)))
    (and designator
         (or (null (ignore-errors (%resolve-named-readtable designator)))
             (ignore-errors (%nonstandard-readtable-p designator)))
         t)))

(defun %project-root-truename ()
  "Return the project root as a resolved directory pathname, or NIL when it is
unset or does not exist. Both sides of a containment test must be resolved:
FS-RESOLVE-READ-PATH returns a truename, and a project root that is itself a
symlink (macOS /tmp, a git worktree) would otherwise never contain it."
  (let ((root cl-mcp/src/project-root:*project-root*))
    (and root
         (ignore-errors
          (uiop:ensure-directory-pathname
           (truename (uiop:ensure-directory-pathname root)))))))

(defun %under-project-root-p (path)
  "Return T when PATH resolves to a file under the project root, i.e. one that
fs-write-file could rewrite. A file elsewhere on the read allow-list (another
ASDF system's source) can be checked but not overwritten, so it must not be
sent to the overwrite path."
  (let ((root (%project-root-truename)))
    (and root
         (ignore-errors (uiop:subpathp (fs-resolve-read-path path) root))
         t)))

(defun %code-verdict (text)
  "Return :PARSED when the editing tools' reader accepts inline TEXT (so a
scan verdict against it is a false positive), else :UNPARSED. The same
question %FILE-UNPARSEABLE-BY-EDIT-TOOLS-P answers for a file, asked of a
snippet: *read-eval* stays off and unknown packages are stubbed, as in the
edit tools."
  (multiple-value-bind (nodes swallowed)
      (ignore-errors (cl-mcp/src/cst:parse-top-level-forms text))
    (declare (ignore nodes))
    ;; IGNORE-ERRORS returns the condition as its second value on failure,
    ;; and PARSE-TOP-LEVEL-FORMS returns a swallowed error there on success
    ;; of its lenient pass: either way a non-NIL second value means "did not
    ;; read cleanly".
    (if swallowed :unparsed :parsed)))

(defun %truncate-message (condition)
  "Extract CONDITION's message for the client: SBCL stream representations
and the trailing \"Stream:\" section are removed (SANITIZE-ERROR-MESSAGE),
then the text is truncated to 200 characters."
  (let ((msg (sanitize-error-message (princ-to-string condition))))
    (if (> (length msg) 200)
        (concatenate 'string (subseq msg 0 197) "...")
        msg)))

(defun %try-reader-check (text base-offset)
  "Attempt to fully read TEXT as the editing tools read a file (SOURCE-READ:
standard syntax, #. read but never evaluated, missing packages stubbed).
Returns a plist with reader error info if a genuine syntax error is detected,
or NIL if the text is clean (or if checking is skipped for known safe reasons).

Plist keys when non-nil: :KIND \"reader-error\", :MESSAGE string,
:OFFSET integer, :LINE integer-or-nil, :COLUMN integer-or-nil.

After checking the nesting limit, skip the reader when TEXT contains \"in-readtable\",
because the standard CL reader does not know about custom readtables and would
produce false positives on valid custom syntax (e.g. cl-interpol #?\"...\").

Also returns NIL for package-not-found errors: a missing package is not a
syntax error in the file itself."
  ;; The reader recurses once per level, and an exhausted stack can take the
  ;; server down with it: text this deep is reported, not read.
  (when (lisp-too-deep-p text)
    (return-from %try-reader-check
      (list :kind    "reader-error"
            :message (format nil "nested more than ~D levels deep; not read"
                             +max-lisp-nesting+)
            :offset  base-offset
            :line    nil
            :column  nil)))
  ;; The nesting limit precedes readtable selection in the parser too.
  (when (%custom-readtable-p text)
    (return-from %try-reader-check nil))
  (with-input-from-string (stream text)
    (handler-case
        (let ((*read-eval* nil))
          ;; The editing tools' reader: #., #S and SBCL's character names
          ;; read as they do, so this verdict and theirs agree.
          ;; Stubs for missing packages, as the editing tools read, so the
          ;; check goes on past them.
          (call-with-lenient-packages
           (lambda ()
             (loop (when (eq :eof (source-read stream nil :eof)) (return nil))))))
      (reader-error (e)
        ;; SB-INT:SIMPLE-READER-PACKAGE-ERROR is a subtype of both
        ;; reader-error and package-error in SBCL, so it arrives here
        ;; before the package-error clause below can fire.
        ;; Treat it the same way: a missing package is not a file syntax error.
        (when (typep e 'package-error)
          (return-from %try-reader-check nil))
        (let* ((pos       (or (ignore-errors (file-position stream)) 0))
               (safe-pos  (min pos (length text)))
               (pre       (subseq text 0 safe-pos))
               (line      (1+ (count #\Newline pre)))
               (nl-pos    (position #\Newline pre :from-end t))
               (col-start (or nl-pos -1))
               (col       (- safe-pos col-start)))
          (list :kind    "reader-error"
                :message (%truncate-message e)
                :offset  (+ base-offset pos)
                :line    line
                :column  col)))
      (end-of-file (e)
        ;; end-of-file is NOT a subtype of reader-error in SBCL.
        ;; Capture stream position to give an accurate error location.
        (declare (ignore e))
        (let* ((pos      (or (ignore-errors (file-position stream)) (length text)))
               (safe-pos (min pos (length text)))
               (pre      (subseq text 0 safe-pos))
               (line     (1+ (count #\Newline pre)))
               (nl-pos   (position #\Newline pre :from-end t))
               (col      (- safe-pos (or nl-pos -1))))
          (list :kind    "reader-error"
                :message "unexpected end of file while reading"
                :offset  (+ base-offset pos)
                :line    line
                :column  col)))
      (package-error (e)
        ;; Package-not-found is not a syntax error in the file.
        ;; Return NIL to avoid false positives on valid files that reference
        ;; packages not loaded in the current image.
        (declare (ignore e))
        nil)
      (error (e)
        ;; Catch-all for unexpected non-reader errors.
        ;; Report without position since we have no reliable stream position.
        (list :kind    "reader-error"
              :message (%truncate-message e)
              :offset  base-offset
              :line    nil
              :column  nil)))))

(defun %fix->hash (fix)
  "Convert one fix plist from REPAIR-LINE-DIFFERENCES into a string-keyed
hash. ADDED and REMOVED are the gross edit counts; DELTA is their
difference, so a relocation (\")(a\" -> \"(a)\") is not mistaken for a no-op
by a client reading only delta. COLUMN is the 1-based column of the first
change, REMOVED_COLUMNS the columns of the \")\" a removal drops (so a
client can tell which one on a line holding several), BEFORE_COMMENT says
the change goes before a trailing ; comment, TRUNCATED says
ORIGINAL/REPAIRED were cut to 120 characters and so are descriptive, not
text to write back, and CRLF says the line ends in CRLF (ORIGINAL/REPAIRED
are shown without the carriage return, so REPAIRED is not the line to write
back either)."
  (let ((h (make-hash-table :test #'equal)))
    (setf (gethash "line" h) (getf fix :line)
          (gethash "original" h) (getf fix :original)
          (gethash "repaired" h) (getf fix :repaired)
          (gethash "delta" h) (getf fix :delta)
          (gethash "added" h) (getf fix :added 0)
          (gethash "removed" h) (getf fix :removed 0)
          (gethash "column" h) (getf fix :column)
          (gethash "removed_columns" h) (coerce (getf fix :removed-columns) 'vector)
          (gethash "before_comment" h) (json-bool (getf fix :before-comment))
          (gethash "truncated" h) (json-bool (getf fix :truncated))
          (gethash "crlf" h) (json-bool (getf fix :crlf)))
    h))

(defun %window-start (path offset)
  "Return two values for the window of PATH that begins at character OFFSET:
the number of newlines before it and the number of characters between the
last of those newlines (or the start of the file) and the window, as
FS-WINDOW-START measures them -- the file is opened only through the fs
layer, under the same read policy as the slice itself. A failure reported at
window line L, column C is at file line L + newlines and, on the first window
line only, column C + that character count. Returns (VALUES 0 0) for OFFSET 0
or when the prefix cannot be read."
  (if (or (null offset) (zerop offset))
      (values 0 0)
      (handler-case (fs-window-start path offset)
        (error () (values 0 0)))))

(defun %file-line (line window-start)
  "Translate window-relative LINE (1-based) to a file line using WINDOW-START,
the (newlines characters) list built from %WINDOW-START. NIL stays NIL."
  (and line (+ line (first window-start))))

(defun %file-column (line column window-start)
  "Translate window-relative COLUMN on window LINE to a file column. Only the
window's first line begins mid-line; every later line starts where the file's
does, so only there the characters before the window are added."
  (and column
       (if (eql line 1)
           (+ column (second window-start))
           column)))

(defun %reader-repair-guidance (result path text)
  "Suggest a repair for a whole project file only if the overwrite guard agrees."
  (when (%under-project-root-p path)
    (let* ((source (fs-resolve-read-path path))
           (reason (nth-value 1 (ignore-errors
                                  (%file-unparseable-by-edit-tools-p source text)))))
      (when (member reason '(:unreadable-dispatch :misplaced-comma :nesting-limit))
        (let ((diagnosis
                (when (eq reason :unreadable-dispatch)
                  ;; The reader stopped after the #. Point at the # itself.
                  (multiple-value-bind (line column sub-char) (unreadable-dispatch-position text)
                    (when line
                      (let ((pos (gethash "position" result)))
                        (setf (gethash "line" pos) line
                              (gethash "column" pos) column
                              (gethash "offset" pos)
                              (+ (loop with start = 0
                                       repeat (1- line)
                                       do (setf start (1+ (position #\Newline text :start start)))
                                       finally (return start))
                                 (1- column))))
                      (format-unreadable-dispatch line column sub-char))))))
          (setf (gethash "diagnosis_text" result)
                (format nil "~@[~A ~]~A Rewrite it whole with fs-write-file (path=~S, ~
                             allow_unparseable_overwrite=true), reading the exact ~
                             bytes with fs-read-file first."
                        diagnosis
                        (if (eq reason :misplaced-comma)
                            (format-misplaced-comma)
                            "No structural edit of this file is possible.")
                        (native-path-namestring
                         (uiop:enough-pathname source (%project-root-truename)))))
          (%maybe-add-lisp-edit-guidance result "reader-error" :overwritable t))))))

(defun lisp-check-parens (&key path code offset limit)
  "Check balanced parentheses/brackets in CODE or PATH slice.
Also checks for reader errors (e.g. unknown dispatch characters) even when
parentheses are balanced, reading as the editing tools do (#. unevaluated).
Returns a hash table with key \"ok\" and, when not ok, \"kind\", and
either \"expected\"/\"found\" (delimiter mismatch) or \"message\" (reader error),
plus a \"position\" hash with \"line\", \"column\", \"offset\" (absent for
\"too-large\", where nothing was scanned).
Delimiter failures also carry \"likely_fixes\" (vector of line/original/
repaired/delta/added/removed/column/removed_columns/before_comment/truncated
hashes inferred by parinfer, capped at *REPAIR-LINES-LIMIT* entries with the
rest counted in \"likely_fixes_omitted\"; \"original\" and \"repaired\" are
cut to 120 characters plus \"...\" and are then descriptive, not text to
write back, which \"truncated\" flags),
\"next_top_level_line\" when a later top-level form was swallowed, and
\"diagnosis_text\" (the guidance the MCP summary appends; not part of the
MCP payload).
For a PATH that fails the scan, the file is also parsed with the editing
tools' own reader (the verdict fs-write-file's overwrite guard uses): a file
it accepts makes the scan a false positive, so the text says so first and no
fix, field or instruction is attached; a file that fails on a delimiter no
readtable can fix gets the overwrite path as its next step. A window into a
file (OFFSET, or a LIMIT with input remaining) is diagnosed for its kind only;
it carries a \"window\" hash (offset, length, first_line), its line and column
are translated to the file's with %WINDOW-START, and a reader error found in
it is flagged in \"diagnosis_text\" as a likely artifact of the window."
  (when (and path code)
    (error "Provide either PATH or CODE, not both"))
  (when (and (null path) (null code))
    (error "Either PATH or CODE is required"))
  (when (and offset (< offset 0))
    (error "offset must be non-negative"))
  (when (and limit (< limit 0))
    (error "limit must be non-negative"))
  (let* ((truncated nil)
         (remaining nil)
         (text (or code
                   (multiple-value-bind (slice truncated-p file-length remaining-p)
                       (fs-read-file path :offset offset :limit limit)
                     (declare (ignore file-length))
                     (setf truncated truncated-p
                           remaining remaining-p)
                     slice)))
         (base-off (or offset 0))
         ;; A window into a file (an offset, or a limit the file filled with
         ;; input still remaining) is a prefix like a truncated read: a slice
         ;; of a valid file looks unbalanced, so no repair hint may be built
         ;; from it.
         (partial (and path
                       (or (plusp base-off)
                           (and limit (= (length text) limit) remaining))))
         ;; Where the window starts in the file (newlines before it, characters
         ;; since the last one), so every line and column below is the file's.
         (window-start (if (and path (plusp base-off))
                           (multiple-value-list (%window-start path base-off))
                           (list 0 0))))
    ;; A read cut at the fs cap is a prefix of the file: a verdict on it would
    ;; describe text the file does not end with, so it is reported as too
    ;; large rather than diagnosed. No "position": nothing was scanned.
    (when (or truncated (> (length text) *check-parens-max-bytes*))
      (let ((h (make-hash-table :test #'equal)))
        (setf (gethash "ok" h) nil
              (gethash "kind" h) "too-large"
              (gethash "expected" h) nil
              (gethash "found" h) nil)
        (return-from lisp-check-parens h)))
    ;; A window starting later can begin with #! in ordinary source.
    (when (zerop base-off)
      (setf text (mask-script-header text)))
    (let* ((diagnosis (let ((d (diagnose-delimiters text :base-offset base-off)))
                        ;; Suppress the standard-syntax reparenting diagnostic
                        ;; when the reader reaches a custom readtable, where a
                        ;; reader macro may consume parentheses as data.
                        (if (and (getf d :reparented) (%parens-reading-withheld-p text))
                            (list* :reparented nil d)
                            d)))
           ;; The reader check only matters when the delimiters balance.
           (reader-info (and (getf diagnosis :ok) (%try-reader-check text base-off))))
      (destructuring-bind (&key ok kind expected found
                                (offset base-off) (line 1) (column 1)
                                likely-fixes
                           &allow-other-keys)
          diagnosis
        (let ((h (make-hash-table :test #'equal)))
          (when partial
            ;; For a client that reads the payload and never the text: the
            ;; verdict below describes this window, not the whole file.
            (setf (gethash "window" h)
                  (make-ht "offset" base-off
                           "length" (length text)
                           "first_line" (1+ (first window-start)))))
          (cond
            ((not ok)
             ;; Paren error takes priority
             (setf (gethash "ok" h) nil
                   (gethash "kind" h) kind
                   (gethash "expected" h) expected
                   (gethash "found" h) found)
             (let ((pos (make-hash-table :test #'equal)))
               (setf (gethash "offset" pos) offset
                     (gethash "line" pos) (%file-line line window-start)
                     (gethash "column" pos) (%file-column line column window-start))
               (setf (gethash "position" h) pos))
             ;; The next-step hint and the wording rest on the verdict the
             ;; fs-write-file guard itself gives (the edit tools' parser),
             ;; never on the scan alone, and never for a window. It is
             ;; computed before any text, because a file that parser accepts
             ;; must not receive a likely fix or an instruction at all.
             (multiple-value-bind (overwritable verdict editable-prefix)
                 (cond ((and path (not partial))
                        (ignore-errors
                         (%file-unparseable-by-edit-tools-p
                          (fs-resolve-read-path path) text)))
                       ;; Inline code gets the same reader check: a snippet
                       ;; the editing reader accepts (such as the symbol
                       ;; a]) must not be told to change anything.
                       ((null path) (values nil (%code-verdict text) nil)))
               (let ((false-positive (eq verdict :parsed))
                     (overwrite-hint (and overwritable (%under-project-root-p path))))
                 (when false-positive
                   ;; Marked in the payload too, for a client that reads
                   ;; kind/next_tool and never the text.
                   (setf (gethash "false_positive" h) t))
                 ;; The summary's next-step sentence, built here where the
                 ;; parser's verdict and the project root are known: the
                 ;; path is given relative to the root because that is the
                 ;; only form fs-write-file accepts, and a file whose forms
                 ;; before the breakage were parsed is not called unlocatable.
                 ;; A file outside the project root with no locatable forms
                 ;; requires a repair outside cl-mcp.
                 (when (and overwritable (not overwrite-hint))
                   (setf (gethash "guidance_text" h)
                         (format nil ". The file does not parse, and it is outside the ~
                                      project root, so fs-write-file cannot rewrite it ~
                                      and lisp-edit-form cannot locate any form in it; ~
                                      fix it outside cl-mcp.")))
                 (when overwrite-hint
                   (setf (gethash "guidance_text" h)
                         (format nil ". The file does not parse~:[, so lisp-edit-form ~
                                      and lisp-patch-form cannot locate any form in ~
                                      it~; past its broken form (the forms before it ~
                                      can still be edited with lisp-edit-form; the ~
                                      broken tail needs the overwrite path)~]: ~A"
                                 editable-prefix
                                 (format-overwrite-recovery
                                  ;; Native: this path is handed to the caller
                                  ;; as the argument for fs-read-file and
                                  ;; fs-write-file, so it has to be one those
                                  ;; tools accept.
                                  (native-path-namestring
                                   (uiop:enough-pathname (fs-resolve-read-path path)
                                                         (%project-root-truename)))
                                  :have-fix (and likely-fixes t)
                                  :where "below"
                                  :fix-line (or (and likely-fixes
                                                     (getf (first likely-fixes) :line))
                                                (getf diagnosis :unclosed-form-line)
                                                (getf diagnosis :line))))))
                 (cond
                   (partial
                    ;; A slice of the file: say what was seen, never how to
                    ;; fix it.
                    (setf (gethash "diagnosis_text" h)
                          (format nil "Only a window of ~A was checked (offset ~D, ~D ~
                                       characters), so this may be an artifact of the ~
                                       window and no repair hint is offered; check the ~
                                       whole file for one."
                                  path base-off (length text))))
                   (t
                    (setf (gethash "diagnosis_text" h)
                          ;; The false clause skips the two arguments the true
                          ;; clause's nested directives would consume.
                          (format nil "~:[~2*~;The editing tools' reader parses this ~
                                       ~:[snippet~;file~], so the finding below is ~
                                       most likely a false positive of the ~
                                       standard-syntax scan (a token such as ~
                                       foo#|bar| or a[b reads as one symbol, or a ~
                                       reader macro from an in-readtable consumes ~
                                       that text); no repair is suggested~:[~;, and ~
                                       lisp-edit-form can still edit the file~].~%~]~
                                       ~:[~;The editing tools' reader also fails on ~
                                       this file, but not on a delimiter (a reader ~
                                       macro), so the overwrite path does not ~
                                       apply and the fix below alone will not make ~
                                       it parse; lisp-edit-form will report the ~
                                       reader's complaint.~%~]~A"
                                  false-positive (and path t) (and path t)
                                  (eq verdict :reader-level)
                                  (format-delimiter-diagnosis
                                   diagnosis :target (or path "code")
                                             :false-positive false-positive)))
                    ;; Parinfer fixes exist only for paren problems, not for
                    ;; an open #| comment or string, and never for a file the
                    ;; reader accepts.
                    (unless (or false-positive
                                (member kind '("unclosed-block-comment" "unclosed-string")
                                        :test #'string=))
                      (let* ((total (length likely-fixes))
                             (kept (min total *repair-lines-limit*)))
                        (setf (gethash "likely_fixes" h)
                              (map 'vector #'%fix->hash (subseq likely-fixes 0 kept)))
                        (when (> total kept)
                          (setf (gethash "likely_fixes_omitted" h) (- total kept))))
                      ;; Only when the text prints the hint too (an unclosed
                      ;; form, and no likely fix on or after that line), so
                      ;; the payload never pairs the line with a fix that
                      ;; contradicts it.
                      (let ((hint-line (next-top-level-hint-line diagnosis)))
                        (when hint-line
                          (setf (gethash "next_top_level_line" h) hint-line))))))
                 ;; fs-write-file only writes under the project root, so the
                 ;; overwrite hint is promised only for a file it could write;
                 ;; a delimiter-broken file it cannot write gets no next_tool
                 ;; at all, so the payload agrees with the prose above.
                 (%maybe-add-lisp-edit-guidance h kind
                                                :overwritable (and overwrite-hint t)
                                                :false-positive false-positive
                                                :no-tool (and overwritable
                                                              (not overwrite-hint))))))
            (reader-info
             ;; Parens OK but reader error detected
             (setf (gethash "ok" h) nil
                   (gethash "kind" h) (getf reader-info :kind)
                   (gethash "message" h) (getf reader-info :message))
             (let ((pos (make-hash-table :test #'equal))
                   (r-line (getf reader-info :line))
                   (r-col  (getf reader-info :column)))
               (setf (gethash "offset" pos) (getf reader-info :offset))
               (when r-line
                 (setf (gethash "line" pos) (%file-line r-line window-start)))
               (when r-col
                 (setf (gethash "column" pos) (%file-column r-line r-col window-start)))
               (setf (gethash "position" h) pos))
             ;; A window starts wherever the offset fell -- inside a string or
             ;; a comment as likely as not -- so what the reader trips over
             ;; there is often the window's own edge, not the file's fault.
             (when partial
               (setf (gethash "diagnosis_text" h)
                     (format nil "Only a window of ~A was checked (offset ~D, ~D ~
                                  characters). A reader error in a window is often ~
                                  an artifact of where the window starts (inside a ~
                                  string or a comment, say), so treat it as a hint ~
                                  only; check the whole file before acting on it."
                             path base-off (length text))))
             (when (and path (not partial))
               (%reader-repair-guidance h path text)))
            (t
             ;; Both checks passed
             (setf (gethash "ok" h) t)))
          h)))))

(define-tool "lisp-check-parens"
  :description "Check balanced parentheses/brackets in a file slice or provided code.
Use this to DIAGNOSE syntax errors in existing files or validate code snippets
before/after editing. Returns the first mismatch position if unbalanced, or
success if balanced. Unbalanced delimiter results name the next step (see the
last paragraph).

Also detects reader errors (e.g. unknown dispatch characters) even when
parentheses are balanced; #. is read as the editing tools read it, unevaluated. In that case the
result has kind: \"reader-error\" and a message field describing the error,
instead of expected/found fields. The reader check is skipped for any text that
contains in-readtable (a named-readtables file, but also a mention in a comment
or string), to avoid false positives.

When a file fails the delimiter scan it is also parsed with the editing tools'
reader (*read-eval* off; an in-file in-readtable is honoured, so its reader
macros run) to pick the next step: a file that reader accepts is reported as a
likely false positive with no fix attached, and a file broken on a delimiter is
sent to the fs-write-file overwrite path."
  :args ((path :type :string
               :description "Path readable by fs-read-file, including dependencies loaded
with load-system in this session's live worker (mutually exclusive with code)")
         (code :type :string
               :description "Raw code string to check (mutually exclusive with path)")
         (offset :type :integer
                 :description "0-based character offset when reading from path; a window is
diagnosed, never repaired")
         (limit :type :integer
                :description "Maximum characters to read from path (at most 1048576)"))
  :body
  (progn
    (when (and path code)
      (error 'arg-validation-error
             :arg-name "path/code"
             :message "Provide either path or code, not both"))
    (when (and (null path) (null code))
      (error 'arg-validation-error
             :arg-name "path/code"
             :message "Either path or code is required"))
    (handler-case
        (let* ((check-result (lisp-check-parens :path path
                                                :code code
                                                :offset offset
                                                :limit limit))
               (ok (gethash "ok" check-result))
               (next-tool (gethash "next_tool" check-result))
               (summary
                (if ok
                    "Parentheses are balanced"
                    (let* ((kind     (gethash "kind" check-result))
                           (message  (gethash "message" check-result))
                           (expected (gethash "expected" check-result))
                           (found    (gethash "found" check-result))
                           (pos      (gethash "position" check-result))
                           (line     (and pos (gethash "line" pos)))
                           (col      (and pos (gethash "column" pos))))
                      (if (string= kind "reader-error")
                          (format nil "Reader error~@[ at line ~D~]~@[, column ~D~]: ~A~@[~%~A~]"
                                  line col (or message "unknown")
                                  (gethash "diagnosis_text" check-result))
                          (let ((ef (if (and expected found)
                                        (format nil " (expected ~A, found ~A)" expected found)
                                        ""))
                                ;; The headline must not call an open string
                                ;; or comment a parenthesis problem, since
                                ;; the diagnosis below it says otherwise.
                                (label (cond ((gethash "false_positive" check-result)
                                              ;; The headline must not assert
                                              ;; breakage the paragraph below
                                              ;; it retracts.
                                              (format nil "Likely false positive (the ~
                                               editing tools' reader accepts this ~
                                               ~:[snippet~;file~]): the standard-syntax ~
                                               scan reports ~A"
                                                      path kind))
                                             ((string= kind "unclosed-string")
                                              "Unterminated string")
                                             ((string= kind "unclosed-block-comment")
                                              "Unterminated block comment")
                                             ((string= kind "too-large")
                                              ;; A file hits this through the
                                              ;; fs-read-file cap; inline code
                                              ;; through the 2 MB check limit.
                                              (if path
                                                  (format nil "Input too large to check: ~
                                                   nothing was scanned. The read was ~
                                                   cut at the fs-read-file cap, so the ~
                                                   structural tools and the ~
                                                   fs-write-file overwrite path are ~
                                                   closed for it too; split the file ~
                                                   or edit it outside cl-mcp")
                                                  (format nil "Input too large to check: ~
                                                   nothing was scanned (the code ~
                                                   exceeds the check limit); check a ~
                                                   smaller region")))
                                             (t (format nil "Unbalanced parentheses: ~A"
                                                        kind)))))
                            (format nil
                                    ;; No position for too-large: nothing was
                                    ;; scanned, so line 1 would be noise.
                                    "~A~:[~A at line ~D, column ~D~;~*~*~*~]~A~@[~%~A~]"
                                    label (string= kind "too-large") ef line col
                                    (cond
                                      ;; The overwrite path, worded by
                                      ;; LISP-CHECK-PARENS where the parser's
                                      ;; verdict and the relative path are
                                      ;; known, rather than sending the caller
                                      ;; into a loop with lisp-edit-form.
                                      ((gethash "guidance_text" check-result))
                                      ;; No edit instruction on a verdict the
                                      ;; reader has just called a false positive.
                                      ((and next-tool
                                            (not (gethash "false_positive" check-result)))
                                       ". Use lisp-edit-form for existing Lisp files.")
                                      (t ""))
                                    (gethash "diagnosis_text" check-result))))))))
          (let* ((kind     (gethash "kind" check-result))
                 (expected (gethash "expected" check-result))
                 (found    (gethash "found" check-result))
                 (message  (gethash "message" check-result))
                 (position (gethash "position" check-result))
                 (payload
                    (make-ht "content" (text-content summary)
                             "ok" (json-bool ok)
                             "kind" kind))
                 (fix-code (gethash "fix_code" check-result))
                 (required-args (gethash "required_args" check-result)))
            (when expected (setf (gethash "expected" payload) expected))
            (when found    (setf (gethash "found" payload) found))
            (when message  (setf (gethash "message" payload) message))
            (when position (setf (gethash "position" payload) position))
            (when fix-code
              (setf (gethash "fix_code" payload) fix-code))
            (when next-tool
              (setf (gethash "next_tool" payload) next-tool))
            (when required-args
              (setf (gethash "required_args" payload) required-args))
            (let ((fixes (gethash "likely_fixes" check-result))
                  (omitted (gethash "likely_fixes_omitted" check-result))
                  (next-line (gethash "next_top_level_line" check-result)))
              (when fixes
                (setf (gethash "likely_fixes" payload) fixes))
              (when omitted
                (setf (gethash "likely_fixes_omitted" payload) omitted))
              (when next-line
                (setf (gethash "next_top_level_line" payload) next-line))
              (when (gethash "false_positive" check-result)
                (setf (gethash "false_positive" payload) t))
              (let ((window (gethash "window" check-result)))
                (when window
                  (setf (gethash "window" payload) window))))
            (result id payload)))
      (error (e)
        (result id (make-ht "content" (text-content (format nil "Error: ~A" e))
                            "isError" t))))))
