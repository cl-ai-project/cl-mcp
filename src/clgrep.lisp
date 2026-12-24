;;;; src/clgrep.lisp
;;;; MCP tools for semantic grep using clgrep library

(defpackage #:cl-mcp/src/clgrep
  (:use #:cl)
  (:import-from #:cl-mcp/src/utils/input-error #:reject-input)
  (:import-from #:cl-mcp/src/log #:log-event)
  (:import-from #:cl-mcp/src/utils/paths
                #:native-path-namestring
                #:normalize-path-for-display
                #:resolve-readable-tree
                #:path-inside-p)
  (:import-from #:cl-mcp/src/utils/hash
                #:alist-to-hash-table)
  (:import-from #:cl-mcp/src/utils/clgrep
                #:semantic-grep)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result #:text-content #:json-bool
                #:arg-validation-error)
  (:import-from #:cl-mcp/src/state
                #:*current-session-id* #:*transport-session-id*)
  (:import-from #:cl-mcp/src/inline-cancel
                #:call-cancellable #:inline-request-cancelled)
  (:import-from #:cl-mcp/src/tools/define-tool
                #:define-tool)
  (:export
   #:clgrep-search))

(in-package #:cl-mcp/src/clgrep)

;; Path resolution is handled by cl-mcp/src/utils/paths:resolve-readable-tree,
;; which accepts registered ASDF system source directories as well as the
;; project root (clgrep-search is read-only, same policy as the read tools).

(defun %normalize-result (result)
  "Replace RESULT's :FILE pathname with the path string a caller hands back.

NORMALIZE-PATH-FOR-DISPLAY, not a path relative to the search root: the two
differ whenever PATH is not the project root, and only the former can be
passed straight to lisp-read-file.  A search rooted at src/ used to report
src/http.lisp as \"http.lisp\", which names a file at the project root that
does not exist; and a hit under demo[old]/ came back escaped for the pathname
reader, which names nothing at all."
  (let ((file (cdr (assoc :file result))))
    (when file
      (setf (cdr (assoc :file result)) (normalize-path-for-display file))))
  result)

(defun %parse-form-types (form-types)
  "Parse FORM-TYPES argument into a list of strings.
Accepts a list of strings, a vector of strings, a single string, or NIL."
  (cond
    ((null form-types) nil)
    ((listp form-types) form-types)
    ((vectorp form-types) (coerce form-types 'list))
    ((stringp form-types) (list form-types))
    (t nil)))

(defparameter *clgrep-default-timeout-seconds* 15
  "Seconds to search after file discovery when the call names no
timeout_seconds.  The search runs inline in the server process, and over stdio
nothing else is answered while it runs, so a pattern that backtracks without
end -- (a*)*[^ab] against a long run of a's -- must not hold it for longer.
A search of a whole project normally takes well under a second.")

(defun %readable-search-target (entry directory roots)
  "Return the physical target of ENTRY if under its authorized DIRECTORY or another read root."
  (handler-case
      (let ((target (truename entry)))
        (when (or (path-inside-p target directory)
                  (some (lambda (root) (path-inside-p target root)) roots))
          target))
    (file-error () nil)))

(defun clgrep-search (pattern &key path recursive case-insensitive form-types limit include-form
                                   (timeout-seconds *clgrep-default-timeout-seconds*))
  "Perform semantic grep search for PATTERN in Lisp files.

Arguments:
  PATTERN          - cl-ppcre regular expression pattern (required)
  PATH             - Search root directory (optional, defaults to project root).
                     Relative paths are merged with the project root; absolute
                     paths are accepted when inside the project root or inside
                     the source directory of a registered ASDF system
  RECURSIVE        - Search subdirectories recursively (default: T)
  CASE-INSENSITIVE - Case-insensitive matching (default: NIL)
  FORM-TYPES       - Filter by form types, e.g., '(\"defun\" \"defmethod\") (optional)
  LIMIT            - Maximum number of results to return (optional)
  INCLUDE-FORM     - If true, include full form text in results (default: NIL)
  TIMEOUT-SECONDS  - Limit matching after discovery to this many seconds (default:
                     *CLGREP-DEFAULT-TIMEOUT-SECONDS*; NIL for none)

Returns the matches collected, whether TIMEOUT-SECONDS stopped the search,
and the number of paths skipped by the read policy. Each matching alist
contains:
  :file            - File path, relative to the project root (not to PATH), or
                     absolute when the file lives outside it, as every other
                     tool reports a path. It can be passed straight to
                     lisp-read-file
  :line            - Line number of the match
  :match           - The matching line text
  :package         - Package name active at that line
  :form-type       - Type of the form (defun, defmethod, etc.) or NIL
  :form-name       - Name of the form or NIL
  :signature       - Signature of the form
  :form-start-line - Start line of the containing form
  :form-end-line   - End line of the containing form
  :form            - The full top-level form text (only if INCLUDE-FORM is true)"
  (when (or (null pattern)
            (zerop (length (string-trim '(#\Space #\Tab) pattern))))
    (reject-input "Pattern cannot be empty"))
  (multiple-value-bind (search-path roots)
      (sb-sys:without-interrupts (resolve-readable-tree path))
    (let ((skipped 0))
      (multiple-value-bind (results timed-out)
          (semantic-grep search-path pattern
                         :recursive recursive
                         :resolve-path
                         (lambda (entry directory)
                           (or (%readable-search-target entry directory roots)
                               (progn (incf skipped) nil)))
                         :case-insensitive case-insensitive
                         :form-types (%parse-form-types form-types)
                         :include-form include-form
                         :limit (or limit 200)
                         :timeout-seconds timeout-seconds)
        ;; LOG-EVENT's lock would allow interrupts inside a cancellable region
        ;; and a cancellation could cut the line short; it runs without them.
        (sb-sys:without-interrupts
          (log-event :info "clgrep.search"
                     "pattern" pattern
                     "path" (native-path-namestring search-path)
                     "limit" limit
                     "include-form" include-form
                     "matches" (length results)
                     "timed-out" timed-out))
        (values (mapcar #'%normalize-result results) timed-out skipped)))))

(defun %one-line (text &optional (max-chars 120))
  "Return TEXT trimmed, its whitespace runs made single spaces, cut to MAX-CHARS
characters with \"...\" when longer; NIL for NIL."
  (when text
    (let ((line (string-trim " " (cl-ppcre:regex-replace-all "\\s+" text " "))))
      (if (> (length line) max-chars)
          (concatenate 'string (subseq line 0 (- max-chars 3)) "...")
          line))))

(defun %format-clgrep-results (results)
  "Convert clgrep results (list of alists) to a vector of hash tables.
Deduplicates results by (file, form-start-byte): when a single form
contains multiple pattern matches, the form appears once with a
MATCH_LINES array listing all individual (line, match) pairs.
A result inside an unterminated form (the file does not parse, and the
form swallowed the rest of it) is never grouped: that \"form\" is an
artifact of the breakage, and folding the swallowed definitions into one
entry would hide them from the text summary, which prints one line per
entry. Each such result keeps its own entry and a one-element MATCH_LINES."
  (let ((groups (make-hash-table :test #'equal))
        (order nil))
    (dolist (result results)
      (let* ((file (cdr (assoc :file result)))
             (form-start-byte (cdr (assoc :form-start-byte result)))
             (key (if (cdr (assoc :unterminated result))
                      (list file form-start-byte (cdr (assoc :line result)))
                      (cons file form-start-byte))))
        (unless (gethash key groups)
          (push key order))
        (push result (gethash key groups))))
    (map 'vector
         (lambda (key)
           (let* ((matches (nreverse (gethash key groups)))
                  (representative (alist-to-hash-table (first matches)))
                  (match-lines
                   (map 'vector
                        (lambda (m)
                          (let ((ht (make-hash-table :test #'equal)))
                            (setf (gethash "line" ht)
                                  (cdr (assoc :line m)))
                            (setf (gethash "match" ht)
                                  (cdr (assoc :match m)))
                            ht))
                        matches)))
             (setf (gethash "match_lines" representative) match-lines)
             representative))
         (nreverse order))))

(defun %unparseable-notes (results)
  "Return one note string per file in RESULTS that holds a match inside an
unterminated form, in first-seen order. The note names the line where the
unclosed form opens and says how the matches below it are attributed, so a
caller can tell a swallowed definition from a real one and knows that those
matches are listed whatever the form_types filter says, because the type they
would be filtered on is the unclosed form's. Files without such a match get no note:
a broken file that matched nothing is not this search's problem."
  (let ((seen (make-hash-table :test #'equal))
        (notes nil))
    (dolist (result results)
      (when (cdr (assoc :unterminated result))
        (let ((file (cdr (assoc :file result))))
          (unless (gethash file seen)
            (setf (gethash file seen) t)
            (push (format nil "NOTE: ~A does not parse: a form opened at line ~D is never ~
                               closed.~%  Matches at or below that line are listed ~
                               individually and regardless of any form_types filter, ~
                               because their form type and signature are those of the ~
                               unclosed form, not of the definition they sit in. Run ~
                               lisp-check-parens for the fix."
                          file (cdr (assoc :form-start-line result)))
                  notes)))))
    (nreverse notes)))

(defun %clgrep-search-response (id pattern path recursive case-insensitive form-types limit
                                include-form timeout-seconds)
  "Run the search for the clgrep-search tool's call ID and return its result.
The search is the cancellable region of the call (CALL-CANCELLABLE): a
notifications/cancelled for ID in this session interrupts it.  When
TIMEOUT-SECONDS runs out first, the matches found until then are returned with
'timed_out' true and a line in the text that says so."
  (multiple-value-bind (results timed-out skipped)
      (call-cancellable (or *transport-session-id* *current-session-id*) id
                        (lambda ()
                          (clgrep-search pattern
                                         :path path
                                         :recursive recursive
                                         :case-insensitive case-insensitive
                                         :form-types form-types
                                         :limit limit
                                         :include-form include-form
                                         :timeout-seconds timeout-seconds)))
    (let* ((effective-limit (or limit 200))
           (formatted (%format-clgrep-results results))
           (notes (%unparseable-notes results))
           (payload
             (make-ht "content"
                      (text-content
                       (with-output-to-string (s)
                         (format s "~D ~:[matches~;match~] for ~S~@[ in ~A~]:~%"
                                 (length formatted) (= 1 (length formatted))
                                 pattern path)
                         (loop for match across formatted
                               do (format s "  ~A:~A [~A] ~A~@[  | ~A~]~%"
                                          (gethash "file" match)
                                          (gethash "line" match)
                                          (gethash "form-type" match)
                                          (or (gethash "signature" match)
                                              (gethash "form-name" match)
                                              "")
                                          ;; No signature (a test, a top-level
                                          ;; call): the line that matched is
                                          ;; what says why it is listed (#322).
                                          (and (null (gethash "signature" match))
                                               (%one-line (gethash "match" match)))))
                         ;; Notes go in the text: sibling JSON fields
                         ;; are not rendered by most clients.
                         (dolist (note notes)
                           (format s "~A~%" note))
                         (when (plusp skipped)
                           (format s "Skipped ~D path~:P outside the readable roots or ~
                                      no longer accessible.~%" skipped))
                         (when timed-out
                           (format s "Search stopped after ~A second~:P (timeout_seconds): ~
the matches above are those found until then.  A pattern that backtracks -- a ~
nested repetition such as (a*)* -- can take minutes on one long line; simplify ~
it, or narrow path.~%"
                                   timeout-seconds))))
                      "matches" formatted
                      "count" (length formatted)
                      "skipped_paths" skipped
                      "limited" (json-bool (<= effective-limit (length results)))
                      "timed_out" (json-bool timed-out))))
      (when notes
        (setf (gethash "notes" payload) (coerce notes 'vector)))
      (result id payload))))

(define-tool "clgrep-search"
  :description "Perform semantic grep search for a pattern in Lisp files.
Unlike regular grep, this tool understands Lisp structure and returns
the top-level form signature containing each match.

KEY ADVANTAGE: Works WITHOUT loading systems - faster and no side effects.
Use this as the FIRST choice for code exploration before code-find/code-describe.

Default: Returns signatures only (token-efficient, ~70% reduction vs full forms).
'include_form: true' adds each form's text to the JSON 'matches' only -- the
content text still shows signatures -- and trims a form over 2000 characters to
the lines around the match; if your client shows only text, read the form with
lisp-read-file name_pattern instead.

A file that does not parse (a form left open to the end of the file) is still
searched: matches inside the unclosed form are listed one per line, attributed
to that form, and a NOTE names the file and the line where it opens.

Links are followed only under the project root or a registered system's source
directory. Matches name the resolved target. 'skipped_paths' counts refused paths.
Invalid UTF-8 is searched with replacement characters.

Each match's 'file' is relative to the project root -- not to 'path' -- so a
file under the root can be passed straight to lisp-read-file however the search
was rooted. A file outside the root is printed absolute, which lisp-read-file
takes as it is.

Only .lisp, .asd and .ros files are searched, honouring each directory's .gitignore
from the search root down. A line outside every top-level form is never reported.

The timeout_seconds budget (default 15) starts after file discovery. A timeout
returns the hits found so far. A cancellation (notifications/cancelled) stops the search.

Recommended workflow:
1. clgrep-search to locate functions/usages across the project
2. lisp-read-file with name_pattern to read specific definitions in detail"
  :args ((pattern :type :string :required t
                  :description "cl-ppcre regular expression pattern to search for")
         (path :type :string
               :description "Search root, a directory or a single file (optional, defaults to
project root).
Relative paths resolve against the project root. An absolute path is accepted when it is
inside the project root or inside the source directory of a registered ASDF system, so a
dependency's sources can be searched the same way lisp-read-file can read them.")
         (recursive :type :boolean :default t
                    :description "Search subdirectories recursively (default: true)")
         (case-insensitive :type :boolean :json-name "case_insensitive"
                           :description "Case-insensitive matching (default: false)")
         (form-types :type :array :json-name "form_types"
                     :description "Filter by form types, e.g., [\"defun\", \"defmethod\"]
(optional). Bare names: the form's head is compared without its package prefix. A form whose head is
not a recognized definer (starting with def) -- FiveAM's test, say -- has no type and is never
kept")
         (limit :type :integer
                :description "Maximum matching lines collected before they are grouped per form
(positive integer, defaults to 200), so fewer entries can come back; the JSON 'limited' says when
it was reached")
         (include-form :type :boolean :json-name "include_form"
                       :description "Add each form's text to the JSON matches (default: false; the
content text shows signatures either way)")
         (timeout-seconds :type :number :json-name "timeout_seconds"
                          :description "After discovery, search for this many seconds and return the
matches found until then (optional, default 15); the text then says so and the JSON 'timed_out' is
true. A pattern with nested repetition, such as (a*)*, can backtrack for minutes on one long
line."))
  :body
  (progn
    (when (and limit (not (plusp limit)))
      (error 'arg-validation-error
             :arg-name "limit"
             :message "limit must be a positive integer"))
    (when (and timeout-seconds (not (plusp timeout-seconds)))
      (error 'arg-validation-error
             :arg-name "timeout_seconds"
             :message "timeout_seconds must be a positive number"))
    (handler-case
        (%clgrep-search-response id pattern path recursive case-insensitive form-types
                                 limit include-form
                                 (or timeout-seconds *clgrep-default-timeout-seconds*))
      ;; An error result on every protocol version, as the proxy answers a
      ;; cancelled worker request: the call was valid, so not -32602.
      (inline-request-cancelled ()
        (result id (make-ht "content"
                            (text-content "clgrep-search was cancelled before it finished.")
                            "isError" t))))))
