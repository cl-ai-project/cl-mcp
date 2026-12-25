;;;; src/lisp-edit-form-core.lisp
;;;;
;;;; Shared helpers for lisp-edit-form and lisp-patch-form tools.
;;;; Contains form matching, path normalization, and the common
;;;; prologue (locate-target-form) used by both tools.

(defpackage #:cl-mcp/src/lisp-edit-form-core
  (:use #:cl)
  (:import-from #:cl-mcp/src/source-lexer #:mask-script-header)
  (:import-from #:cl-mcp/src/source-document
                #:document-nodes #:document-read-error #:wrapper-name-p)
  (:shadowing-import-from #:cl-mcp/src/cst
                          #:cst-node
                          #:cst-node-kind
                          #:cst-node-value
                          #:cst-node-start
                          #:cst-node-end)
  (:import-from #:cl-mcp/src/utils/nesting #:lisp-nesting-limit)
  (:import-from #:cl-mcp/src/utils/printing
                #:circular-p)
  (:import-from #:eclector.reader)
  (:import-from #:cl-ppcre
                #:scan-to-strings)
  (:import-from #:cl-mcp/src/cst
                #:parse-top-level-forms
                #:cst-node-start-line
                #:parse-source-document
                #:wrapper-definitions
                #:source-form-child
                #:source-form-body
                #:cst-node-children
                #:stray-right-parenthesis
                #:readtable-unavailable
                #:readtable-unavailable-designator
                #:%skip-whitespace-and-comments
                #:%in-readtable-form-p
                #:*standard-readtable*)
  (:import-from #:cl-mcp/src/source-reader
                #:standard-syntax-readtable-p)
  (:import-from #:cl-mcp/src/package-context
                #:extract-in-package-name-from-text)
  (:import-from #:cl-mcp/src/paren-diagnostics
                #:diagnose-delimiters
                #:format-delimiter-diagnosis
                #:format-overwrite-recovery
                #:standard-reader-candidate-p
                #:unreadable-dispatch-position
                #:format-misplaced-comma
                #:format-unreadable-dispatch)
  (:import-from #:cl-mcp/src/project-root
                #:*project-root*)
  (:import-from #:cl-mcp/src/utils/paths
                #:native-path-namestring)
  (:import-from #:cl-mcp/src/fs-read
                #:*lisp-file-unparseable-hook*
                #:*fs-read-max-bytes*
                #:fs-read-file
                #:fs-resolve-read-path)
  (:import-from #:cl-mcp/src/source-snapshot
                #:read-source-snapshot
                #:snapshot-decode-lossy-p
                #:snapshot-range-digest)
  (:import-from #:cl-mcp/src/utils/sanitize
                #:sanitize-condition-text
                #:sanitize-for-json)
  (:import-from #:uiop
                #:ensure-directory-pathname
                #:enough-pathname
                #:native-namestring
                #:subpathp)
  (:export #:source-newline
           #:%form-start
           #:%target-wrapper-body
           #:%conditional-expressions
           #:%conditional-argument-problem
           #:%skip-blank-and-comments
           #:%feature-prefix-end
           #:%skipped-feature-node-p
           #:skipped-prefix-forms
           #:%wrapper-head-p
           #:%ffi-definer-head-p
           #:wrapped-definition-nodes
           #:locate-form-in-text
           #:form-location-path
           #:form-location-text
           #:form-location-nodes
           #:form-location-node
           #:form-location-type
           #:form-location-package-name
           #:form-location-inactive-p
           #:form-location-snippet
           #:feature-key
           #:feature-verdict
           #:inactive-form-nodes
           #:%symbol-name-text
           #:%flatten-symbol-lines
           #:%decode-name-token
           #:%downcase-name
           #:%collapse-whitespace
           #:%normalize-string
           #:%defmethod-candidates
           #:%definition-candidates
           #:%normalize-paths
           #:%strip-name-prefix
           #:%find-target
           #:locate-form-in-nodes
           #:%resolve-named-readtable
           #:%nonstandard-readtable-p
           #:%parse-readtable-designator
           #:%detect-readtable-before-node
           #:%whitespace-char-p
           #:%locate-target-form
           #:%file-unparseable-by-edit-tools-p
           #:%delimiter-failure-p
           #:%reader-level-failure-p
           #:file-unparseable-error
           #:file-unparseable-path
           #:file-unparseable-diagnosis
           #:file-unparseable-cause
           #:file-unparseable-readtable
           #:file-unparseable-recoverable-p
           #:file-unparseable-unreadable-dispatch
           #:file-unparseable-editable-prefix-p
           #:file-unparseable-unavailable-readtable
           #:file-unparseable-message
           #:make-file-unparseable-condition
           #:signal-file-unparseable
           #:+edit-guard-version+
           #:+edit-guard-token-separator+
           #:format-edit-guard-token
           #:parse-edit-guard-token
           #:normalize-edit-guard
           #:check-edit-guard
           #:edit-guard-conflict-error
           #:edit-guard-conflict))

(in-package #:cl-mcp/src/lisp-edit-form-core)

(defmethod eclector.reader:interpret-symbol
    ((client (eql 'potential-number)) stream package name internp)
  ;; Only the token's kind matters. Never look up a package or intern a name.
  (declare (ignore stream name internp))
  (eq package :current))

(defun %potential-number-symbol-p (name)
  "Whether the printer's potential number NAME actually reads as a symbol.
Limit this to possible number constituents. INTERPRET-TOKEN never reads
reader macros and the client above leaves the symbol table alone."
  (and (find-if #'digit-char-p name)
       (every (lambda (ch) (or (upper-case-p ch) (digit-char-p ch) (find ch "+-./^_")))
              name)
       (let ((*read-base* 10))
         (eq t (ignore-errors
                 (with-input-from-string (stream "")
                   (eclector.reader:interpret-token
                    'potential-number stream (copy-seq name) nil)))))))

(defun %flatten-symbol-lines (name)
  "Replace line breaks with spaces for the outline and its legacy bare alias.
Never trim. Even a leading or trailing break distinguishes a name from a
plain symbol with no whitespace."
  (substitute #\Space #\Return (substitute #\Space #\Newline name)))

(defun %symbol-name-text (name &optional (case :downcase))
  "Print NAME without package syntax, escaping it when necessary.
A new, uninterned symbol lets the Lisp printer handle case and delimiters.
It also bars potential numbers. Keep ordinary names like 3d and 1+x bare."
  (let ((text (write-to-string (make-symbol name) :case case :gensym nil
                               :pretty nil :readably nil :escape t :base 10)))
    (if (and (char= #\| (char text 0)) (%potential-number-symbol-p name))
        (case case
          (:downcase (string-downcase name))
          (:capitalize (string-capitalize name))
          (otherwise name))
        text)))

(defun %symbol-spellings (symbol)
  "Return the selector spellings for SYMBOL, with the printable one last.
Old listings omitted bars. Keep that alias for names like |weird name)| and
|a:foo|, where the punctuation cannot belong to a plain symbol token.
A case-only alias could select an entirely different definition."
  (let* ((name (symbol-name symbol))
         (printed (%symbol-name-text name)))
    (if (find-if (lambda (ch)
                   (member ch '(#\Space #\Tab #\Newline #\Return #\Page #\( #\) #\:)))
                 name)
        (list (string-downcase (%flatten-symbol-lines name)) printed)
        (list printed))))

(defun %downcase-name (text)
  "Keep the case of escaped symbol characters while folding ordinary names.
String names and strings in signatures retain their historical case folding."
  (let ((delimiter nil)
        (escaped nil))
    (map 'string
         (lambda (ch)
           (cond
             (escaped (setf escaped nil) ch)
             ((char= ch #\\) (setf escaped t) ch)
             ((eql delimiter ch) (setf delimiter nil) ch)
             ((eql delimiter #\|) ch)
             ((and (null delimiter) (find ch "\"|")) (setf delimiter ch) ch)
             (t (char-downcase ch))))
         text)))

(defun %normalize-string (thing)
  "Normalize THING for matching, preserving the spelling of escaped symbols.
Uses SYMBOL-NAME for symbols to avoid package prefix in the output.  Anything
else is PRINCed, with circle notation when it is circular (#n= is standard
syntax, so a name such as #1=(a . #1#) reads), where printing would otherwise
never end."
  (if (symbolp thing)
      (%symbol-name-text (symbol-name thing))
      (let ((*print-circle* (circular-p thing)))
        (string-downcase (princ-to-string thing)))))

(defun %names-only (tree)
  "Return TREE with each symbol outside COMMON-LISP and KEYWORD replaced by an
uninterned symbol of the same name, so %SIGNATURE-TEXT prints it bare.
COMMON-LISP symbols are kept so the pretty printer still writes (QUOTE X) as
'X; they print without a prefix from COMMON-LISP-USER anyway.
A list's spine is walked iteratively, so a long literal list -- a data form's
quoted table, say -- costs no stack depth; only nesting does."
  (let ((cl (find-package "COMMON-LISP"))
        (keyword (find-package "KEYWORD")))
    (labels ((walk (node)
               (cond
                 ((consp node)
                  (let* ((head (list (walk (car node))))
                         (tail head))
                    (loop for rest = (cdr node) then (cdr rest)
                          while (consp rest)
                          do (setf (cdr tail) (list (walk (car rest)))
                                   tail (cdr tail))
                          finally (setf (cdr tail) (and rest (walk rest))))
                    head))
                 ((and (symbolp node)
                       (not (member (symbol-package node) (list cl keyword))))
                  (make-symbol (symbol-name node)))
                 (t node))))
      (walk tree))))

(defparameter *selector-pprint-dispatch*
  (let ((table (copy-pprint-dispatch nil)))
    (set-pprint-dispatch 'symbol
                         (lambda (stream symbol)
                           (when (keywordp symbol) (write-char #\: stream))
                           (write-string (%symbol-name-text (symbol-name symbol)) stream))
                         0 table)
    table)
  "Spell a name inside a SETF or method signature just as at top level.")

(defun %signature-text (object)
  "Return OBJECT, part of a definition's signature, printed as form names are
compared: lower case, on one line, and with no package prefix on any symbol.

The package a form was read in decides how PRIN1 qualifies its symbols, so
printing them as read made a method's lambda list come out as
\"((stream cl-mcp/src/utils/bounded-stream:bounded-output-stream) character)\"
in one process and unqualified in another, and a long lambda list gained line
breaks.  Neither matched what a caller writes.

A circular OBJECT is printed as read, with circle notation: %NAMES-ONLY would
copy it forever, and printing it without labels would never end."
  (let* ((circular (circular-p object))
         (*package* (find-package "COMMON-LISP-USER"))
         (*print-gensym* nil)
         (*print-pretty* t)
         (*print-pprint-dispatch* *selector-pprint-dispatch*)
         (*print-right-margin* most-positive-fixnum)
         (*print-readably* nil)
         (*print-circle* circular))
    (%downcase-name (prin1-to-string (if circular object (%names-only object))))))

(defun %defmethod-candidates (form)
  "Return candidate signature strings for a DEFMETHOD FORM.
Candidates are generated in order of specificity:
1. name only: \"resize\"
2. name + qualifier: \"resize :after\"
3. name + lambda-list: \"resize ((s shape) factor)\"
4. name + qualifier + lambda-list: \"resize :after ((s shape) factor)\"

Qualifiers and the lambda list are printed by %SIGNATURE-TEXT, so symbols
carry no package prefix and '#:' never appears, whichever package the form
was read in."
  (destructuring-bind
      (_ name &rest rest)
      form
    (declare (ignore _))
    (let ((qualifiers 'nil) (lambda-list nil))
      (dolist (part rest)
        (when (listp part) (setf lambda-list part) (return))
        (push part qualifiers))
      (let ((name-str (if (consp name) (%signature-text name) (%normalize-string name)))
            (lambda-str (and lambda-list (%signature-text lambda-list)))
            (qual-str
             (and qualifiers
                  (format nil "~{~A~^ ~}"
                          (mapcar #'%signature-text (nreverse qualifiers))))))
        (remove nil
                (list name-str
                      (and qual-str (format nil "~A ~A" name-str qual-str))
                      (and lambda-str (format nil "~A ~A" name-str lambda-str))
                      (and (and qual-str lambda-str)
                           (format nil "~A ~A ~A" name-str qual-str
                                   lambda-str))))))))

(defparameter *signature-text-max-chars* 1000
  "Longest PRINC text a list-valued name may have for %DEFINITION-CANDIDATES to
write it with %SIGNATURE-TEXT, whose pretty printer is slow on large input.
A real name -- a declaration, (SETF NAME) -- is far shorter; a longer one is a
data form (a quoted list, vector or array), given only its PRINC text.")

(defun %ffi-definer-head-p (head)
  "True when HEAD names an FFI definer: CFUN, CVAR or FOREIGN in its name, as
CFFI's defcfun, defcvar and define-foreign-type have."
  (and (symbolp head)
       (let ((name (symbol-name head)))
         (some (lambda (part) (search part name)) '("CFUN" "CVAR" "FOREIGN")))
       t))

(defun %list-name-spellings (name princ-text)
  "Keep old unquoted listings when they do not erase symbol identity."
  (let ((printed (%collapse-whitespace (%signature-text name))))
    (if (or (not (find #\| printed))
            ;; The old spelling of (SETF |a:foo|) is (setf a:foo).
            ;; Retain this only for names with a distinct bare spelling.
            (and (eq (first name) 'setf) (consp (rest name)) (null (cddr name))
                 (symbolp (second name)) (rest (%symbol-spellings (second name)))))
        (list (%collapse-whitespace princ-text) printed)
        (list printed))))

(defun %definition-candidates (form form-type)
  "Return candidate strings that identify FORM with FORM-TYPE.
The last one is the name a \"not found\" listing shows.  A list-valued name --
a DECLAIM's declaration, a (SETF NAME) function -- is written as
%SIGNATURE-TEXT writes it, on one line and keywords kept, so the listed name
can be passed back as form_name; its PRINC text, whitespace collapsed, is
accepted too, as earlier versions listed it.  That text is not otherwise
normalized: PRINC drops |...| escapes, so stripping its package prefixes could
turn (SETF |foo:bar|) into (setf bar), another function's name."
  (let ((name (second form)))
    (cond
      ;; Qualifiers and the lambda list are found by walking the spine, which
      ;; a (defmethod m . #1=(:before . #1#)) never ends: its name alone.
      ((string= form-type "defmethod")
       (if (ignore-errors (list-length form))
           (%defmethod-candidates form)
           (list (%normalize-string name))))
      ;; Accept both spellings of the empty list as a name.
      ((null name)
       (list "()" (%normalize-string name)))
      ((symbolp name)
       (%symbol-spellings name))
      ;; defstruct: (defstruct (name &rest options) ...) — first element is the name
      ((and (string= form-type "defstruct") (listp name) (symbolp (car name)))
       (%symbol-spellings (car name)))
      ((consp name)
       ;; Measured whitespace-collapsed, so the printer's indentation does
       ;; not decide which side of the gate a name falls on.
       (let ((princ-text (%normalize-string name)))
         (if (> (length (%collapse-whitespace princ-text)) *signature-text-max-chars*)
             ;; Too large to be a name -- a data form's quoted list, vector
             ;; or array: the pretty printer would spend seconds on it for
             ;; every "not found" listing of the file, so PRINC text only.
             (list (%collapse-whitespace princ-text))
             (remove-duplicates
              ;; %SIGNATURE-TEXT's pretty printer can still break a
              ;; code-shaped name over lines; the listed name must be one
              ;; line to round-trip.
              (append
               ;; Match FFI definitions such as ("c_name" lisp-name) by their
               ;; Lisp name, as code-find does.
               (let ((symbol (and (consp (cdr name)) (null (cddr name))
                                  (some #'stringp name)
                                  (%ffi-definer-head-p (car form))
                                  (find-if (lambda (part)
                                             (and part (symbolp part) (not (keywordp part))))
                                           name))))
                 (and symbol (%symbol-spellings symbol)))
               (%list-name-spellings name princ-text))
              :test #'string=))))
      (t (list (%normalize-string name))))))

(defun %list-valued-name-p (form form-type)
  "True when FORM's name is a list %DEFINITION-CANDIDATES writes with
%SIGNATURE-TEXT -- a DECLAIM's declaration, a (SETF NAME) function -- rather
than a symbol, a string, a method signature or a DEFSTRUCT's (NAME OPTIONS...)."
  (let ((name (second form)))
    (and (consp name)
         (string/= form-type "defmethod")
         (not (and (string= form-type "defstruct") (symbolp (car name)))))))

(defun %whitespace-char-p (ch)
  (member ch '(#\Space #\Tab #\Newline #\Return)))

(defun source-newline (text)
  "Return the dominant line ending in TEXT, choosing LF on a tie or without lines."
  (loop for i = (position #\Newline text) then (position #\Newline text :start (1+ i))
        while i
        if (and (plusp i) (char= (char text (1- i)) #\Return)) count 1 into crlf
        else count 1 into lf
        finally (return (if (> crlf lf)
                            (coerce '(#\Return #\Newline) 'string)
                            (string #\Newline)))))

(defun %skip-blank-and-comments (text start)
  "Return the index of the first character at or after START in TEXT that is
neither whitespace nor inside a comment, reading the standard syntax; START when
a block comment there is never closed."
  (with-input-from-string (in text :start start)
    (if (%skip-whitespace-and-comments in *standard-readtable*)
        start
        ;; A string input stream counts its position from START.
        (+ start (file-position in)))))

(defun %feature-prefix-end (text start)
  "Return the index in TEXT where the form at START begins once the #+ and #-
feature expressions in front of it are passed, with the whitespace and comments
after each; START when there are none.  The second value lists each expression's
span, (START . END) from its # to the end of its feature expression, in order.
The expressions are read with *READ-SUPPRESS* on, which interns nothing, and
under the standard syntax, as feature expressions are read whatever the file's
readtable.  Shared by lisp-edit-form, which keeps a replaced form's prefix, and
lisp-read-file, which shows it in the collapsed view."
  (let ((pos start)
        (spans '())
        (length (length text)))
    (loop while (and (< (1+ pos) length)
                     (char= (char text pos) #\#)
                     (member (char text (1+ pos)) '(#\+ #\-)))
          do (let ((after (handler-case
                              (let ((*read-suppress* t)
                                    ;; #. is not evaluated while suppressing;
                                    ;; this says so and keeps it that way.
                                    (*read-eval* nil)
                                    (*readtable* *standard-readtable*))
                                (nth-value 1 (read-from-string text t nil
                                                               :start (+ pos 2)
                                                               :preserve-whitespace t)))
                            (error () nil))))
               (unless after
                 (return-from %feature-prefix-end (values start '())))
               (push (cons pos after) spans)
               (setf pos (%skip-blank-and-comments text after))))
    (values pos (nreverse spans))))

(defun %wrapper-head-p (head)
  "Recognize wrapper heads by symbol name, regardless of the defining package."
  (and (symbolp head) (wrapper-name-p (symbol-name head))))

(defun %skipped-feature-node-p (node)
  "True when NODE is a form the reader skipped for its #+ or #- feature
expression: a definition for another implementation or configuration.  Its
span starts at the expression's #, as an active form's does.  Shared by
lisp-read-file, which lists it as unread, and lisp-edit-form, which refuses a
replace that would overwrite the active twin of one."
  (and (typep node 'cst-node)
       (eq (cst-node-kind node) :skipped)
       (let ((reason (cst-node-value node)))
         (and (consp reason)
              (member (car reason) '(:sharpsign-plus :sharpsign-minus))))))

(defun feature-verdict (reason)
  "Return why a form was skipped, REASON being a skipped node's value
((:SHARPSIGN-PLUS . EXPRESSION) or (:SHARPSIGN-MINUS . EXPRESSION)): the
features EXPRESSION names, each said to be had or lacked by this process's
*FEATURES* (\"lack :ecl, have :sbcl\"), which is what the reader judged it by -- not the session
worker's, and not features the file or its system pushes when it is loaded,
which reading it never does.  NIL when REASON names no feature."
  (let ((features '()))
    (labels ((walk (expression operator-position-p)
               (cond
                 ((consp expression)
                  (walk (first expression) t)
                  (dolist (argument (rest expression))
                    (walk argument nil)))
                 ((and (symbolp expression) expression
                       (not (and operator-position-p
                                 (member (symbol-name expression) '("AND" "OR" "NOT")
                                         :test #'string=))))
                  (pushnew expression features)))))
      (when (consp reason)
        (walk (cdr reason) nil)))
    (when features
      (format nil "~{~A~^, ~}"
              (mapcar (lambda (feature)
                        ;; By identity, as the reader judged it: a feature
                        ;; written in another package is not the keyword.
                        (format nil "~:[lack~;have~] ~(~A~)"
                                (member feature *features* :test #'eq)
                                (let ((*package* (find-package "KEYWORD")))
                                  (prin1-to-string feature))))
                      (nreverse features))))))

(defun feature-key (text start)
  "Return the #+/#- feature expressions in front of the form at START in TEXT
as one lower-cased string -- each expression as written, its whitespace runs
made single spaces, joined by a space -- or NIL when there are none.  This is
how the expressions a form_name opens with are compared with a form's own:
\"#+ecl impl\" names the IMPL written under #+ecl (or #+ECL), not the one under
#+(or ecl) or #-sbcl."
  (multiple-value-bind (form-start spans) (%feature-prefix-end text start)
    (declare (ignore form-start))
    (and spans
         (string-downcase
          (format nil "~{~A~^ ~}"
                  (mapcar (lambda (span)
                            (%collapse-whitespace (subseq text (car span) (cdr span))))
                          spans))))))

(defun %form-start (content)
  "Return the index of CONTENT's first form, past its leading whitespace and
comments, or NIL when it holds comments only."
  (let ((start (%skip-blank-and-comments content 0)))
    (and (< start (length content)) start)))

(defun %target-wrapper-body (nodes target)
  "Return the wrapper body holding TARGET, or NIL for a top-level target."
  (unless (member target nodes :test #'eq)
    (loop for node in nodes
          when (and (eq (cst-node-kind node) :expr)
                    (<= (cst-node-start node) (cst-node-start target))
                    (>= (cst-node-end node) (cst-node-end target)))
            return (source-form-body node))))

(defun %conditional-body-end (text body end)
  "Return the end of the first body within a conditional's range, or NIL if unreadable.
A skipped outer conditional can include another sibling. Read without evaluating
reader forms and do not look past END for the argument."
  (let ((*read-suppress* t)
        (*read-eval* nil)
        (*readtable* *standard-readtable*))
    (ignore-errors
      (nth-value 1 (read-from-string text t nil :start body :end end
                                              :preserve-whitespace t)))))

(defun %pending-conditional (text nodes target after-p)
  "Return a stacked conditional that can still take an argument at TARGET.
AFTER-P checks the gap after TARGET instead. The CST splits skipped forms
from the sibling the reader used as the outer conditional's argument. Which
forms are skipped can change at load time, so count only unconditional forms
as guaranteed arguments. Every additional #+ or #- can cost one more form."
  (let ((pending '()))
    (flet ((next-body (body end)
             (let ((next (%conditional-body-end text body end)))
               (and next (< body next end) (%skip-blank-and-comments text next)))))
      (dolist (node nodes)
        (when (and (eq node target) (not after-p))
          (return (first pending)))
        (when (or (eq (cst-node-kind node) :expr) (%skipped-feature-node-p node))
          (let ((start (cst-node-start node))
                (end (cst-node-end node)))
            (loop while (and start (< start end)) do
              (multiple-value-bind (body spans) (%feature-prefix-end text start)
                (cond ((null spans) (pop pending))
                      ((rest spans)
                       (loop repeat (1- (length spans)) do (push node pending))))
                (setf start (and pending (%skipped-feature-node-p node)
                                 (next-body body end)))))))
        (when (eq node target)
          (return (first pending)))))))

(defun %conditional-expressions (text start)
  "Return the exact feature expressions, ignoring gaps and comments between them."
  (loop for (from . to) in (nth-value 1 (%feature-prefix-end text start))
        collect (subseq text from to)))

(defun %split-feature-qualified-name (form-name)
  "Return FORM-NAME without the #+/#- feature expressions it opens with, and
those expressions as FEATURE-KEY writes them, or FORM-NAME and NIL when it
opens with none."
  (let ((key (feature-key form-name 0)))
    (if key
        (values (subseq form-name (%feature-prefix-end form-name 0)) key)
        (values form-name nil))))

(defun inactive-form-nodes (nodes text readtable package-name)
  "Return the forms of NODES, parsed from TEXT, that the reader skipped for a
feature expression false in this process (%SKIPPED-FEATURE-NODE-P), each read
with its expressions set aside, as (SKIPPED . NODE) pairs in file order.  NODE
is an :EXPR node holding the form as read and spanning exactly what SKIPPED
spans, its expressions included, so an edit of it keeps or replaces them as an
edit of an active form does.  The form is read under READTABLE (or the
IN-READTABLE in effect before it) in PACKAGE-NAME, as the file's other forms
are; one that cannot be read is left out."
  (loop for node in nodes
        when (%skipped-feature-node-p node)
          append (let* ((form-start (%feature-prefix-end text (cst-node-start node)))
                        (form-text (subseq text (min form-start (cst-node-end node))
                                           (cst-node-end node)))
                        (form-readtable (or readtable
                                            (%detect-readtable-before-node nodes node)))
                        (read (ignore-errors
                               (find :expr
                                     (if package-name
                                         (parse-top-level-forms form-text
                                                                :readtable form-readtable
                                                                :initial-package package-name)
                                         (parse-top-level-forms form-text
                                                                :readtable form-readtable))
                                     :key #'cst-node-kind))))
                   (when read
                     (let ((active (copy-structure node)))
                       (setf (cst-node-kind active) :expr
                             (cst-node-value active) (cst-node-value read))
                       (list (cons node active)))))))

(defun %normalize-paths (file-path)
  "Return two values: absolute path (pathname) and relative namestring for FS tools.
The project root is resolved with TRUENAME before the containment test, as
FS-RESOLVE-READ-PATH resolves the file: a root that is itself a symlink
(macOS /tmp, a git worktree) must still contain its own files."
  (let* ((resolved (fs-resolve-read-path file-path))
         (declared (ensure-directory-pathname *project-root*))
         (root (or (ignore-errors (ensure-directory-pathname (truename declared)))
                   declared)))
    (unless (subpathp resolved root)
      (error "Write path ~A is outside project root ~A" file-path root))
    (let* ((relative (enough-pathname resolved root))
           (rel-namestring (native-namestring relative)))
      (values resolved rel-namestring))))

(defun %resolve-named-readtable (designator)
  "Resolve DESIGNATOR to a readtable via named-readtables, or return NIL.
Looks up the readtable using FIND-READTABLE from the named-readtables or
editor-hints.named-readtables package."
  (when designator
    (let ((pkg (or (find-package :named-readtables)
                   (find-package :editor-hints.named-readtables))))
      (when pkg
        (let ((find-fn (find-symbol "FIND-READTABLE" pkg)))
          (when (and find-fn (fboundp find-fn))
            (funcall find-fn designator)))))))

(defun %standard-syntax-readtable-p (rt)
  "Return T when readtable RT reads exactly like the standard one; see
CL-MCP/SRC/SOURCE-READER:STANDARD-SYNTAX-READTABLE-P, which decides it for the
editing tools' reader too, so the delimiter diagnostics and the choice of
reader never disagree. A readtable that merely copies :standard (or the
:standard designator itself) reads standard syntax and must not switch off the
standard-syntax delimiter diagnostics."
  (standard-syntax-readtable-p rt))

(defun %nonstandard-readtable-p (designator)
  "Return T when DESIGNATOR resolves (via named-readtables) to a readtable
whose syntax differs from the standard one, so the standard-syntax delimiter
diagnostics (the ] refusal, bracket advice, lisp-patch-form's depth message)
must not be used. NIL for no designator, for one that does not resolve (the
tools then read with the standard readtable anyway), and for a readtable that
is standard in all but name."
  (let ((rt (and designator (%resolve-named-readtable designator))))
    (and rt (not (%standard-syntax-readtable-p rt)) t)))

(defun %parse-readtable-designator (readtable-string &key (intern-missing-p t))
  "Parse a readtable name as a keyword or a symbol in the named package.
Return NIL for a blank string. When INTERN-MISSING-P is NIL, an unknown
name gets an uninterned symbol so the reader can report it as unregistered."
  (let ((trimmed (and (stringp readtable-string)
                      (string-trim '(#\Space #\Tab #\Newline #\Return)
                                   readtable-string))))
    (when (and trimmed (plusp (length trimmed)))
      (flet ((lookup (name package)
               (let ((name (string-upcase name)))
                 (if intern-missing-p
                     (intern name package)
                     (multiple-value-bind (symbol status) (find-symbol name package)
                       (if status symbol (make-symbol name)))))))
        (let ((colon-pos (position #\: trimmed)))
          (if (and colon-pos (plusp colon-pos))
              (let* ((pkg-name (subseq trimmed 0 colon-pos))
                     (sym-start (if (and (< (1+ colon-pos) (length trimmed))
                                         (char= (char trimmed (1+ colon-pos)) #\:))
                                    (+ colon-pos 2)
                                    (1+ colon-pos)))
                     (sym-name (subseq trimmed sym-start))
                     (pkg (find-package (string-upcase pkg-name))))
                (if pkg
                    (lookup sym-name pkg)
                    (error "Package ~A not found for readtable ~A"
                           pkg-name readtable-string)))
              (lookup (string-left-trim ":" trimmed) :keyword)))))))

(defun %strip-name-prefix (name)
  "Strip reader macro prefixes (#: : \"...\") from NAME for form-name matching.
Handles uninterned symbols (#:pkg), keywords (:pkg), and string literals (\"pkg\")."
  (cond
    ((and (>= (length name) 2) (string= (subseq name 0 2) "#:"))
     (subseq name 2))
    ((and (plusp (length name)) (char= (char name 0) #\:))
     (subseq name 1))
    ((and (>= (length name) 2)
          (char= (char name 0) #\")
          (char= (char name (1- (length name))) #\"))
     (subseq name 1 (1- (length name))))
    (t name)))

(defun %strip-hash-colon (s)
  "Remove uninterned-symbol prefixes from S outside strings and escaped names.
In a selector, #:x designates the bare name x. Neither |a#:b| nor a string
containing #: is shorthand for a different name."
  (with-output-to-string (out)
    (let ((delimiter nil)
          (len (length s)))
      (loop for i from 0 below len
            for c = (char s i)
            do (cond
                 ((and (char= c #\\) (< (1+ i) len))
                  (write-char c out)
                  (write-char (char s (incf i)) out))
                 ((and (null delimiter) (char= c #\#)
                       (< (1+ i) len) (char= (char s (1+ i)) #\:))
                  (incf i))
                 (t
                  (cond ((eql delimiter c) (setf delimiter nil))
                        ((and (null delimiter) (find c "\"|")) (setf delimiter c)))
                  (write-char c out)))))))

(defun %token-end-and-colon (s start)
  "Return (values END COLON) for the token of S starting at START: END is where
it stops (whitespace or a delimiter outside |...|, or the end of S) and COLON
the position of its last package colon outside |...|, or NIL."
  (let ((len (length s))
        (in-bars nil)
        (colon nil)
        (i start))
    (loop while (< i len) do
      (let ((ch (char s i)))
        (cond
          ((char= ch #\|) (setf in-bars (not in-bars)))
          ((char= ch #\\) (incf i))
          (in-bars)
          ((or (%whitespace-char-p ch) (find ch "()\"'`,")) (loop-finish))
          ((char= ch #\:) (setf colon i))))
      (incf i))
    (values (min i len) colon)))

(defun %collapse-whitespace (s)
  "Return S with each run of whitespace outside string literals and |...|
escapes made one space, and none at either end."
  (string-trim
   " "
   (with-output-to-string (out)
     (let ((quote-char nil)
           (escaped nil)
           (pending nil))
       (loop for ch across s
             do (cond
                  ((and (null quote-char) (%whitespace-char-p ch))
                   (setf pending t))
                  (t
                   (when pending (write-char #\Space out) (setf pending nil))
                   (write-char ch out)
                   (cond
                     (escaped (setf escaped nil))
                     ((char= ch #\\) (setf escaped t))
                     ((and quote-char (char= ch quote-char)) (setf quote-char nil))
                     ((and (null quote-char) (member ch '(#\" #\|)))
                      (setf quote-char ch))))))))))

(defun %decode-name-token (text)
  "Read a symbol token's name without invoking the reader or interning anything.
Return its name, whether any escape or package syntax occurred, and whether
the escapes are complete. Ordinary letters follow the standard reader case."
  (let ((out (make-string-output-stream))
        (in-bars nil)
        (escape nil)
        (marked nil))
    (loop for ch across text
          do (cond (escape (write-char ch out) (setf escape nil))
                   ((char= ch #\\) (setf escape t marked t))
                   ((char= ch #\|) (setf in-bars (not in-bars) marked t))
                   (in-bars (write-char ch out))
                   ((char= ch #\:)
                    (setf marked t)
                    (get-output-stream-string out))
                   (t (write-char (char-upcase ch) out))))
    (values (get-output-stream-string out) marked (not (or escape in-bars)))))

(defun %canonical-escaped-token (text)
  "Match alternative escapes of one symbol, such as |FOO| for foo.
Keep string names containing several tokens or package syntax as written."
  (when (or (find #\| text) (find #\\ text))
    (multiple-value-bind (end colon) (%token-end-and-colon text 0)
      (when (and (not colon) (= end (length text)))
        (multiple-value-bind (name marked complete) (%decode-name-token text)
          (when (and marked complete)
            (return-from %canonical-escaped-token (%symbol-name-text name)))))))
  text)

(defun %normalize-form-name-text (s)
  "Return S, a form_name a caller wrote, as the candidates are written.
Outside string literals, each run of whitespace becomes one space and a
package prefix -- 'pkg:' or 'pkg::' at the start of a token -- is dropped, so
\"sb-gray:stream-write-char ((stream\\n  bounded-output-stream) character)\"
reads as the candidate does.  A token starting with a colon is a keyword and
is kept."
  (with-output-to-string (out)
    (let ((len (length s))
          (in-string nil)
          (pending-space nil)
          (i 0))
      (flet ((token-start-p ()
               ;; I begins a token when nothing, whitespace or an opening
               ;; delimiter precedes it.
               (or (zerop i)
                   (find (char s (1- i)) '(#\( #\' #\` #\, #\Space #\Tab
                                           #\Newline #\Return #\Page)))))
        (loop while (< i len) do
          (let ((c (char s i)))
            (cond
              ((and in-string (char= c #\\) (< (1+ i) len))
               (write-char c out)
               (write-char (char s (1+ i)) out)
               (incf i 2))
              (in-string
               (when (char= c #\") (setf in-string nil))
               (write-char c out)
               (incf i))
              ((%whitespace-char-p c)
               (setf pending-space t)
               (incf i))
              (t
               (when pending-space
                 (write-char #\Space out)
                 (setf pending-space nil))
               (if (and (token-start-p) (not (find c "()\"'`,#")))
                   ;; Copy the token from just past its last colon.  A colon
                   ;; between |...| escapes is part of the name, not a
                   ;; package marker, and whitespace there does not end it.
                   (multiple-value-bind (end colon) (%token-end-and-colon s i)
                     (let ((token (subseq s (if colon (1+ colon) i) end)))
                       ;; A leading colon belongs to the keyword. Read
                       ;; :|A  B| as a unit so its two spaces survive.
                       (when (eql colon i) (write-char #\: out))
                       (write-string (%canonical-escaped-token token) out))
                     (setf i end))
                   (progn
                     (when (char= c #\") (setf in-string t))
                     (write-char c out)
                     (incf i)))))))))))

(defun %selector-targets (form form-type plain lists strings)
  ;; Escapes in a string name are data, even if it looks like a symbol.
  (cond ((stringp (second form)) strings)
        ((%list-valued-name-p form form-type) lists)
        (t plain)))

(defun %locate-name (nodes form-type form-name &optional (base-name form-name) index)
  "Find BASE-NAME in NODES, selecting INDEX among its matches when supplied.
FORM-NAME is the original request for diagnostics. Return the node and NIL,
or NIL and a reason for an invalid or ambiguous request. A plain absence
returns two NIL values."
  ;; Feature expressions choose among NODES in %FIND-TARGET.
  (let* ((name (%strip-name-prefix (%split-feature-qualified-name base-name)))
         (stripped (%strip-hash-colon (%downcase-name name)))
         (string-targets (list (string-downcase name))))
    ;; A method's signature and a list-valued name are compared as
    ;; %DEFINITION-CANDIDATES writes them: whitespace collapsed, no
    ;; package prefixes; the text with only its whitespace collapsed
    ;; is an earlier listing's form.  Those readings are offered to a
    ;; form whose name IS a list only: a string name such as
    ;; "(pkg:value)" is compared as written, so "(pkg:value)" never
    ;; selects (defthing "(value)").
    ;; Whitespace around a symbol or string name is part of it ("foo "
    ;; is not "foo"); only the method and list readings, which
    ;; collapse whitespace anyway, see the name trimmed.
    (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) stripped))
           (list-reading-p (and (string/= form-type "defmethod")
                                (plusp (length trimmed))
                                (char= (char trimmed 0) #\()))
           (target (if (string= form-type "defmethod")
                       (%normalize-form-name-text trimmed)
                       (%canonical-escaped-token stripped)))
           (list-targets (if list-reading-p
                             (remove-duplicates
                              (list stripped
                                    (%collapse-whitespace stripped)
                                    (%normalize-form-name-text trimmed))
                              :test #'string=)
                             (list target)))
           ;; The form_name a "Multiple matches" listing spells for [N] is the
           ;; caller's own text: the same query, so the same list, whatever
           ;; mix of string, symbol and list names the file holds.  The [N]
           ;; suffix also works on names spanning several lines.
           (listed-name base-name)
           (plain-targets (list target))
           (matches nil))
      (if (zerop (length target))
          (values nil (format nil "form_name resolved to empty string after prefix stripping; ~
provide a non-empty name (e.g. \"my-pkg\" instead of \"#:\" alone)"))
          (progn
            (loop for node in nodes
                  when (and (typep node 'cst-node)
                            (eq (cst-node-kind node) :expr))
                    do (let ((value (cst-node-value node)))
                         ;; A head that is no symbol -- ((lambda (x) x) 1), or
                         ;; a circular list -- names no form type, and a
                         ;; dotted (defun . 5) has no name to match.
                         (when (and (consp value)
                                    (symbolp (car value))
                                    (consp (cdr value))
                                    (string= (string-downcase (symbol-name (car value))) form-type)
                                    (let ((targets (%selector-targets
                                                    value form-type plain-targets
                                                    list-targets string-targets)))
                                      (some (lambda (cand)
                                              (member cand targets :test #'string=))
                                            (%definition-candidates value form-type))))
                           (push (cons node value) matches))))
            (setf matches (nreverse matches))
            ;; A form the name matches as written outranks forms it matches
            ;; only once normalized: " (x)" is the string " (x)" before it is
            ;; the list (x), and "(setf a:foo)" -- an earlier listing's text
            ;; for (setf |a:foo|) -- is that form before it is (setf foo).
            (unless (string= form-type "defmethod")
              (let ((verbatim (remove-if-not
                               (lambda (match)
                                 (member (if (stringp (second (cdr match)))
                                             (first string-targets)
                                             stripped)
                                         (%definition-candidates (cdr match) form-type)
                                         :test #'string=))
                               matches)))
                (when verbatim
                  (setf matches verbatim))))
            ;; A method's candidates include its lambda list without its
            ;; qualifiers, so "area ((s circle))" names both the primary
            ;; method and the :around one.  A form whose full signature is
            ;; exactly FORM-NAME wins over forms it only abbreviates -- with
            ;; an [N] index too: the "Multiple matches" listing numbers the
            ;; list this leaves, so [N] must count that same list, or it
            ;; picks a form the listing never showed.
            (let ((exact (remove-if-not
                          (lambda (match)
                            (member (car (last (%definition-candidates (cdr match) form-type)))
                                    (%selector-targets (cdr match) form-type plain-targets
                                                       list-targets string-targets)
                                    :test #'string=))
                          matches)))
              (when exact
                (setf matches exact)))
            (cond
              ((null matches) (values nil nil))
              ((and index (< index (length matches))) (values (car (nth index matches)) nil))
              (index
               (values nil (format nil "Index [~D] out of range, only ~D ~A found for ~A"
                                    index (length matches)
                                    (if (= 1 (length matches)) "match" "matches")
                                    form-name)))
              ((= (length matches) 1) (values (car (first matches)) nil))
              (t
               (let ((descriptions
                       (loop for (node . form) in matches
                             for i from 0
                             collect (let ((candidates (%definition-candidates form form-type)))
                                       ;; The index is relative to this form_name,
                                       ;; so the whole string to pass is spelled out.
                                       ;; Its line too: two forms of one name
                                       ;; are told apart only by where they are.
                                       (format nil "[~D] ~A, line ~D  (form_name ~S)" i
                                               (or (car (last candidates)) (first candidates))
                                               (cst-node-start-line node)
                                               (format nil "~A[~D]" listed-name i))))))
                 (values nil (format nil "Multiple matches for ~A ~A. Specify an index:~%~{  ~A~%~}"
                                     form-type form-name descriptions))))))))))

(defun %resolve-form-name (form-name lookup)
  "Resolve FORM-NAME literally and with a trailing [N] index.
LOOKUP takes a base name and optional index and returns a node, reason and
type. Each reading must exhaust its own search order before we choose one."
  (let ((suffix (nth-value 1 (scan-to-strings "(?s)^(.+?)\\[(\\d+)\\]$" form-name))))
    (multiple-value-bind (literal reason type) (funcall lookup form-name nil)
      (unless suffix
        (return-from %resolve-form-name (values literal reason type)))
      (let ((base (aref suffix 0))
            (digits (aref suffix 1)))
        (multiple-value-bind (indexed index-reason index-type)
            (funcall lookup base (parse-integer digits))
          (cond
            ((and indexed (or literal reason) (not (eq indexed literal)))
             (values nil
                     (format nil "form_name ~S is ambiguous. Use ~S to index ~S or ~S for ~
the first literal match."
                             form-name (format nil "~A[0~A]" base digits) base
                             (format nil "~A[0]" form-name))))
            ;; A missing TYPE marks competing form-type readings. A literal
            ;; can replace an out-of-range index, never a type conflict.
            ((and index-reason (null index-type)) (values nil index-reason nil))
            ((or literal reason) (values literal reason type))
            (t (values indexed index-reason index-type))))))))

(defun %form-type-readings (form-type)
  "Return the ways FORM-TYPE can name a form's head, as (values WHOLE UNQUALIFIED).

WHOLE is FORM-TYPE lower-cased, compared as it always was with the head's
lower-cased symbol name -- so \"def:thing\" still names (|DEF:THING| ...).
UNQUALIFIED is FORM-TYPE read as a symbol token: a | ... | stretch or a
backslash escapes what it covers, an unescaped colon is a package marker and
everything up to the last one is dropped, and the rest is lower-cased -- so
\"asdf:defsystem\" names (asdf:defsystem ...) and \"|def:thing|\" names
(|DEF:THING| ...).  Only the head's name is compared, never its package.
UNQUALIFIED is NIL when the token holds no marker and no escape, or reads the
same as WHOLE."
  (let ((whole (string-downcase form-type)))
    (multiple-value-bind (name qualified) (%decode-name-token form-type)
      (let ((unqualified (string-downcase name)))
        (values whole
                (and qualified (plusp (length unqualified))
                     (string/= unqualified whole) unqualified))))))

(defun %locate-reading (nodes form-type form-name base-name index)
  "Match one reading of FORM-NAME against both spellings of FORM-TYPE in NODES.
Return NIL for the third value only when the form type itself is ambiguous."
  (multiple-value-bind (whole unqualified) (%form-type-readings form-type)
    (multiple-value-bind (node reason) (%locate-name nodes whole form-name base-name index)
      (if (null unqualified)
          (values node reason whole)
          (multiple-value-bind (other other-reason)
              (%locate-name nodes unqualified form-name base-name index)
            (let ((whole-found (or node reason))
                  (other-found (or other other-reason)))
              (cond
                ((and whole-found other-found (not (and node (eq node other))))
                 (values nil
                         (format nil "form_type ~S is ambiguous here: taken whole it names a ~
~A form, and without its package prefix a ~A form. Pass \"|~A|\" for the first or ~S for ~
the second."
                                 form-type whole unqualified whole unqualified)
                         nil))
                (whole-found (values node reason whole))
                (other-found (values other other-reason unqualified))
                (t (values nil nil unqualified)))))))))

(defun locate-form-in-nodes (nodes form-type form-name)
  "Find the CST node among NODES -- top-level nodes as PARSE-TOP-LEVEL-FORMS
returns them -- matching FORM-TYPE and FORM-NAME.  Returns (VALUES NODE
ERROR-STRING TYPE), TYPE being the lower-cased head name that matched (or, on
no match, the one tried last, which a \"not found\" message lists forms of).

FORM-TYPE is tried both ways %FORM-TYPE-READINGS gives: whole, then without a
package prefix.  When only one reading finds anything, it is used.  When both
do and they do not land on the same form, neither is picked: ERROR-STRING says
FORM-TYPE is ambiguous and how to spell each reading, since editing the other
form would be a silent wrong edit.  A trailing [N] may be literal or an
index. Different targets, multiple matches, an out-of-range index without a
literal match and empty names all produce an ERROR-STRING.

%FIND-TARGET re-signals ERROR-STRING as a Lisp error, preserving its own
contract for lisp-edit-form/lisp-patch-form.  The clos-describe observer
calls this directly instead, to decide a round trip failed (spec 3.5)
without installing a condition handler around every candidate it checks."
  (%resolve-form-name form-name
                      (lambda (base-name index)
                        (%locate-reading nodes form-type form-name base-name index))))

(defun wrapped-definition-nodes (nodes)
  "Return direct definition candidates from the wrappers among NODES, in source order."
  (loop for node in nodes append (wrapper-definitions node)))

(defun %find-target (nodes form-type form-name &key text readtable package-name)
  "Find a target node matching FORM-TYPE and FORM-NAME (LOCATE-FORM-IN-NODES
documents the matching rules in full).  Returns (values NODE TYPE SKIPPED): the
node, or NIL when nothing matches, the lower-cased head name that matched (the
one a \"not found\" message should list forms of when nothing did), and, when
NODE is a form the reader skipped for its feature expression, that skipped node
of NODES (NODE then being INACTIVE-FORM-NODES' reading of it).  Signals a Lisp
error when LOCATE-FORM-IN-NODES reports one instead (an out-of-range [N] index,
ambiguous matches or form_type, or an empty FORM-NAME) -- the contract
lisp-edit-form and lisp-patch-form already rely on.

With TEXT, the file NODES were parsed from, a form under a feature expression
false in this process can be the target too (issue #321), read under READTABLE
in PACKAGE-NAME:
  - FORM-NAME opening with feature expressions (\"#+ecl impl\") chooses among
    the forms, read or skipped, written under those expressions (FEATURE-KEY);
  - a plain FORM-NAME matches the forms the reader read, as it always has, and
    only when none matches, the skipped ones.
So a definition and its skipped twin never make each other ambiguous: the one
this process reads is the plain name's, the other its expressions'.
Last, a plain FORM-NAME reaches a definition directly inside a wrapper
(WRAPPED-DEFINITION-NODES) when no top-level form has it: NODE is then that
nested node, which is not one of NODES. The literal and indexed readings
of a bracketed name each follow this order independently."
  (let ((key (and text (nth-value 1 (%split-feature-qualified-name form-name))))
        (inactive nil)
        (inactive-loaded-p nil))
    (labels ((skipped ()
               ;; Both readings must see the same nodes. Read inactive forms
               ;; only when needed, even if the list turns out to be empty.
               (unless inactive-loaded-p
                 (setf inactive (inactive-form-nodes nodes text readtable package-name)
                       inactive-loaded-p t))
               inactive)
             (lookup (base-name index)
               (flet ((try (candidates)
                        (multiple-value-bind (node reason type)
                            (%locate-reading candidates form-type form-name base-name index)
                          (when (or node reason)
                            (return-from lookup (values node reason type)))
                          (values nil nil type))))
                 (try nodes)
                 (try (mapcar #'cdr (skipped)))
                 (try (wrapped-definition-nodes nodes)))))
      (multiple-value-bind (node reason type)
          (cond
            ((null text) (locate-form-in-nodes nodes form-type form-name))
            (key
             (let ((candidates
                     (remove key
                             (append (remove-if-not (lambda (n) (eq :expr (cst-node-kind n)))
                                                    nodes)
                                     (mapcar #'cdr (skipped)))
                             :key (lambda (n) (feature-key text (cst-node-start n)))
                             :test-not #'equal)))
               (locate-form-in-nodes (sort candidates #'< :key #'cst-node-start)
                                     form-type form-name)))
            (t (%resolve-form-name form-name #'lookup)))
        (when reason (error "~A" reason))
        (values node type (car (rassoc node inactive)))))))

(defparameter *not-found-forms-listed* 30
  "Most top-level forms a \"not found\" error lists to choose from.")

(defun %forms-listing (nodes form-type &optional inactive text)
  "Return the sentence a \"not found\" error ends with: the top-level forms of
FORM-TYPE among NODES, each written as \"(type name)\" -- or, when there is none
of that type, every top-level form -- so the caller can pick the right
form_type and form_name instead of guessing again.  INACTIVE, the forms
INACTIVE-FORM-NODES read from TEXT, are listed in their place in the file with
their feature expressions in front, \"#+ecl (defun impl)\", and the sentence
then says how to name one."
  (let* ((inactive-nodes (mapcar #'cdr inactive))
         ;; Each entry is (TYPE DISPLAY PREFIX NAME); PREFIX only for a form the
         ;; reader skipped.
         (forms (loop for node in (merge 'list
                                         (remove :expr nodes :key #'cst-node-kind
                                                             :test-not #'eq)
                                         (copy-list inactive-nodes)
                                         #'< :key #'cst-node-start)
                      for value = (cst-node-value node)
                      when (and (consp value) (symbolp (car value)))
                        collect (let* ((type (string-downcase (symbol-name (car value))))
                                       (name (and (consp (cdr value))
                                                  (car (last (ignore-errors
                                                              (%definition-candidates
                                                               value type))))))
                                       (prefix (and (member node inactive-nodes :test #'eq)
                                                    (feature-key text (cst-node-start node)))))
                                  (list type
                                        (format nil "~@[~A ~](~A~@[ ~A~])" prefix type name)
                                        prefix
                                        name))))
         (same-type (remove form-type forms :key #'first :test-not #'string=))
         (shown (let ((all (or same-type forms)))
                  (subseq all 0 (min (length all) *not-found-forms-listed*))))
         (extra (max 0 (- (length (or same-type forms)) *not-found-forms-listed*)))
         (example (find-if (lambda (entry) (and (third entry) (fourth entry))) shown)))
    (if (null forms)
        "The file holds no top-level forms."
        (format nil "~A: ~{~A~^, ~}~:[~*~;, … ~D more~].~@[ ~A~]"
                (if same-type
                    (format nil "Its ~A forms are" form-type)
                    (format nil "There is no ~A form here; its top-level forms are" form-type))
                (mapcar #'second shown)
                (plusp extra)
                extra
                (and example
                     (format nil "A form shown after #+/#- is not read in this server (its ~
                                  feature expression is false here); name it with its ~
                                  expressions in front, as in form_name ~S."
                             (format nil "~A ~A" (third example) (fourth example))))))))

(defun %detect-readtable-before-node (nodes target)
  "Return the readtable designator active before TARGET, or NIL.
Scans NODES in order and only considers IN-READTABLE forms that appear
before TARGET's start position."
  (let ((target-start (cst-node-start target))
        (result nil))
    (dolist (node nodes result)
      (when (>= (cst-node-start node) target-start)
        (return result))
      (when (and (typep node 'cst-node)
                 (eq (cst-node-kind node) :expr))
        (let ((designator (%in-readtable-form-p (cst-node-value node))))
          (when (and designator (not (eq designator :current)))
            (setf result designator)))))))

(defun %delimiter-failure-p (condition)
  "Return T when CONDITION says the default reader ran out of input
(END-OF-FILE, including cst's UNTERMINATED-SOURCE: a missing \")\", but also
an unterminated string or #| comment, since \" and #| are macro characters
too) or met a stray \")\" (cst's STRAY-RIGHT-PARENTHESIS, which cst raises
itself on both its parsing paths). Every other reader failure -- an unknown
dispatch macro such as #? -- is not counted. Even a delimiter
failure is not proof that the file is broken (a reader macro supplied through
the readtable parameter could consume the offending characters), which is why
fs-write-file additionally requires the caller to opt in before overwriting."
  (or (typep condition 'end-of-file)
      (typep condition 'stray-right-parenthesis)))

(defun %reader-repair-reason (cause text)
  "Return the specific non-delimiter failure that permits a whole-file repair.
The nesting check runs before readtable selection. A misplaced comma is
evidence only in the absence of custom syntax, as for an unreadable #."
  (cond ((typep cause 'lisp-nesting-limit) :nesting-limit)
        ((and (typep cause 'eclector.reader:unquote-not-inside-backquote)
              ;; A project can install plain macro characters from its
              ;; system definition without an IN-READTABLE in the source.
              (not (find-if (lambda (ch) (find ch "[]{}$")) text))
              (standard-reader-candidate-p text))
         :misplaced-comma)))

(defun %missing-symbol-failure-p (condition)
  "True when CONDITION is SBCL's reader refusing a package-qualified symbol
because a package this process has lacks it (\"Symbol X not found in the P
package\", \"... is not external\") or locks it against the intern.  The source
reader reads such a token as a stand-in (issue #320), but SBCL's reader, which
reads a file under a named readtable, can only intern the symbol into the
server's package, so the parse stops there instead.  No readtable argument
changes that, so -- like a delimiter failure -- it opens the overwrite path."
  (or (typep condition 'sb-ext:package-locked-error)
      (and (typep condition 'sb-int:simple-reader-package-error)
           (let ((control (simple-condition-format-control condition)))
             (and (stringp control)
                  (or (search "not found" control :test #'char-equal)
                      (search "not external" control :test #'char-equal)))))))

(defun %reader-level-failure-p (condition)
  "Return T when the reader itself rejected the text for a reason other than
a delimiter: an unknown dispatch macro such as #?. Only such a
failure makes a bracket verdict of the standard-syntax scan a finding rather
than an instruction. END-OF-FILE is not a READER-ERROR and is excluded anyway
as a delimiter failure; the edit tools' own synthesized errors (\"content is
empty\", \"multiple top-level forms\") are plain ERRORs and do not count, so
a genuinely stray ) keeps its instruction."
  (and (typep condition 'reader-error)
       (not (%delimiter-failure-p condition))))

(defun %project-relative-path (path)
  "Return PATH written relative to *PROJECT-ROOT*, or NIL when it lies outside.
fs-write-file takes only a project-relative path, so that is the form any
instruction naming it has to give."
  (let ((root (ignore-errors
               (ensure-directory-pathname
                (truename (ensure-directory-pathname *project-root*))))))
    (and root
         ;; ENSURE-PATHNAME, not PATHNAME: callers pass a namestring, and
         ;; PATHNAME would read [ and ] as wildcard syntax, so the SUBPATHP
         ;; below saw a wild pathname and signalled instead of answering.
         (subpathp (uiop:ensure-pathname path) root)
         ;; Native: this is handed to the caller as fs-write-file's path
         ;; argument, and fs-write-file resolves it natively. NAMESTRING
         ;; escaped [ and ] for the pathname reader, so the instruction named
         ;; a path that tool would resolve to a differently-named directory.
         (ignore-errors
          (native-path-namestring
           (enough-pathname (uiop:ensure-pathname path) root))))))

(defun %rewrite-whole-file-instruction (path)
  "Return the sentence telling a caller how to rewrite PATH wholesale, or why
they cannot.  Used where no structural edit is possible at all, so rewriting
the file is the remaining path -- and where it is not, saying so beats naming
a tool that will refuse."
  (let ((relative (%project-relative-path path)))
    (if relative
        (format nil "Rewrite it whole with fs-write-file (path=~S, relative to ~
                     the project root, allow_unparseable_overwrite=true), ~
                     reading the exact bytes with fs-read-file first -- ~
                     lisp-read-file's raw mode re-joins lines."
                relative)
        "It is also outside the project root, so fs-write-file cannot rewrite it either; fix it outside cl-mcp.")))

(defun file-unparseable-message (condition)
  "Return the guidance text for CONDITION, a FILE-UNPARSEABLE-ERROR.
When the failure is recoverable (a delimiter, comma or nesting failure),
the text opens with the shared delimiter diagnosis, or the reader error when
the scan has nothing to add, and ends with an executable recovery path
(FORMAT-OVERWRITE-RECOVERY: read, hand-apply the fix, fs-write-file, which
permits overwriting such a file). A recoverable file outside the project root
-- a dependency's source, which lisp-read-file can read but fs-write-file
cannot write -- gets no recovery path, since fs-write-file would refuse the
absolute path; the text says to fix it outside cl-mcp. When the caller
supplied a readtable, no standard-syntax verdict exists: the text names the
readtable and says how the overwrite guard will decide. Otherwise the failure
is reader-level (custom reader syntax); the file keeps its
overwrite protection, so the text points at the readtable parameter instead.

Two branches handle a readtable this process does not have, told apart by who
named it. The CALLER's (READTABLE is set) gets no overwrite path: fs-write-file
re-reads the file with no readtable argument, so whether its guard is open
depends on the file rather than on this call, and a file that parses perfectly
well would be refused -- the loop this exists to end. Retrying without the
argument is what settles it. The FILE's own (UNAVAILABLE-READTABLE is set, from
a declaration the parser actually reached) does name the overwrite path,
because %FILE-UNPARSEABLE-BY-EDIT-TOOLS-P opens it for exactly that case."
  (let* ((path (file-unparseable-path condition))
         (diagnosis (file-unparseable-diagnosis condition))
         (readtable (file-unparseable-readtable condition))
         (scan-ok (getf diagnosis :ok))
         (line (getf diagnosis :unclosed-form-line))
         (fixes (getf diagnosis :likely-fixes))
         (head (if scan-ok
                   (format nil "Cannot parse ~A~@[ under readtable ~(~S~)~]: ~A"
                           path readtable (file-unparseable-cause condition))
                   (format-delimiter-diagnosis diagnosis :target path))))
    (cond
      ((file-unparseable-read-only-p condition)
       ;; For a read-only request, report the parse error and offer the raw view.
       (let ((why (cond
                    ((and readtable (file-unparseable-unavailable-readtable condition))
                     (format nil "Retry without the readtable argument: if the file needs ~
                                  none it will simply parse."))
                    ((file-unparseable-unavailable-readtable condition)
                     (format nil "The parse stops at that declaration: this server process ~
                                  has no such readtable, and nothing an agent can call ~
                                  registers one here."))
                    ((file-unparseable-missing-symbol-p condition)
                     (format nil "The server's package lacks that symbol, and under a named ~
                                  readtable SBCL's reader cannot read past it."))
                    (readtable
                     (format nil "Under a custom readtable a reader macro may consume what ~
                                  looks like a delimiter, so no standard-syntax diagnosis is ~
                                  offered.")))))
         (format nil "~A~@[~%~A~]~:[~;~%The forms before it can still be edited with ~
                      lisp-edit-form.~]~%collapsed=false shows the file's text as it is~
                      ~:[.~;; to repair it, lisp-check-parens path=~S gives the full ~
                      diagnosis and the steps.~]"
                 (if (file-unparseable-unreadable-dispatch condition)
                     (format nil "Cannot parse ~A: ~A" path
                             (apply #'format-unreadable-dispatch
                                    (file-unparseable-unreadable-dispatch condition)))
                     head)
                 why
                 (file-unparseable-editable-prefix-p condition)
                 ;; A parenthesis problem has a repair to point at; a missing
                 ;; readtable or reader macro does not.
                 (or (file-unparseable-recoverable-p condition)
                     (file-unparseable-reader-repair condition)
                     (not scan-ok))
                 path)))
      ((file-unparseable-reader-repair condition)
       (format nil "~A~@[~%~A~]~%~A" head
               (when (eq :misplaced-comma (file-unparseable-reader-repair condition))
                 (format-misplaced-comma))
               (%rewrite-whole-file-instruction path)))
      ((file-unparseable-recoverable-p condition)
       ;; fs-write-file takes only a project-relative path, so that is the
       ;; form the instruction gives; the absolute one stays in the head.
       (let ((relative (%project-relative-path path)))
         (if relative
             (format nil "~A~%The file itself does not parse~:[, so lisp-edit-form and ~
                          lisp-patch-form cannot locate any form in it~; past its ~
                          broken form: the forms before it can still be edited with ~
                          lisp-edit-form, but this one is in the broken tail~].~%~
                          Run lisp-check-parens with path=~S to see the full diagnosis, ~
                          then ~A"
                     head (file-unparseable-editable-prefix-p condition) path
                     (format-overwrite-recovery relative
                                                :have-fix (not (null fixes))
                                                :where "above"
                                                :form-line line
                                                :fix-line (or (and fixes
                                                                   (getf (first fixes) :line))
                                                              line
                                                              (getf diagnosis :line))))
             ;; Outside the project root: neither the structural tools nor
             ;; fs-write-file can touch it, so no recovery path is promised.
             (format nil "~A~%The file does not parse, and it is outside the project ~
                          root, so fs-write-file cannot rewrite it and lisp-edit-form ~
                          cannot locate any form in it; fix it outside cl-mcp."
                     head))))
      ((and readtable (file-unparseable-unavailable-readtable condition))
       ;; Retry without the caller's missing readtable to see whether the file
       ;; needs one. fs-write-file also reads without the caller's readtable,
       ;; so this error alone says nothing about overwrite eligibility.
       (format nil "~A~%No tool registers a readtable in this process. Retry ~
                    without the readtable argument: if the file does not ~
                    actually need one it will simply parse, and if it declares ~
                    a readtable of its own the error will say so and name the ~
                    way out."
               head))
      (readtable
       (format nil "~A~%No standard-syntax diagnosis is offered under a custom ~
                    readtable (a reader macro may consume raw parentheses). Run ~
                    lisp-check-parens with path=~S: if it reports a missing or stray ~
                    parenthesis and the file uses no custom syntax at that point, ~
                    fs-write-file with allow_unparseable_overwrite=true can rewrite ~
                    it (that guard judges the file with the default reader); ~
                    otherwise fix the custom syntax the reader complained about."
               head path))
      ((file-unparseable-unavailable-readtable condition)
       ;; The file says which readtable it needs and this process does not have
       ;; it.  Telling the reader to pass that name as the readtable argument
       ;; -- what the branch below does -- sends them to a lookup that fails in
       ;; this same process, so the overwrite path is named instead, and it is
       ;; open: %FILE-UNPARSEABLE-BY-EDIT-TOOLS-P returns T for this case.
       ;; HEAD already carries the parser's own sentence, which names the
       ;; readtable and says where one has to live, so this adds only what it
       ;; does not: that the readtable argument is no way round it either, and
       ;; what is left.
       (format nil "~A~%Passing it as the readtable argument resolves the name ~
                    in this same process, and no tool registers one here, so no ~
                    structural edit of this file is possible. ~A"
               head (%rewrite-whole-file-instruction path)))
      ((file-unparseable-missing-symbol-p condition)
       ;; Not the readtable advice of the last branch: no readtable makes
       ;; SBCL's reader accept a symbol the package lacks, and
       ;; %FILE-UNPARSEABLE-BY-EDIT-TOOLS-P opens the overwrite path for it.
       (format nil "~A~%The server's package lacks that symbol -- a typo, or an API ~
                    newer than the one the cl-mcp server loaded. A file in standard ~
                    syntax reads such a symbol anyway (as a stand-in), but this one ~
                    is read under a named readtable by SBCL's reader, which could ~
                    only intern it into the server's package, so the parse stops ~
                    here; no readtable argument changes that. ~A"
               head (%rewrite-whole-file-instruction path)))
      ((file-unparseable-unreadable-dispatch condition)
       ;; No readtable reads it, so the readtable parameter is no way round
       ;; it, and %FILE-UNPARSEABLE-BY-EDIT-TOOLS-P opens the overwrite path.
       ;; Not HEAD: the reader's message ends by recommending the readtable
       ;; parameter, which cannot help here.
       (format nil "Cannot parse ~A: ~A No structural edit of this file is possible. ~A"
               path
               (apply #'format-unreadable-dispatch
                      (file-unparseable-unreadable-dispatch condition))
               (%rewrite-whole-file-instruction path)))
      (t
       ;; The reader stopped on something other than a delimiter. When the
       ;; scan also found a delimiter problem, both are shown: the reader's
       ;; complaint is what blocks parsing, and the diagnosis above may be a
       ;; second, real problem or an artifact of custom syntax.
       (format nil "~A~@[~%The reader itself reported: ~A.~]~%~
                    ~:[This~;That reader-level failure~] is not a missing or ~
                    stray parenthesis, so the overwrite path does not apply and ~
                    fs-write-file keeps refusing to overwrite the file. It may ~
                    depend on a readtable: if the file uses custom reader macros, ~
                    pass the readtable parameter (a named-readtable designator) to ~
                    lisp-edit-form / lisp-patch-form~:[.~; -- the delimiter ~
                    diagnosis above comes from the standard-syntax scan and may ~
                    then turn out to be right, or to be that syntax.~]"
               head
               (and (not scan-ok) (file-unparseable-cause condition))
               (not scan-ok)
               (not scan-ok))))))

(define-condition file-unparseable-error (error)
  ((path :initarg :path :reader file-unparseable-path)
   (diagnosis :initarg :diagnosis :reader file-unparseable-diagnosis)
   (cause :initarg :cause :reader file-unparseable-cause)
   (readtable :initarg :readtable :initform nil
              :reader file-unparseable-readtable)
   (recoverable :initarg :recoverable :initform nil
                :reader file-unparseable-recoverable-p)
   (reader-repair :initarg :reader-repair :initform nil
                  :reader file-unparseable-reader-repair)
   (editable-prefix :initarg :editable-prefix :initform nil
                    :reader file-unparseable-editable-prefix-p)
   (unavailable-readtable :initarg :unavailable-readtable :initform nil
                          :reader file-unparseable-unavailable-readtable
                          :documentation
                          "The readtable the file's own (in-readtable ...) names, when this
process cannot resolve it; NIL otherwise. Set by
MAKE-FILE-UNPARSEABLE-CONDITION from the file's text.")
   (unreadable-dispatch :initarg :unreadable-dispatch :initform nil
                        :reader file-unparseable-unreadable-dispatch
                        :documentation
                        "(LINE COLUMN SUB-CHAR) of a # no standard readtable reads
(UNREADABLE-DISPATCH-POSITION), when the reader failed on something other than
a delimiter and no readtable was supplied; NIL otherwise.")
   (read-only :initarg :read-only :initform nil
              :reader file-unparseable-read-only-p
              :documentation
              "T when the tool that met the file only reads it (lisp-read-file): the
message then says what stopped the parse and where, and names no write path --
the file may well be a dependency's, which reading it is no reason to rewrite.")
   (missing-symbol :initarg :missing-symbol :initform nil
                   :reader file-unparseable-missing-symbol-p
                   :documentation
                   "T when SBCL's reader stopped on a qualified symbol a package of this
process lacks (%MISSING-SYMBOL-FAILURE-P), which happens only under a named
readtable: the source reader reads such a token as a stand-in."))
  (:report (lambda (c s) (write-string (file-unparseable-message c) s)))
  (:documentation "Signaled when the target file cannot be parsed into top-level forms.
RECOVERABLE marks delimiter failures. READER-REPAIR distinguishes a misplaced
comma in standard syntax and the nesting limit for whole-file guidance.
READTABLE is the designator the caller supplied, if any: under a custom
readtable no standard-syntax verdict is attached (DIAGNOSIS is then a plain
balanced plist and RECOVERABLE is NIL), and the message says so.
EDITABLE-PREFIX is T when the parse still returned the forms before the
breakage (the lenient CL-reader pass after an IN-READTABLE switch does), so
those forms remain editable and the message must not claim that no form can
be located.
UNAVAILABLE-READTABLE names the readtable the file itself declares when this
process cannot resolve it. Nothing an agent can call registers a readtable
here, so such a file has no structural path at all: the message says so rather
than recommending the readtable argument, and fs-write-file lets it be
rewritten whole (%FILE-UNPARSEABLE-BY-EDIT-TOOLS-P's :READTABLE-UNAVAILABLE
verdict)."))

(defun make-file-unparseable-condition (abs text cause &key readtable editable-prefix
                                                               read-only)
  "Return a FILE-UNPARSEABLE-ERROR for the file at ABS whose TEXT failed to
parse with CAUSE, the condition PARSE-TOP-LEVEL-FORMS signalled or returned as
its second value. Under a caller-supplied READTABLE the standard delimiter scan
is not evidence (a reader macro may consume raw parentheses), so no scan-based
diagnosis or recoverable verdict is attached; the message explains the
situation instead. EDITABLE-PREFIX says the lenient pass returned the forms
before the breakage, which lisp-edit-form can still address. This is the one
place the classification is made: %LOCATE-TARGET-FORM signals the condition
through SIGNAL-FILE-UNPARSEABLE, and lisp-read-file renders its message under
the forms it could still show."
  (setf text (mask-script-header text))
  (make-condition 'file-unparseable-error
                  :path (native-path-namestring abs)
                  :readtable readtable
                  :read-only read-only
                  :editable-prefix editable-prefix
                  ;; Under a readtable -- the caller's, or one the file declares
                  ;; and this process lacks -- the standard delimiter scan is no
                  ;; evidence: the syntax it would judge is not the file's.
                  :diagnosis (if (or readtable (typep cause 'readtable-unavailable))
                                 (list :ok t)
                                 (diagnose-delimiters text))
                  :recoverable (and (null readtable) (%delimiter-failure-p cause))
                  :reader-repair (and (null readtable) (%reader-repair-reason cause text))
                  ;; From the parser, which had actually reached a real
                  ;; top-level (in-readtable ...) form -- not from scanning the
                  ;; text, which cannot tell a declaration from a mention in a
                  ;; comment, a string or a quoted list, or from one further
                  ;; down the file than the reader ever got.
                  :unavailable-readtable
                  (and (typep cause 'readtable-unavailable)
                       (readtable-unavailable-designator cause))
                  :unreadable-dispatch
                  (and (null readtable)
                       (not (%delimiter-failure-p cause))
                       (not (%reader-repair-reason cause text))
                       (not (typep cause 'readtable-unavailable))
                       (multiple-value-bind (line column sub-char)
                           (unreadable-dispatch-position text)
                         (and line (list line column sub-char))))
                  :missing-symbol (and (null readtable)
                                       (%missing-symbol-failure-p cause))
                  :cause (sanitize-condition-text cause)))

(defun signal-file-unparseable (abs text cause &key readtable editable-prefix read-only)
  "Signal the FILE-UNPARSEABLE-ERROR MAKE-FILE-UNPARSEABLE-CONDITION builds for
ABS, TEXT and CAUSE. Never returns."
  (error (make-file-unparseable-condition abs text cause
                                         :readtable readtable
                                         :editable-prefix editable-prefix
                                         :read-only read-only)))

(defconstant +edit-guard-version+ 1
  "The only value GUARD's version field may carry for CHECK-EDIT-GUARD to
accept it (design doc 2026-09-16-clos-describe-fail-closed, section 4.1).")

(defun %guard-conflict (reason expected actual)
  "Build one of CHECK-EDIT-GUARD's CONFLICT values: a plist (:REASON REASON
:EXPECTED EXPECTED :ACTUAL ACTUAL). EXPECTED and ACTUAL are run through
SANITIZE-FOR-JSON, since ACTUAL -- and sometimes EXPECTED -- echoes a value
read from GUARD, a caller-supplied argument; SANITIZE-FOR-JSON also coerces
a non-string value to one."
  (list :reason reason
        :expected (sanitize-for-json expected)
        :actual (sanitize-for-json actual)))

(define-condition edit-guard-conflict-error (error)
  ((conflict :initarg :conflict :reader edit-guard-conflict))
  (:report
   (lambda (condition stream)
     (let ((conflict (edit-guard-conflict condition)))
       (format stream
               "Edit guard conflict: ~A (expected: ~A; actual: ~A). Call ~
                clos-describe again for a fresh edit_guard and retry with ~
                it; do not retry without a guard or through another tool."
               (getf conflict :reason) (getf conflict :expected)
               (getf conflict :actual)))))
  (:documentation
   "Signaled by %LOCATE-TARGET-FORM when a caller's GUARD argument no longer
matches the file or form it was observed on (design doc section 4.2), on the
verdict of %CHECK-EDIT-GUARD-PRE-PARSE before the parse (checks 1-4) or of
CHECK-EDIT-GUARD once the target is matched (all six). CONFLICT (reader
EDIT-GUARD-CONFLICT) is a plist (:REASON string :EXPECTED string :ACTUAL
string) naming the first of the six checks that failed. Always signaled
before %LOCATE-TARGET-FORM returns a value, so its caller -- LISP-EDIT-FORM
in src/lisp-edit-form.lisp -- never sees, and so never writes, content that
disagrees with GUARD: no name-only fallback, no adopting the new digest and
continuing."))

(defun %guard-field (guard name)
  "Return GUARD's NAME field, or NIL when GUARD is not a hash-table or carries
no such field. GUARD is an edit_guard JSON object (design doc section 4.1)
that reached this file straight from a caller, so every field is read through
here rather than assuming the object has the shape it should."
  (and (hash-table-p guard) (gethash name guard)))

(defconstant +edit-guard-token-separator+ #\|
  "The character separating the fields of an edit guard token.

Chosen because none of the five fields written before abs_path can contain
it: a decimal version, two decimal offsets and two digests, each of which is
an algorithm name, a colon and hex digits.  Only abs_path can, which is why
the token carries it last and unsplit.")

(defparameter *edit-guard-path-escaped-characters* '(#\% #\[ #\])
  "Characters %ENCODE-GUARD-PATH escapes besides the separator and the control
characters.

#\\% introduces an escape, so it has to escape itself.  #\\[ and #\\] are the
brackets clos-describe prints the token inside -- [guard: TOKEN] -- and a
reader that takes the text between that marker and the first ] is reading it
the only way the printed line allows.  A ] in the path would end the token
early for such a reader, so it is escaped here even though the parser itself
would not have minded it.")

(defun %encode-guard-path (path)
  "Return PATH with every character that would break a one-line token
percent-encoded: the separator, the characters of
*EDIT-GUARD-PATH-ESCAPED-CHARACTERS*, and every control character.

A path is the one field a caller does not choose, and on this platform it may
hold anything but a null byte.  Two characters in it used to reach the printed
token intact and break the one thing the token is for.  A newline put a line
break inside [guard: ...], so a client copying the line it could see got half
a guard.  A ] ended the token early for a client reading to the first one, so
what it took away named a path that was never there -- refused by the guard
checks, correctly, but refusing an edit whose guard had been observed
perfectly well."
  (with-output-to-string (out)
    (loop for ch across path
          for code = (char-code ch)
          do (if (or (char= ch +edit-guard-token-separator+)
                     (member ch *edit-guard-path-escaped-characters*)
                     (< code 32)
                     (= code 127))
                 (format out "%~2,'0X" code)
                 (write-char ch out)))))

(defun %decode-guard-path (text)
  "Return TEXT with the %XX escapes %ENCODE-GUARD-PATH wrote read back.

Returns NIL when an escape is truncated or is not two hexadecimal digits, so
a token damaged in transit is refused outright rather than decoded into some
other path that might still name a real file."
  (let ((out (make-string-output-stream))
        (i 0)
        (n (length text)))
    (loop while (< i n)
          do (let ((ch (char text i)))
               (if (char= ch #\%)
                   (let ((hi (and (< (+ i 1) n) (digit-char-p (char text (+ i 1)) 16)))
                         (lo (and (< (+ i 2) n) (digit-char-p (char text (+ i 2)) 16))))
                     (unless (and hi lo)
                       (return-from %decode-guard-path nil))
                     (write-char (code-char (+ (* 16 hi) lo)) out)
                     (incf i 3))
                   (progn (write-char ch out)
                          (incf i)))))
    (get-output-stream-string out)))

(defun format-edit-guard-token (guard)
  "Return GUARD, an edit_guard JSON object, as the one-line token clos-describe
prints in its content text and PARSE-EDIT-GUARD-TOKEN reads back:

  version|file_digest|form_start|form_end|form_digest|abs_path

separated by +EDIT-GUARD-TOKEN-SEPARATOR+, with abs_path percent-encoded by
%ENCODE-GUARD-PATH so that neither the separator, nor a line break, nor the
bracket that closes the printed [guard: ...] can occur inside it, and last so
that even an unencoded separator would not shear the token.  These are exactly the six fields CHECK-EDIT-GUARD reads; GUARD's path
field is left out because no check reads it, and it would repeat abs_path's
bulk on every line.

Returns NIL when GUARD is not a hash-table or lacks any of the six, so a
partial token -- one CHECK-EDIT-GUARD would refuse over a field its holder
never saw -- is never printed.  The reason this exists at all: the edit_guard
object is a sibling JSON field of the tool result, and a client that renders
only content[].text never sees it, which left the guarded-edit workflow
documented in docs/tools.md unreachable from such a client."
  (let ((version (%guard-field guard "version"))
        (file-digest (%guard-field guard "file_digest"))
        (form-start (%guard-field guard "form_start"))
        (form-end (%guard-field guard "form_end"))
        (form-digest (%guard-field guard "form_digest"))
        (abs-path (%guard-field guard "abs_path")))
    (when (and (integerp version)
               (integerp form-start) (integerp form-end)
               (stringp file-digest) (plusp (length file-digest))
               (stringp form-digest) (plusp (length form-digest))
               (stringp abs-path) (plusp (length abs-path)))
      (with-output-to-string (out)
        (flet ((sep () (write-char +edit-guard-token-separator+ out)))
          ;; ~D rather than PRINC: it binds *PRINT-BASE* to 10 and
          ;; *PRINT-RADIX* to false, so an offset comes out as the decimal
          ;; PARSE-EDIT-GUARD-TOKEN reads back whatever printer control
          ;; variables happen to be bound around this call.
          (format out "~D" version) (sep)
          (write-string file-digest out) (sep)
          (format out "~D" form-start) (sep)
          (format out "~D" form-end) (sep)
          (write-string form-digest out) (sep)
          (write-string (%encode-guard-path abs-path) out))))))

(defun %split-edit-guard-token (token)
  "Return TOKEN's six fields as a list of strings, or NIL when it holds fewer.
Only the first five separators split; the sixth field is whatever is left, so
an abs_path containing +EDIT-GUARD-TOKEN-SEPARATOR+ comes back whole."
  (let ((fields '())
        (start 0))
    (loop repeat 5
          do (let ((sep (position +edit-guard-token-separator+ token :start start)))
               (unless sep
                 (return-from %split-edit-guard-token nil))
               (push (subseq token start sep) fields)
               (setf start (1+ sep))))
    (nreverse (cons (subseq token start) fields))))

(defun %parse-guard-offset (text)
  "Return TEXT as a non-negative integer, or NIL unless TEXT is written as one
in full: PARSE-INTEGER with :junk-allowed stops at the first non-digit and
would read \"12abc\" as 12, which must not pass for an offset into a file."
  (multiple-value-bind (value end)
      (parse-integer text :junk-allowed t)
    (and value (= end (length text)) (<= 0 value) value)))

(defun parse-edit-guard-token (token)
  "Return the edit_guard object TOKEN encodes: a hash-table carrying the six
fields CHECK-EDIT-GUARD reads, built from the string FORMAT-EDIT-GUARD-TOKEN
wrote.  No check is run here; the object goes on to the same six.

Signals EDIT-GUARD-CONFLICT-ERROR when TOKEN is not one, rather than
returning NIL.  A token a caller mistyped, truncated or copied from the wrong
line has to refuse the edit exactly as a stale guard does: returning NIL would
let the call continue as if no guard had been asked for, which is the one
outcome a caller that passed a guard must never get."
  (let ((fields (and (stringp token) (%split-edit-guard-token token))))
    (destructuring-bind (&optional version file-digest form-start form-end
                         form-digest abs-path)
        (or fields '())
      (let ((version-value (and version (%parse-guard-offset version)))
            (start-value (and form-start (%parse-guard-offset form-start)))
            (end-value (and form-end (%parse-guard-offset form-end)))
            (path-value (and abs-path (%decode-guard-path abs-path))))
        (unless (and version-value start-value end-value
                     (plusp (length file-digest))
                     (plusp (length form-digest))
                     (plusp (length path-value)))
          (error 'edit-guard-conflict-error
                 :conflict
                 (%guard-conflict
                  (concatenate 'string
                               "guard token is malformed; copy the [guard: ...] token "
                               "clos-describe printed, verbatim and whole")
                  "version|file_digest|form_start|form_end|form_digest|abs_path"
                  token)))
        (let ((guard (make-hash-table :test #'equal)))
          (setf (gethash "version" guard) version-value
                (gethash "file_digest" guard) file-digest
                (gethash "form_start" guard) start-value
                (gethash "form_end" guard) end-value
                (gethash "form_digest" guard) form-digest
                (gethash "abs_path" guard) path-value)
          guard)))))

(defun normalize-edit-guard (guard)
  "Return GUARD as the hash-table the six checks read.

A hash-table is the edit_guard JSON object itself and is returned unchanged.
A string is the compact token clos-describe prints, and is read by
PARSE-EDIT-GUARD-TOKEN -- which signals rather than returning NIL when it is
malformed, so a guard that cannot be understood refuses the edit instead of
silently becoming no guard at all.  NIL means no guard was asked for."
  (if (stringp guard)
      (parse-edit-guard-token guard)
      guard))

(defun %check-edit-guard-pre-parse (guard abs-path snapshot)
  "Run checks 1-4 of CHECK-EDIT-GUARD against GUARD, ABS-PATH and SNAPSHOT --
the checks that need no matched form, and so can run before SNAPSHOT's text is
parsed. Returns (VALUES OK-P CONFLICT) in the same shape CHECK-EDIT-GUARD
returns, CONFLICT naming the first of the four, in order, that failed:

 1. GUARD's version is the one this function supports (+EDIT-GUARD-VERSION+).
 2. GUARD's abs_path names the same file as ABS-PATH.
 3. GUARD's file_digest matches SNAPSHOT's own digest of the whole file.
 4. GUARD's form_start/form_end lie within SNAPSHOT's text, with form_end
    greater than form_start.

%LOCATE-TARGET-FORM runs these as soon as it has SNAPSHOT, so a file that
changed after GUARD observed it is reported as a guard conflict even when the
lookup that follows would fail -- the observed form renamed or deleted, its
name now ambiguous, or the file no longer parsing at all. Without this early
pass those cases end in a plain \"not found\", \"Multiple matches\" or
unparseable-file error that says nothing about the guard, even though the
change the guard exists to catch is exactly what caused them."
  (let ((version (%guard-field guard "version"))
        (guard-abs-path (%guard-field guard "abs_path"))
        (guard-file-digest (%guard-field guard "file_digest"))
        (form-start (%guard-field guard "form_start"))
        (form-end (%guard-field guard "form_end"))
        (text (getf snapshot :text))
        (file-digest (getf snapshot :digest)))
    (cond
      ((not (eql version +edit-guard-version+))
       (values nil (%guard-conflict "unsupported guard version"
                                     +edit-guard-version+ version)))
      ((not (and (stringp guard-abs-path) (string= guard-abs-path abs-path)))
       (values nil (%guard-conflict "abs_path does not match the file being edited"
                                     abs-path guard-abs-path)))
      ((not (and (stringp guard-file-digest) (stringp file-digest)
                 (string= guard-file-digest file-digest)))
       (values nil (%guard-conflict
                    "file changed since the guard observed it (file_digest mismatch)"
                    guard-file-digest (or file-digest "unavailable"))))
      ((not (and (integerp form-start) (integerp form-end)
                 (<= 0 form-start) (<= form-end (length text))
                 (> form-end form-start)))
       (values nil (%guard-conflict
                    "form_start/form_end are not a valid range in the file"
                    (format nil "0 <= form_start < form_end <= ~D" (length text))
                    (format nil "form_start=~A form_end=~A" form-start form-end))))
      (t (values t nil)))))

(defun %check-edit-guard-post-match (guard snapshot node)
  "Run checks 5-6 of CHECK-EDIT-GUARD against GUARD, SNAPSHOT and NODE -- the
checks that need NODE, the CST node LOCATE-FORM-IN-NODES matched by form_type
and form_name in that same SNAPSHOT, and so can only run once the lookup has
succeeded. Returns (VALUES OK-P CONFLICT) in the same shape
CHECK-EDIT-GUARD returns, CONFLICT naming the first of the two that failed:

 5. NODE's own CST span is exactly form_start/form_end -- the form a plain
    form_type/form_name search resolves to today is the same span GUARD
    observed, not a different definition that merely shares the name.
 6. When GUARD carries a form_digest, it matches SNAPSHOT-RANGE-DIGEST of
    that range. Absent entirely, this check is skipped; a non-NIL value
    that is not a matching digest string still fails it.

Assumes %CHECK-EDIT-GUARD-PRE-PARSE has already passed, which is what makes
form_start/form_end safe to compare here: CHECK-EDIT-GUARD runs both parts in
order, and %LOCATE-TARGET-FORM reaches the lookup only after the pre-parse
part passed."
  (let ((form-start (%guard-field guard "form_start"))
        (form-end (%guard-field guard "form_end"))
        (guard-form-digest (%guard-field guard "form_digest")))
    (cond
      ((not (and (= (cst-node-start node) form-start)
                 (= (cst-node-end node) form-end)))
       (values nil (%guard-conflict
                    "the form moved, was replaced, or was deleted since the guard observed it"
                    (format nil "start=~D end=~D" form-start form-end)
                    (format nil "start=~D end=~D"
                            (cst-node-start node) (cst-node-end node)))))
      ((and guard-form-digest
            (not (and (stringp guard-form-digest)
                      (equal guard-form-digest
                             (snapshot-range-digest snapshot form-start form-end)))))
       (values nil (%guard-conflict
                    "form content changed since the guard observed it (form_digest mismatch)"
                    guard-form-digest
                    (or (snapshot-range-digest snapshot form-start form-end)
                        "unavailable"))))
      (t (values t nil)))))

(defun check-edit-guard (guard abs-path snapshot node)
  "Verify GUARD, an edit_guard JSON object (design doc section 4.1), against
ABS-PATH (a namestring for the file about to be edited), SNAPSHOT (a plist
from CL-MCP/SRC/SOURCE-SNAPSHOT:READ-SOURCE-SNAPSHOT read for this same
edit), and NODE (the CST node LOCATE-FORM-IN-NODES matched by form_type and
form_name in that same SNAPSHOT). Returns (VALUES OK-P CONFLICT): OK-P is T
when every check below passes, with CONFLICT then NIL; otherwise OK-P is NIL
and CONFLICT is a plist (:REASON string :EXPECTED string :ACTUAL string)
naming the first check, in order, that failed.

Never reads or parses anything itself: SNAPSHOT and NODE are taken as given,
so this always judges the exact bytes %LOCATE-TARGET-FORM is about to splice
an edit into, never a second, possibly different, read.

The checks, in order (design doc section 4.2), split over two functions by
what each needs:
 1. GUARD's version is the one this function supports (+EDIT-GUARD-VERSION+).
 2. GUARD's abs_path names the same file as ABS-PATH.
 3. GUARD's file_digest matches SNAPSHOT's own digest of the whole file.
 4. GUARD's form_start/form_end lie within SNAPSHOT's text, with form_end
    greater than form_start.
      -- 1-4 are %CHECK-EDIT-GUARD-PRE-PARSE: no matched form needed.
 5. NODE's own CST span is exactly form_start/form_end -- the form a plain
    form_type/form_name search resolves to today is the same span GUARD
    observed, not a different definition that merely shares the name.
 6. When GUARD carries a form_digest, it matches SNAPSHOT-RANGE-DIGEST of
    that range. Absent entirely, this check is skipped; a non-NIL value
    that is not a matching digest string still fails it.
      -- 5-6 are %CHECK-EDIT-GUARD-POST-MATCH: NODE needed.

%LOCATE-TARGET-FORM calls %CHECK-EDIT-GUARD-PRE-PARSE by itself, before the
parse, so a file that changed after GUARD observed it conflicts even when the
lookup that would produce NODE fails; it then calls this function at the point
where NODE exists. Re-running 1-4 here judges the same GUARD against the same
SNAPSHOT and so cannot reach a different verdict, and costs four comparisons
against values already in hand -- worth it to keep all six checks and their
order visible at the call site that decides whether the edit proceeds."
  (multiple-value-bind (ok-p conflict)
      (%check-edit-guard-pre-parse guard abs-path snapshot)
    (if ok-p
        (%check-edit-guard-post-match guard snapshot node)
        (values nil conflict))))

(defstruct (form-location (:constructor %make-form-location) (:copier nil))
  "A form matched in a particular source text.

Slots:
  PATH -- absolute pathname of the source file.
  TEXT -- complete source text used for the lookup, including in-memory edits.
  NODES -- top-level CST nodes, with NODE in place of the skipped node when
           INACTIVE-P is true.
  NODE -- CST node of the matched form, possibly inside a top-level wrapper.
  TYPE -- lower-cased head name that matched the requested form type.
  PACKAGE-NAME -- name from the file's first IN-PACKAGE, or NIL.
  INACTIVE-P -- true when the reader skipped the matched form because its
                feature expression is false in this image."
  (path nil :read-only t)
  (text nil :read-only t)
  (nodes nil :read-only t)
  (node nil :read-only t)
  (type nil :read-only t)
  (package-name nil :read-only t)
  (inactive-p nil :read-only t))

(defun form-location-snippet (location)
  "Return the matched form's source slice from LOCATION."
  (let ((node (form-location-node location)))
    (subseq (form-location-text location) (cst-node-start node) (cst-node-end node))))

(defun skipped-prefix-forms (target)
  "Return skipped sibling forms consumed by the reader prefixes on TARGET.
A true outer conditional may consume the next expression after an inactive
one. Only inspect the prefix chain, leaving nested forms in the body alone."
  (loop for node = target then child
        for child = (source-form-child node)
        while child
        append (loop for sibling in (cst-node-children node)
                     when (%skipped-feature-node-p sibling) collect sibling)))

(defun %conditional-argument-problem (location operation spliced)
  "Return a diagnostic if the edit could redirect a stacked conditional, else NIL.
SPLICED is the complete replacement or insertion, including any retained prefix."
  (let* ((text (form-location-text location))
         (nodes (form-location-nodes location))
         (target (form-location-node location))
         (line (cst-node-start-line target))
         (from (cst-node-start target))
         (end (cst-node-end target))
         (wrapper (%target-wrapper-body nodes target))
         (siblings (if wrapper (cst-node-children wrapper) nodes))
         (start (and spliced (%form-start spliced))))
    (flet ((refuse (control &rest args)
             (return-from %conditional-argument-problem
               (format nil "Cannot ~(~A~) at line ~D: ~?" operation line control args))))
      (ecase operation
        ((:replace :delete :patch)
         (let ((before (%conditional-expressions text from))
               (after (and start (%conditional-expressions spliced start))))
           ;; A skipped range can include a second body. Its first definition
           ;; supplies the name, but replacing it would lose the sibling too.
           (when (and (rest before) (form-location-inactive-p location)
                      (not (eql end (%conditional-body-end text (%feature-prefix-end text from)
                                                           end))))
             (refuse "the argument of the stacked reader conditional ~A may include another ~
                      form. Separate the stacked conditionals first."
                     (feature-key text from)))
           (when (and start (equal before after))
             (return-from %conditional-argument-problem))
           ;; A prefix-only patch may deliberately repair a stack by reducing
           ;; it to one guard on exactly the same body. The check for a pending
           ;; conditional before this form still applies.
           (when (or (rest after)
                     (and (rest before)
                          (some (lambda (node)
                                  (or (eq (cst-node-kind node) :expr)
                                      (%skipped-feature-node-p node)))
                                (cdr (member target siblings)))
                          (not (and (eq operation :patch) after
                                    (string= text spliced
                                             :start1 (%feature-prefix-end text from) :end1 end
                                             :start2 (%feature-prefix-end spliced start))))))
             (refuse "changing the stacked reader conditional ~{~A~^ ~} could change which ~
                      form supplies its argument. Keep the feature expressions or patch only ~
                      the prefix to a single condition."
                     (if (rest after) after before)))))
        ((:insert-before :insert-after)
         (unless start (return-from %conditional-argument-problem))))
      (let ((conditional (%pending-conditional text siblings target (eq operation :insert-after))))
        (when conditional
          (refuse "the stacked reader conditional ~A on line ~D could lose its argument or ~
                   consume a different form. Keep the form and its feature expressions, or ~
                   separate the stacked conditionals first."
                  (feature-key text (cst-node-start conditional))
                  (cst-node-start-line conditional)))))))

(defun locate-form-in-text (abs text form-type form-name readtable)
  "Find FORM-TYPE FORM-NAME in TEXT from ABS and return its FORM-LOCATION.
Signal FILE-UNPARSEABLE-ERROR if parsing fails, or if the lenient reader stops
early and the form is absent. When the file parses and the form is absent, the
error lists available forms. TEXT may be an edit that has not been written yet."
  (let ((document
          (handler-case
              (parse-source-document text :readtable readtable :source-path abs)
            (error (e)
              (signal-file-unparseable abs text e :readtable readtable)))))
    (let ((nodes (document-nodes document))
          (swallowed (document-read-error document))
          (package-name (extract-in-package-name-from-text text)))
      (multiple-value-bind (target matched-type skipped)
          (%find-target nodes form-type form-name
                        :text text :readtable readtable :package-name package-name)
        (when skipped
          ;; Keep neighboring forms and comments discoverable for inactive targets.
          (setf nodes (substitute target skipped nodes :test #'eq)))
        (unless target
          (when swallowed
            ;; The lenient pass returned the forms before the breakage.
            (signal-file-unparseable abs text swallowed
                                    :readtable readtable
                                    :editable-prefix (and nodes t)))
          ;; No anchor exists. A skipped form still has source, even if
          ;; none of its definitions are active in this image.
          (when (and (null readtable)
                     (= (length text) (%skip-blank-and-comments (mask-script-header text) 0)))
            (error "The file holds no top-level forms. ~A"
                   (%rewrite-whole-file-instruction abs)))
          (error "Form ~A ~A not found in ~A.~%~A" form-type form-name
                 (or (%project-relative-path abs) (native-path-namestring abs))
                 ;; Definitions inside wrappers are reachable too (#322).
                 (%forms-listing (sort (append nodes (wrapped-definition-nodes nodes))
                                       #'< :key #'cst-node-start)
                                 matched-type
                                 (inactive-form-nodes nodes text readtable package-name)
                                 text)))
        ;; Top-level spans have already passed through %SPLIT-SWALLOWED-TWINS.
        ;; Inside a wrapper, deleting just the active body can leave a dangling
        ;; reader prefix, while replacing the whole range loses the skipped form.
        (when (and (not (member target nodes :test #'eq))
                   (skipped-prefix-forms target))
          (error "Cannot edit ~A ~A because its source range includes a skipped ~
                  sibling. Separate the stacked feature expressions in the wrapper first."
                 form-type form-name))
        (%make-form-location :path abs :text text :nodes nodes :node target
                             :type matched-type :package-name package-name
                             :inactive-p (and skipped t))))))

(defun %read-guarded-edit-source (abs guard)
  "Read the source and verify the file-level GUARD checks before parsing it."
  (multiple-value-bind (snapshot failure) (read-source-snapshot abs)
    (when (null snapshot)
      (error "Cannot read ~A to verify guard: ~A" (native-path-namestring abs)
             (if (eq failure :denied)
                 "read not permitted for this path"
                 failure)))
    (let ((text (getf snapshot :text)))
      ;; A snapshot does not truncate. Enforce the same cap as an unguarded read.
      (when (> (length text) *fs-read-max-bytes*)
        (error "~A exceeds the read limit (~D characters); ~
                lisp-edit-form and lisp-patch-form cannot edit files ~
                this large, and fs-write-file will not overwrite it ~
                either. Split the file or edit it outside cl-mcp."
               (native-path-namestring abs) (length text)))
      ;; Reject lossy decoding before the edit can write replacement characters.
      (when (snapshot-decode-lossy-p snapshot)
        (error "~A is not valid UTF-8: reading it replaced at least one byte ~
                with #\\?, and writing the file back would destroy that byte. ~
                lisp-edit-form and lisp-patch-form cannot edit this file; ~
                fix its encoding first."
               (native-path-namestring abs)))
      (multiple-value-bind (ok-p conflict)
          (%check-edit-guard-pre-parse guard (native-path-namestring abs) snapshot)
        (unless ok-p
          (error 'edit-guard-conflict-error :conflict conflict)))
      (values text snapshot))))

(defun %locate-target-form (file-path form-type form-name readtable &optional guard)
  "Return the FORM-LOCATION for FILE-PATH and its project-relative write path.
A GUARD may be an edit_guard object or the token printed by clos-describe.
Check the file's digest before trying to parse or locate the form so a stale
guard reports a conflict even if the form has become unreadable or disappeared.
Check the span and optional form digest against the same bytes once matched."
  ;; Reject invalid string designators before resolving the path.
  (string form-type)
  (let ((guard (normalize-edit-guard guard)))
    (multiple-value-bind (abs rel) (%normalize-paths file-path)
      (multiple-value-bind (original snapshot)
          (if guard
              (%read-guarded-edit-source abs guard)
              (multiple-value-bind (text truncated file-length) (fs-read-file abs)
                (when truncated
                  (error "~A exceeds the read limit (~@[~D bytes, ~]only ~D characters read); ~
                          lisp-edit-form and lisp-patch-form cannot edit files this large, ~
                          and fs-write-file will not overwrite it either (a truncated read ~
                          cannot prove the file is broken). Split the file or edit it ~
                          outside cl-mcp."
                         (native-path-namestring abs) file-length (length text)))
                text))
        (let ((location (locate-form-in-text abs original form-type form-name readtable)))
          (when guard
            (multiple-value-bind (ok-p conflict)
                (check-edit-guard guard (native-path-namestring abs) snapshot
                                  (form-location-node location))
              (unless ok-p
                (error 'edit-guard-conflict-error :conflict conflict))))
          (values location rel))))))

(defun %file-unparseable-by-edit-tools-p (pn &optional text)
  "Return T when PN is eligible for an explicit whole-file repair.
A delimiter failure, a misplaced comma in standard syntax, or the source
nesting limit prevents structural editing. Empty and comment-only files
have no form to edit. A generic reader failure -- an
unknown dispatch macro such as #? that may even consume delimiter-looking
characters as data -- is not evidence, since the tools' readtable parameter
may make the file editable, so the overwrite guard must stay in place.
Another case is a file whose own (in-readtable ...) names a readtable
this process cannot resolve, which PARSE-TOP-LEVEL-FORMS reports as a
CL-MCP/SRC/CST:READTABLE-UNAVAILABLE: the readtable parameter cannot make that
file editable either, because it is resolved in this process too and nothing
an agent can call registers one here, so the overwrite path is opened rather
than leaving the file with no path at all. The evidence is the parser's --
it had read the declaration as a real top-level form -- so a mention in a
comment, a string or a quoted list does not open the guard, and neither does
a declaration further down the file than the reader ever got.

The second value says why: :DELIMITER, :MISPLACED-COMMA, :NESTING-LIMIT or
:NO-FORMS (the primary value is T), :PARSED (the
file parses cleanly, so a scan verdict against it is a false positive),
:READER-LEVEL (it fails, but not on a delimiter, and a readtable this process
has could still make it editable), :READTABLE-UNAVAILABLE (the primary value
is T; see above), :MISSING-SYMBOL (the primary value is T: under a named
readtable SBCL's reader stopped on a qualified symbol a package of this process
lacks, %MISSING-SYMBOL-FAILURE-P, which no readtable parameter fixes either),
:UNREADABLE-DISPATCH (the primary value is T: the file
declares no readtable and holds a #<, #) or # and whitespace, which the standard
makes the reader reject, per UNREADABLE-DISPATCH-POSITION -- an object printed
unreadably and pasted as source, which no readtable parameter can fix either),
or :TRUNCATED. The third
value is T when the failing parse still returned forms (the lenient
CL-reader pass after an IN-READTABLE switch keeps the forms before the
breakage), so those forms remain editable with lisp-edit-form and the
guidance must not claim that no form can be located; callers consult it
only with a :DELIMITER verdict.
TEXT, when supplied by the caller (fs's %LISP-FILE-UNPARSEABLE-P has already
read the file), avoids a second read; otherwise the file is read here, and a read truncated
at the fs read cap returns NIL because a cut-off prefix of a valid file
would look unparseable.
Installed into cl-mcp/src/fs:*lisp-file-unparseable-hook* so fs-write-file
permits only the repairs described here, and called directly
by lisp-check-parens so its next-step hint rests on the same verdict."
  (multiple-value-bind (source truncated)
      (if text (values text nil) (fs-read-file pn))
    (when truncated
      (return-from %file-unparseable-by-edit-tools-p (values nil :truncated nil)))
    (setf source (mask-script-header source))
    ;; An error in the initial pass signals. After a readtable switch it
    ;; comes back as a second value, alongside the editable prefix.
    (multiple-value-bind (nodes failure)
        (handler-case (parse-top-level-forms source :source-path pn)
          (error (e) (values nil e)))
      (let ((prefix (and nodes t)))
        (cond ((null failure)
               (if (= (length source) (%skip-blank-and-comments source 0))
                   (values t :no-forms nil)
                   (values nil :parsed nil)))
              ((%delimiter-failure-p failure) (values t :delimiter prefix))
              ((typep failure 'readtable-unavailable) (values t :readtable-unavailable prefix))
              ((%missing-symbol-failure-p failure) (values t :missing-symbol prefix))
              (t
               (let ((reason (or (%reader-repair-reason failure source)
                                 (and (unreadable-dispatch-position source)
                                      :unreadable-dispatch))))
                 (if reason
                     (values t reason prefix)
                     (values nil :reader-level prefix)))))))))

;; Register at load time so fs-write-file's overwrite guard agrees with the
;; edit tools about which files are unparseable.
(setf *lisp-file-unparseable-hook* #'%file-unparseable-by-edit-tools-p)
