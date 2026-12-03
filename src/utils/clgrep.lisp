;;;; src/utils/clgrep.lisp

(defpackage #:cl-mcp/src/utils/clgrep
  (:use #:cl)
  (:import-from #:cl-ppcre
                #:scan
                #:create-scanner)
  ;; Forward through the original exported symbols so callers loaded before
  ;; the split keep their function bindings on reload.
  (:import-from #:cl-mcp/src/utils/file-discovery)
  (:export #:main
           #:grep-file
           #:extract-toplevel-form
           #:extract-form-signature
           #:extract-form-type-and-name
           #:extract-package-for-line
           #:collect-target-files
           #:target-file-p
           #:path-ignored-p
           #:root-ignore-patterns
           #:glob-to-regex
           #:semantic-grep
           #:*file-search-provider*
           #:*search-deadline*
           #:search-in-file
           #:build-package-map
           #:scan-toplevel-forms
           #:toplevel-form-start-pos
           #:toplevel-form-end-pos
           #:toplevel-form-start-line
           #:toplevel-form-end-line
           #:toplevel-form-unterminated-p))
(in-package #:cl-mcp/src/utils/clgrep)

(defun grep-file (pattern filepath &key (output *standard-output*))
  "Search for PATTERN in FILEPATH and print matching lines to OUTPUT.
   OUTPUT defaults to *standard-output* for CLI use.
   Returns the number of matches found."
  (let ((match-count 0))
    (with-open-file (stream filepath :direction :input)
      (loop for line = (read-line stream nil nil)
            for line-number from 1
            while line
            when (cl-ppcre:scan pattern line)
            do (format output "~A:~A: ~A~%" filepath line-number line)
               (incf match-count)))
    match-count))

(defun main ()
  "Entry point for the clgrep command-line tool.
   Usage: clgrep PATTERN FILE"
  (let ((args (uiop:command-line-arguments)))
    (cond
      ((< (length args) 2)
       (format *error-output* "Usage: clgrep PATTERN FILE~%")
       (uiop:quit 1))
      (t
       (let ((pattern (first args))
             (filepath (second args)))
         (handler-case
             (let ((matches (grep-file pattern filepath)))
               (when (zerop matches)
                 (uiop:quit 1)))
           (file-error (condition)
             (format *error-output* "Error: ~A~%" condition)
             (uiop:quit 2))
           (cl-ppcre:ppcre-syntax-error (condition)
             (format *error-output* "Invalid regex pattern: ~A~%" condition)
             (uiop:quit 3))))))))

(defstruct toplevel-form
  "Represents a top-level form with its position and line range.
UNTERMINATED-P is T when the form was still open at the end of the input
(a missing \")\", or an unterminated string or block comment inside it): its
END-POS is then the input length and END-LINE the last line, so that the
lines it swallowed still belong to a form."
  start-pos
  end-pos
  start-line
  end-line
  (unterminated-p nil))

(defun scan-toplevel-forms (content)
  "Scan CONTENT and return a list of TOPLEVEL-FORM structs.
   Handles strings, comments, character literals, nested block comments,
   and escape sequences correctly."
  (let ((forms nil)
        (state :normal)
        (paren-depth 0)
        (block-comment-depth 0)
        (current-line 1)
        (form-start-pos nil)
        (form-start-line nil)
        (pos 0)
        (len (length content)))
    (loop while (< pos len)
          for char = (char content pos)
          do (case state
               (:normal
                (cond
                 ;; Character literal #\x
                 ((and (char= char #\#)
                       (< (1+ pos) len)
                       (char= (char content (1+ pos)) #\\))
                  (incf pos 2)
                  (when (< pos len)
                    (when (char= (char content pos) #\Newline)
                      (incf current-line))
                    (incf pos))
                  (decf pos))
                 ;; String start
                 ((char= char #\") (setf state :string))
                 ;; Line comment
                 ((char= char #\;) (setf state :comment))
                 ;; Block comment start #|
                 ((and (char= char #\#)
                       (< (1+ pos) len)
                       (char= (char content (1+ pos)) #\|))
                  (setf state :block-comment)
                  (setf block-comment-depth 1)
                  (incf pos))
                 ;; Open paren
                 ((char= char #\()
                  (when (zerop paren-depth)
                    (setf form-start-pos pos
                          form-start-line current-line))
                  (incf paren-depth))
                 ;; Close paren
                 ((char= char #\))
                  (when (plusp paren-depth)
                    (decf paren-depth)
                    (when (zerop paren-depth)
                      (push
                       (make-toplevel-form :start-pos form-start-pos
                                           :end-pos (1+ pos)
                                           :start-line form-start-line
                                           :end-line current-line)
                       forms)
                      (setf form-start-pos nil
                            form-start-line nil))))))
               (:string
                (cond
                 ((char= char #\\) (setf state :escape))
                 ((char= char #\") (setf state :normal))))
               (:escape (setf state :string))
               (:comment
                (when (char= char #\Newline) (setf state :normal)))
               (:block-comment
                (cond
                 ;; Nested block comment start #|
                 ((and (char= char #\#)
                       (< (1+ pos) len)
                       (char= (char content (1+ pos)) #\|))
                  (incf block-comment-depth)
                  (incf pos))
                 ;; Block comment end |#
                 ((and (char= char #\|)
                       (< (1+ pos) len)
                       (char= (char content (1+ pos)) #\#))
                  (decf block-comment-depth)
                  (when (zerop block-comment-depth)
                    (setf state :normal))
                  (incf pos)))))
             (when (char= char #\Newline)
               (incf current-line))
             (incf pos))
    ;; A form still open at EOF swallows the rest of the file. Keep it, flagged,
    ;; so the lines it swallowed still belong to a form instead of vanishing
    ;; from every result; callers decide how to present it.
    (when form-start-pos
      ;; CURRENT-LINE has already moved past a trailing newline, so step back to
      ;; the last line holding content: the closing-paren path above reports that
      ;; line, and both paths must agree on what END-LINE means.
      (let ((last-line (if (and (plusp len)
                                (char= (char content (1- len)) #\Newline))
                           (1- current-line)
                           current-line)))
        (push (make-toplevel-form :start-pos form-start-pos
                                  :end-pos len
                                  :start-line form-start-line
                                  :end-line last-line
                                  :unterminated-p t)
              forms)))
    (nreverse forms)))

(defun split-lines (text)
  "Split TEXT into a list of lines."
  (let ((lines nil)
        (start 0))
    (loop for pos from 0 below (length text)
          when (char= (char text pos) #\Newline)
          do (push (subseq text start pos) lines)
             (setf start (1+ pos))
          finally (when (< start (length text))
                    (push (subseq text start) lines)))
    (nreverse lines)))

(defun truncate-form (form-text target-line form-start-line context-lines)
  "Truncate FORM-TEXT if longer than 2000 chars, keeping CONTEXT-LINES around TARGET-LINE."
  (if (<= (length form-text) 2000)
      form-text
      (let* ((lines (split-lines form-text))
             (target-relative-line (- target-line form-start-line))
             (start-context (max 0 (- target-relative-line context-lines)))
             (end-context (min (1- (length lines)) (+ target-relative-line context-lines)))
             (before-lines (when (> start-context 0)
                            (subseq lines 0 (min 2 start-context))))
             (context-lines-list (subseq lines start-context (1+ end-context)))
             (after-lines (when (< end-context (1- (length lines)))
                           (subseq lines (max (- (length lines) 2) (1+ end-context))))))
        (with-output-to-string (out)
          (when before-lines
            (dolist (line before-lines)
              (format out "~A~%" line))
            (format out "...~%~%"))

          (dolist (line context-lines-list)
            (format out "~A~%" line))

          (when after-lines
            (format out "~%...~%")
            (dolist (line after-lines)
              (format out "~A~%" line)))))))

(defun extract-toplevel-form (content target-line-number &optional (context-lines 5))
  "Extract the top-level form containing TARGET-LINE-NUMBER from CONTENT.
   If the form exceeds 2000 characters, truncate it keeping CONTEXT-LINES
   around the target line.
   Returns an alist with :text, :start-line, :end-line, :start-byte, :end-byte
   or NIL if no form is found at that line."
  (let ((forms (scan-toplevel-forms content)))
    (dolist (form forms)
      (when (and (>= target-line-number (toplevel-form-start-line form))
                 (<= target-line-number (toplevel-form-end-line form)))
        (let ((form-text (subseq content
                                 (toplevel-form-start-pos form)
                                 (toplevel-form-end-pos form))))
          (return-from extract-toplevel-form
            (list (cons :text (truncate-form form-text
                                             target-line-number
                                             (toplevel-form-start-line form)
                                             context-lines))
                  (cons :start-line (toplevel-form-start-line form))
                  (cons :end-line (toplevel-form-end-line form))
                  (cons :start-byte (toplevel-form-start-pos form))
                  (cons :end-byte (toplevel-form-end-pos form)))))))
    nil))

(defun glob-to-regex (pattern)
  "Convert a gitignore glob to a regular expression."
  (cl-mcp/src/utils/file-discovery:glob-to-regex pattern))

(defun path-ignored-p (path root-dir ignore-patterns &key (parents t))
  "Test PATH against IGNORE-PATTERNS, including its parent directories when PARENTS is true."
  (cl-mcp/src/utils/file-discovery:path-ignored-p path root-dir ignore-patterns :parents parents))

(defun root-ignore-patterns (root-dir)
  "Return the compiled ignore patterns for ROOT-DIR."
  (cl-mcp/src/utils/file-discovery:root-ignore-patterns root-dir))

(defun target-file-p (pathname)
  "Test whether PATHNAME has a Lisp source extension."
  (cl-mcp/src/utils/file-discovery:target-file-p pathname))

(defun collect-target-files (root-directory &key (recursive t) additional-file-p)
  "Collect regular source files below ROOT-DIRECTORY, respecting its ignore rules."
  (cl-mcp/src/utils/file-discovery:collect-target-files
   root-directory :recursive recursive :additional-file-p additional-file-p))

(defparameter *known-form-types*
  '("defun" "defmethod" "defgeneric" "defmacro" "define-compiler-macro"
    "defvar" "defparameter" "defconstant"
    "defclass" "defstruct" "deftype" "define-condition"
    "defpackage" "in-package"
    "defsystem" "deftest")
  "List of known form type keywords to recognize.")

(defun %definition-prefix-p (form-type)
  "Return T when FORM-TYPE names a defining macro by prefix.

   FORM-TYPE is the head token extracted from raw text, not a read symbol,
   so the comparison is done on the string. This mirrors %DEFINITION-NAMES in
   src/lisp-read-file.lisp exactly: a head whose name starts with DEF (or with
   DEFINE-, which DEF already subsumes) counts as a definition. Keeping the two
   rules identical is the point -- it is what lets clgrep classify user-defined
   defining macros such as DEFINE-RULE or DEFTHING, and stops clgrep-search and
   lisp-read-file from disagreeing about what a form is.

   This rule has a known false positive: heads like DEFAULT or DEFER also start
   with DEF and will be reported as definitions. %DEFINITION-NAMES already
   accepts that risk, so clgrep adopts the same trade-off deliberately rather
   than diverging."
  (let ((n (string-upcase form-type)))
    (or (and (>= (length n) 3) (string= n "DEF" :end1 3))
        (and (>= (length n) 7) (string= n "DEFINE-" :end1 7)))))

(defun %strip-package-qualifier (head)
  "Return HEAD without a leading package qualifier.

   A defining macro is routinely invoked through its package -- (ROUTES:DEFINE-RULE
   ...) outside the DSL's own package, and (ASDF:DEFSYSTEM ...) in this repository's
   own .asd files.  The qualifier is a property of the call site, not of the form's
   type, so it is dropped before the head is classified or reported.

   Dropping it is also what keeps clgrep in step with src/lisp-read-file.lisp's
   %DEFINITION-NAMES: that one reads the head with Eclector and looks at the
   resulting symbol, so it only ever sees the SYMBOL-NAME and never the qualifier."
  (let ((colon (position #\: head :from-end t)))
    (if colon
        (subseq head (1+ colon))
        head)))

(defparameter *wrapper-form-types*
  '("eval-when" "progn" "macrolet" "symbol-macrolet" "let" "let*" "locally" "flet"
    "labels" "with-upgradability" "compiler-let")
  "Heads of the forms a top-level definition is often wrapped in.  A match inside
one is attributed to the definition directly inside it that holds the match,
one level deep (issue #322).")

(defun %nested-definition (content form-info line-number &optional cache)
  "Return the form-info of the definition directly inside the wrapper FORM-INFO
describes (a top-level form of CONTENT) that holds LINE-NUMBER, in the shape
%FIND-FORM-FOR-LINE returns, or NIL when the form is no wrapper or the line is
in none of its definitions.  CACHE, an EQL hash table kept for one file, holds
each wrapper's children by its start byte, so a wrapper with many hits is
scanned once."
  (let* ((start (cdr (assoc :start-byte form-info)))
         (end (cdr (assoc :end-byte form-info)))
         (text (subseq content start end))
         (type-info (extract-form-type-and-name text)))
    (when (and (cdr (assoc :wrapper type-info))
               (> (length text) 2))
      ;; Its children are the top-level forms of the text inside its parens,
      ;; whose line 1 is the wrapper's first line.
      (let* ((inner (subseq text 1 (1- (length text))))
             (start-line (cdr (assoc :start-line form-info)))
             (target (1+ (- line-number start-line))))
        (dolist (child (if cache
                           (or (gethash start cache)
                               (setf (gethash start cache) (scan-toplevel-forms inner)))
                           (scan-toplevel-forms inner)))
          ;; Every child on the line is tried: on a one-line wrapper the
          ;; situation list shares the line with the definition.
          (when (<= (toplevel-form-start-line child) target (toplevel-form-end-line child))
            (let* ((child-text (subseq inner (toplevel-form-start-pos child)
                                       (toplevel-form-end-pos child)))
                   (child-info (extract-form-type-and-name child-text)))
              (when (and child-info (not (cdr (assoc :wrapper child-info))))
                (return
                  (let ((child-start-line (+ start-line (toplevel-form-start-line child) -1)))
                    (list (cons :text (truncate-form child-text line-number
                                                     child-start-line 5))
                          (cons :start-line child-start-line)
                          (cons :end-line (+ start-line (toplevel-form-end-line child) -1))
                          (cons :start-byte (+ start 1 (toplevel-form-start-pos child)))
                          (cons :end-byte (+ start 1 (toplevel-form-end-pos child)))
                          (cons :unterminated nil))))))))))))

(defun extract-form-type-and-name (form-text)
  "Extract the form type and name from FORM-TEXT.
   Returns an alist with :type and :name, or NIL if not a recognized form.
   A head is recognized when it is in *KNOWN-FORM-TYPES* or when it satisfies
   %DEFINITION-PREFIX-P, so user-defined defining macros classify too.

   The head may carry a package qualifier; %STRIP-PACKAGE-QUALIFIER removes it
   before either test runs, so the reported type is the one a caller filters on.

   Examples:
     (defun foo ...) => ((:type . \"defun\") (:name . \"foo\"))
     (defmethod bar ...) => ((:type . \"defmethod\") (:name . \"bar\"))
     (defvar *x* ...) => ((:type . \"defvar\") (:name . \"*x*\"))
     (define-rule r ...) => ((:type . \"define-rule\") (:name . \"r\"))
     (routes:define-rule r ...) => ((:type . \"define-rule\") (:name . \"r\"))"
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline) form-text)))
    (when (and (> (length trimmed) 0)
               (char= (char trimmed 0) #\())
      ;; Extract the first token (form type) and second token (name).  The head
      ;; group admits an optional PACKAGE: or PACKAGE:: prefix; without it the
      ;; colon ends the match and a qualified head parses as no form at all.
      ;; Dots and slashes are constituent characters, and every package in this
      ;; repository is slash-delimited, so both sides of the colon accept them.
      (multiple-value-bind (match groups)
          (cl-ppcre:scan-to-strings
           (concatenate
            'string
            ;; The head, with an optional PACKAGE: or PACKAGE:: prefix.
            "^\\(\\s*([a-zA-Z*+<>=/-][a-zA-Z0-9*_+./<>=-]*"
            "(?::{1,2}[a-zA-Z*][a-zA-Z0-9*_+./-]*)?)"
            ;; The name: a string read whole, a token, or a short list.
            "\\s+(\"(?:[^\"\\\\]|\\\\.)*\"|[^\\s()\"]+|\\([^)]*\\))")
           trimmed)
        (when match
          (let ((form-type (%strip-package-qualifier
                            (string-downcase (aref groups 0))))
                (form-name (aref groups 1)))
            ;; *KNOWN-FORM-TYPES* still matters for heads no prefix rule can
            ;; catch, such as IN-PACKAGE.
            (cond
              ((or (member form-type *known-form-types* :test #'string=)
                   (%definition-prefix-p form-type))
               (list (cons :type form-type)
                     (cons :name form-name)))
              ;; Any other head whose second element is a symbol is named by
              ;; it, untyped -- FiveAM's (test name ...), (in-suite name),
              ;; serapeum's (-> name ...) -- so form_types can ask for it and
              ;; the listing shows a name instead of NIL (issue #322).
              ((and (not (member form-type *wrapper-form-types* :test #'string=))
                    ;; A symbol: not a list, string, keyword, quote or number.
                    (let ((first (char form-name 0)))
                      (or (alpha-char-p first) (find first "*+%-<>=/&!?$")))
                    (not (every (lambda (ch) (or (digit-char-p ch) (find ch "+-./")))
                                form-name)))
               (list (cons :type form-type)
                     (cons :name form-name)
                     (cons :untyped t)))
              ((member form-type *wrapper-form-types* :test #'string=)
               (list (cons :type form-type)
                     (cons :name nil)
                     (cons :wrapper t))))))))))

(defun extract-balanced-sexp (text start)
  "Extract a balanced S-expression starting at position START in TEXT.
   Returns (values sexp-string end-position) or (values nil nil) if not found."
  (when (and (< start (length text))
             (char= (char text start) #\())
    (let ((depth 1)
          (pos (1+ start))
          (len (length text))
          (state :normal))
      (loop while (and (< pos len) (plusp depth))
            for char = (char text pos)
            do (case state
                 (:normal
                  (cond
                    ((char= char #\() (incf depth))
                    ((char= char #\)) (decf depth))
                    ((char= char #\") (setf state :string))
                    ((char= char #\;) (setf state :comment))
                    ((char= char #\\) (incf pos))))
                 (:string
                  (cond
                    ((char= char #\\) (incf pos))
                    ((char= char #\") (setf state :normal))))
                 (:comment
                  (when (char= char #\Newline)
                    (setf state :normal))))
               (incf pos))
      (when (zerop depth)
        (values (subseq text start pos) pos)))))

(defun %head-scan-pattern (form-type form-name)
  "Return a regex anchoring a scan at the head of a FORM-TYPE definition of
   FORM-NAME.

   FORM-TYPE comes from EXTRACT-FORM-TYPE-AND-NAME, which strips any package
   qualifier, so the pattern has to admit the qualifier again -- anchoring on
   the bare type would fail to match the (CL:DEFUN ...) text it was derived
   from and leave a classified form with no signature.

   That same function also downcases the type, so the scan runs
   case-insensitively: a source that spells the head (DEFUN ...) is classified
   as DEFUN either way, and a case-sensitive anchor would find nothing to
   measure the lambda list from.  Only the head is affected; FORM-NAME is
   reported with the case the source used."
  (format nil "(?i)^\\(\\s*(?:[^\\s():]+:{1,2})?~A\\s+~A\\s*"
          (cl-ppcre:quote-meta-chars form-type)
          (cl-ppcre:quote-meta-chars form-name)))

(defun extract-form-signature (form-text)
  "Extract the signature from FORM-TEXT.
   Returns a string representing the signature, or NIL if not a recognized form.

   Examples:
     (defun foo (x y &key z) ...) => \"(foo x y &key z)\"
     (defmethod emit ((logger json-logger) event) ...) => \"(emit (logger json-logger) event)\"
     (defvar *x* 42) => \"*x*\"
     (defclass my-class (parent) ...) => \"(my-class parent)\""
  (let* ((type-info (extract-form-type-and-name form-text))
         (form-type (cdr (assoc :type type-info)))
         (form-name (cdr (assoc :name type-info))))
    ;; An untyped form (test, in-suite, ->) has a name but no signature: what
    ;; follows its name is no lambda list.
    (when (and form-type form-name (not (cdr (assoc :untyped type-info))))
      (cond
        ;; Forms with lambda-list: defun, defmacro, defgeneric, defmethod.
        ;; Not deftest: neither Rove's nor Prove's takes one, so what follows
        ;; its name is the first body form, and printed as a lambda list it
        ;; made the whole test the signature (issue #260).  It falls through
        ;; to the name alone.
        ((member form-type '("defun" "defmacro" "defgeneric" "defmethod"
                             "define-compiler-macro")
                 :test #'string=)
         (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline) form-text))
                (name-pattern (%head-scan-pattern form-type form-name))
                (name-end (nth-value 1 (cl-ppcre:scan name-pattern trimmed))))
           (when name-end
             (multiple-value-bind (lambda-list end-pos)
                 (extract-balanced-sexp trimmed name-end)
               (declare (ignore end-pos))
               (if lambda-list
                   (let ((params (string-trim '(#\Space #\Tab #\Newline)
                                              (subseq lambda-list 1 (1- (length lambda-list))))))
                     (if (zerop (length params))
                         (format nil "(~A)" form-name)
                         (format nil "(~A ~A)" form-name params)))
                   form-name)))))
        ;; Variable definitions: just the name
        ((member form-type '("defvar" "defparameter" "defconstant") :test #'string=)
         form-name)
        ;; Class definitions: name + superclasses
        ((string= form-type "defclass")
         (let* ((trimmed (string-trim '(#\Space #\Tab #\Newline) form-text))
                (name-pattern (%head-scan-pattern form-type form-name))
                (name-end (nth-value 1 (cl-ppcre:scan name-pattern trimmed))))
           (when name-end
             (multiple-value-bind (superclasses end-pos)
                 (extract-balanced-sexp trimmed name-end)
               (declare (ignore end-pos))
               (if superclasses
                   (let ((supers (string-trim '(#\Space #\Tab #\Newline)
                                              (subseq superclasses 1 (1- (length superclasses))))))
                     (if (zerop (length supers))
                         form-name
                         (format nil "(~A ~A)" form-name supers)))
                   form-name)))))
        ;; Struct definitions: just the name
        ((string= form-type "defstruct")
         form-name)
        ;; Other definitions: just the name
        (t form-name)))))

(defun extract-package-for-line (content line-number)
  "Extract the package name that is active at LINE-NUMBER in CONTENT.
   Returns the package name as a string, or NIL if not found.
   Ignores in-package forms that appear in comments."
  (let ((current-package nil)
        (current-line 1))
    (with-input-from-string (stream content)
      (loop for line = (read-line stream nil nil)
            while (and line (<= current-line line-number))
            do (let ((trimmed (string-trim '(#\Space #\Tab) line)))
                 ;; Skip comment lines (lines starting with ;)
                 (unless (and (> (length trimmed) 0)
                              (char= (char trimmed 0) #\;))
                   ;; Match (in-package :xxx) or (in-package #:xxx) or (in-package "xxx")
                   (multiple-value-bind (match groups)
                       (cl-ppcre:scan-to-strings
                        "^\\(in-package\\s+[:#]?['\"]?([^)\\s'\"]+)"
                        trimmed)
                     (when match
                       ;; Remove leading : or #: from package name
                       (let ((pkg-name (aref groups 0)))
                         (setf current-package
                               (string-upcase
                                (string-left-trim ":#" pkg-name))))))))
               (incf current-line)))
    current-package))

(defun build-package-map (content)
  "Build a sorted alist of (line-number . package-name) from in-package forms.
Pre-computes the package context for the entire file in a single pass."
  (let ((map nil)
        (current-line 1))
    (with-input-from-string (stream content)
      (loop for line = (read-line stream nil nil)
            while line
            do (let ((trimmed (string-trim '(#\Space #\Tab) line)))
                 (unless (and (> (length trimmed) 0) (char= (char trimmed 0) #\;))
                   (multiple-value-bind (match groups)
                       (cl-ppcre:scan-to-strings
                        "^\\(in-package\\s+[:#]?['\"]?([^)\\s'\"]+)" trimmed)
                     (when match
                       (push (cons current-line
                                   (string-upcase
                                    (string-left-trim ":#" (aref groups 0))))
                             map)))))
               (incf current-line)))
    (nreverse map)))

(defun %find-package-for-line (package-map line-number)
  "Find the active package at LINE-NUMBER using the pre-built PACKAGE-MAP.
Returns the package name string or NIL."
  (let ((result nil))
    (dolist (entry package-map)
      (if (<= (car entry) line-number)
          (setf result (cdr entry))
          (return)))
    result))

(defun %find-form-for-line (forms-cache content target-line-number
                            &optional (context-lines 5))
  "Find the toplevel form containing TARGET-LINE-NUMBER from pre-computed FORMS-CACHE.
Returns an alist like extract-toplevel-form, or NIL."
  (dolist (form forms-cache)
    (when (and (>= target-line-number (toplevel-form-start-line form))
               (<= target-line-number (toplevel-form-end-line form)))
      (let ((form-text (subseq content
                               (toplevel-form-start-pos form)
                               (toplevel-form-end-pos form))))
        (return-from %find-form-for-line
          (list (cons :text (truncate-form form-text target-line-number
                                           (toplevel-form-start-line form)
                                           context-lines))
                (cons :start-line (toplevel-form-start-line form))
                (cons :end-line (toplevel-form-end-line form))
                (cons :start-byte (toplevel-form-start-pos form))
                (cons :end-byte (toplevel-form-end-pos form))
                (cons :unterminated (toplevel-form-unterminated-p form)))))))
  nil)

(defun search-in-file
       (filepath pattern &key case-insensitive form-types (include-form t) collect
                              content (character-offset 0) (line-offset 0)
                              (package-map nil package-map-p))
  "Search for PATTERN in FILEPATH and return a list of match results.
   If CASE-INSENSITIVE is true, perform case-insensitive matching.
   If FORM-TYPES is a list of strings (e.g., '(\"defun\" \"defmethod\")),
   only include results where the form type matches.
   If INCLUDE-FORM is NIL, omit the :form field from results (saves tokens).
   Each result is an alist with file, line, match, package, signature, and optionally form.
   A match inside a form still open at the end of the file carries
   (:unterminated . t): the file does not parse there, and the form type,
   name and signature reported are those of the unclosed form, not of the
   definition the match sits in. Healthy matches carry no such key.
   Such a match passes the FORM-TYPES filter unconditionally, because the
   type it would be filtered on is the unclosed form's rather than its own;
   dropping it would lose the match silently, exactly where the caller has
   no way to learn that the file does not parse.

   With COLLECT, a function, each result is handed to it as it is found and
   NIL is returned: a search stopped mid-file by a deadline keeps the file's
   results found until then, which a list returned at the end would lose.

   CONTENT, when supplied, is a snapshot or a disjoint span of it. CHARACTER-OFFSET
   and LINE-OFFSET locate its start in the file. PACKAGE-MAP may cover the entire snapshot.

   Pre-computes toplevel form map and package map once per file for O(n)
   performance instead of O(n*m) where m is the number of matches."
  (let ((results nil))
    (handler-case
     (let ((content (or content (uiop/stream:read-file-string filepath)))
           (scanner
            (if case-insensitive
                (cl-ppcre:create-scanner pattern :case-insensitive-mode t)
                pattern)))
       ;; Pre-compute caches once per file (avoids O(n*m) re-scanning)
       (let ((forms-cache (scan-toplevel-forms content))
             (wrapper-cache (make-hash-table))
             (package-map (if package-map-p package-map (build-package-map content))))
         (with-input-from-string (stream content)
           (loop for line = (read-line stream nil nil)
                 for line-number from 1
                 while line
                 ;; The one place a deadline or a cancellation may interrupt:
                 ;; a match can backtrack for minutes, and it holds no lock and
                 ;; no foreign resource.
                 when (sb-sys:with-interrupts (scan scanner line))
                 do (let ((package (%find-package-for-line package-map (+ line-number line-offset)))
                          (form-info (let ((top (%find-form-for-line
                                                 forms-cache content line-number)))
                                       ;; Inside a wrapper, the definition
                                       ;; holding the line (issue #322).
                                       (or (and top
                                                (not (cdr (assoc :unterminated top)))
                                                (%nested-definition content top
                                                                    line-number
                                                                    wrapper-cache))
                                           top))))
                      (when form-info
                        (let* ((full-form-text
                                (subseq content
                                        (cdr (assoc :start-byte form-info))
                                        (cdr (assoc :end-byte form-info))))
                               (type-info
                                (extract-form-type-and-name full-form-text))
                               (form-type (cdr (assoc :type type-info)))
                               (form-name (cdr (assoc :name type-info)))
                               (signature
                                (extract-form-signature full-form-text)))
                          (when
                              (or (null form-types)
                                  (cdr (assoc :unterminated form-info))
                                  (member form-type form-types :test
                                          #'string-equal))
                            (let ((result
                                   (list (cons :file filepath)
                                         (cons :line (+ line-number line-offset))
                                         (cons :match line)
                                         (cons :package (or package "UNKNOWN"))
                                         (cons :form-type form-type)
                                         (cons :form-name form-name)
                                         (cons :signature signature)
                                         (cons :form-start-line
                                               (+ line-offset
                                                  (cdr (assoc :start-line form-info))))
                                         (cons :form-end-line
                                               (+ line-offset (cdr (assoc :end-line form-info))))
                                         (cons :form-start-byte
                                               (+ character-offset
                                                  (cdr (assoc :start-byte form-info))))
                                         (cons :form-end-byte
                                               (+ character-offset
                                                  (cdr (assoc :end-byte form-info)))))))
                              (when include-form
                                (setf result
                                        (append result
                                                (list
                                                 (cons :form
                                                       (cdr
                                                        (assoc :text
                                                               form-info)))))))
                              ;; Only when true, so a healthy result carries
                              ;; no key and the JSON payload gains none.
                              (when (cdr (assoc :unterminated form-info))
                                (setf result
                                        (append result
                                                (list (cons :unterminated t)))))
                              (if collect
                                  (funcall collect result)
                                  (push result results)))))))))))
     (error (condition)
            (format *error-output* "Warning: Could not read ~A: ~A~%" filepath
                    condition)))
    (nreverse results)))

(defvar *file-search-provider* nil
  "When bound, a function of a pathname returning its additional file searcher or NIL.
The searcher takes SEARCH-IN-FILE's standard search keywords and streams hits to COLLECT.
It runs inside the request's cancellable search and shares its result limit and timer.")

(defvar *search-deadline* nil
  "Absolute INTERNAL-REAL-TIME deadline of the current search, or NIL for no timeout.")

(defun semantic-grep (root-directory pattern &key (recursive t) case-insensitive form-types
                                                  (include-form t) limit timeout-seconds)
  "Search for PATTERN across all Lisp files in ROOT-DIRECTORY.
   Return two values: the results, and true when TIMEOUT-SECONDS ran out
   first, in which case the results are those collected until then.

   Keyword arguments:
     :recursive        - If true (default), search subdirectories recursively
     :case-insensitive - If true, perform case-insensitive matching
     :form-types       - List of form types to include (e.g., '(\"defun\" \"defmethod\"))
                         If NIL, all forms are included.
     :include-form     - If true (default), include full form text in results.
                         Set to NIL to omit :form field (saves tokens).
     :limit            - Maximum number of results to return. If NIL, return all.
     :timeout-seconds  - Stop the search after this many seconds, wherever it
                         is (a regex can backtrack for minutes on one line).
                         If NIL, no deadline.

   Returns a list of alists, each containing:
     :file            - The file's PATHNAME, not a namestring. Callers that
                        show it to a user convert it there; converting here
                        would make every caller parse a string back into the
                        pathname it started as, and NAMESTRING escapes [ and ]
                        for the pathname reader, so that round trip does not
                        survive a directory named demo[old]/
     :line            - Line number of the match
     :match           - The matching line text
     :package         - Package name active at that line
     :form-type       - Type of the form (defun, defmethod, etc.) or NIL
     :form-name       - Name of the form or NIL
     :signature       - Signature of the form (e.g., \"(foo x y &key z)\")
     :form-start-line - Start line of the containing form
     :form-end-line   - End line of the containing form
     :form-start-byte - Start character offset of the containing form
     :form-end-byte   - End character offset of the containing form
     :form            - The top-level form (only if :include-form is true)

   Example usage:
     (semantic-grep \"/path/to/project\" \"defun.*foo\")
     (semantic-grep \"/path/to/project\" \"error\" :case-insensitive t)
     (semantic-grep \"/path/to/project\" \"timeout\" :form-types '(\"defun\" \"defmethod\"))
     (semantic-grep \"/path/to/project\" \"emit\" :include-form nil)  ; signature only
     (semantic-grep \"/path/to/project\" \"defun\" :limit 10)  ; first 10 results"
  ;; Validate the regex pattern upfront so an invalid pattern is reported
  ;; once with a clear error, instead of being silently swallowed per-file.
  (handler-case (cl-ppcre:create-scanner pattern)
    (cl-ppcre:ppcre-syntax-error (e)
      (error "Invalid regex pattern ~S: ~A" pattern e)))
  (let ((*search-deadline* (when timeout-seconds
                             (+ (get-internal-real-time)
                                (ceiling (* timeout-seconds internal-time-units-per-second)))))
        (all-results nil)
        (count 0)
        (timed-out nil))
    (flet ((search-files ()
             (dolist (file (collect-target-files root-directory :recursive recursive
                                                 :additional-file-p *file-search-provider*))
               (when (and limit (>= count limit))
                 (return))
               (let ((searcher (and *file-search-provider* (funcall *file-search-provider* file))))
                 (funcall (or searcher #'search-in-file) file pattern
                          :case-insensitive case-insensitive :form-types form-types
                          :include-form include-form
                          :collect (lambda (result)
                                     (when (or (null limit) (< count limit))
                                       (push result all-results)
                                       (incf count)
                                       (when (and searcher limit (= count limit))
                                         (return-from search-files)))))))))
      ;; One match of a regex can backtrack for minutes on a single line, so a
      ;; check between lines would not stop it: the timer interrupts the match
      ;; itself.  Only the match: the search runs with interrupts disabled and
      ;; SEARCH-IN-FILE allows them around SCAN alone, so no interruption
      ;; unwinds out of opendir, read or a lock of the C library, which would
      ;; hang every thread of the server.  SB-EXT:TIMEOUT is no ERROR, so
      ;; SEARCH-IN-FILE's per-file handler does not swallow it.  What was
      ;; collected is kept.
      (if timeout-seconds
          (handler-case (sb-ext:with-timeout timeout-seconds
                          (sb-sys:without-interrupts
                            (sb-sys:allow-with-interrupts
                              (search-files))))
            (sb-ext:timeout ()
              (setf timed-out t)))
          (search-files)))
    (values (nreverse all-results) timed-out)))

