(defpackage #:cl-mcp/ext/coalton/reader
  (:use #:cl)
  (:import-from #:eclector.parse-result #:parse-result-client)
  (:import-from #:cl-mcp/src/utils/hash #:make-string-hash-table)
  (:export #:analyze-source))

(in-package #:cl-mcp/ext/coalton/reader)

(declaim (ftype (function (string &key (:path t)) hash-table) analyze-source))

;; The compiler's syntax hooks return s-expressions for [] and ƒ. The index uses the
;; corresponding *source* children from Eclector, never an expanded compiler AST.
(defclass index-client (parse-result-client) ())

(defstruct node value children start end)

(defstruct namespace uses imports nicknames)

(defvar *text*)
(defvar *newlines*)
(defvar *current-package-name*)
(defvar *namespaces*)
(defvar *qualifiers*)
(defvar *coalton-table*)
(defvar *list-depth*)
(defvar *await-head*)

(define-condition unsupported-syntax (simple-error) ())

(defun unsupported (format &rest arguments)
  (error 'unsupported-syntax :format-control format :format-arguments arguments))

(defun designator (value)
  (typecase value
    (symbol (symbol-name value))
    (string value)))

(defun qualifier (value)
  (gethash value *qualifiers*))

;; No project symbol is interned and no project package needs to exist. Eclector
;; reads feature expressions in KEYWORD. Coalton's bracket syntax tests a few
;; known keywords by identity, so preserve those identities too.
(defmethod eclector.reader:interpret-symbol ((client index-client) stream indicator name internp)
  (declare (ignore stream internp))
  (let ((symbol (or (and (or (eq indicator :keyword)
                             (and (eq indicator :current) (eq *package* (find-package :keyword))))
                         (find-symbol name :keyword))
                    (make-symbol name))))
    (setf (gethash symbol *qualifiers*) indicator)
    symbol))

(defmethod eclector.parse-result:make-expression-result
    ((client index-client) value children source)
  (make-node :value value :children children :start (car source) :end (cdr source)))

(defun package-state ()
  (gethash *current-package-name* *namespaces*))

(defun canonical-package (name)
  (let* ((state (package-state))
         (resolved (or (and state (cdr (assoc name (namespace-nicknames (cdr state))
                                              :test #'equal)))
                       name))
         (entry (gethash resolved *namespaces*)))
    (cond ((equal resolved "CL") "COMMON-LISP")
          ((equal resolved "CL-USER") "COMMON-LISP-USER")
          (entry (car entry))
          (t resolved))))

(defun current-namespace ()
  (cdr (package-state)))

(defun trusted-export (package name)
  ;; Consult only the installed language packages. A project package could have a
  ;; different meaning in the parser process from the source snapshot.
  (when (member package '("COALTON" "COMMON-LISP") :test #'equal)
    (multiple-value-bind (symbol visibility) (find-symbol name package)
      (when (eq :external visibility)
        (package-name (symbol-package symbol))))))

(defun owner (value)
  (when (symbolp value)
    (let ((name (symbol-name value))
          (indicator (qualifier value))
          (state (current-namespace)))
      (cond ((stringp indicator) (canonical-package indicator))
            ((eq indicator :current)
             (or (and state (cdr (assoc name (namespace-imports state) :test #'equal)))
                 (and state (some (lambda (used) (trusted-export used name))
                                  (namespace-uses state)))
                 *current-package-name*))))))

(defun coalton-head-p (symbol)
  (and (symbolp symbol) (equal (symbol-name symbol) "COALTON-TOPLEVEL")
       (equal (owner symbol) "COALTON")))

;; Switch syntax after reading the first child of a verified top-level list.
;; The dynamic binding ends at its close parenthesis. In a sibling CL form
;; brackets and ƒ remain normal constituent characters.
(defmethod eclector.reader:call-reader-macro :around
    ((client index-client) stream (char (eql #\()) readtable)
  (let ((*await-head* (zerop *list-depth*))
        (*list-depth* (1+ *list-depth*))
        (eclector.readtable:*readtable* readtable))
    (call-next-method)))

(defmethod eclector.reader:read-maybe-nothing :around
    ((client index-client) stream eof-error-p eof-value)
  (if *await-head*
      (multiple-value-bind (value what node)
          (let ((*await-head* nil)) (call-next-method))
        (when (member what '(:object :suppress))
          (setf *await-head* nil)
          (when (and (eq what :object) (coalton-head-p value))
            (setf eclector.readtable:*readtable* *coalton-table*)))
        (values value what node))
      (call-next-method)))

(defun forbidden-dispatch (stream character argument)
  (declare (ignore argument))
  (unsupported "Unsupported reader dispatch #~C at character ~D."
               character (max 0 (- (file-position stream) 2))))

(defun source-readtables (installer)
  (let ((ordinary (make-instance 'eclector.readtable.simple:readtable)))
    (eclector.reader:set-standard-syntax-and-macros ordinary)
    ;; Exclude evaluation, object construction, labels/cycles, sized literals
    ;; and user-dependent pathname parsing before dispatch can process them.
    (dolist (char '(#\. #\S #\= #\# #\A #\P))
      (eclector.readtable:set-dispatch-macro-character ordinary #\# char #'forbidden-dispatch))
    (dolist (char '(#\( #\*))
      (let ((standard (eclector.readtable:get-dispatch-macro-character ordinary #\# char)))
        (eclector.readtable:set-dispatch-macro-character
         ordinary #\# char
         (lambda (stream sub-char size)
           (if size (forbidden-dispatch stream sub-char size)
               (funcall standard stream sub-char nil))))))
    (let ((coalton (eclector.readtable:copy-readtable ordinary)))
      (funcall installer coalton)
      (values ordinary coalton))))

(defun register-namespace (name options)
  (unless name (unsupported "Unresolved package designator."))
  (let ((state (make-namespace)) (aliases nil) (uses-seen nil))
    (dolist (option options)
      (let ((kind (and (consp option) (designator (first option))))
            (args (and (consp option) (rest option))))
        (cond
          ((equal kind "USE")
           (setf uses-seen t)
           (dolist (arg args) (push (canonical-package (designator arg)) (namespace-uses state))))
          ((member kind '("IMPORT-FROM" "SHADOWING-IMPORT-FROM") :test #'equal)
           (let ((from (canonical-package (designator (first args)))))
             (dolist (arg (rest args))
               (push (cons (designator arg) from) (namespace-imports state)))))
          ((member kind '("INTERN" "SHADOW") :test #'equal)
           (dolist (arg args) (push (cons (designator arg) name) (namespace-imports state))))
          ((equal kind "LOCAL-NICKNAMES")
           (dolist (pair args)
             (push (cons (designator (first pair)) (designator (second pair)))
                   (namespace-nicknames state))))
          ((equal kind "NICKNAMES") (setf aliases (mapcar #'designator args))))))
    (unless uses-seen (push "COMMON-LISP" (namespace-uses state)))
    (dolist (alias (cons name aliases))
      (setf (gethash alias *namespaces*) (cons name state)))))

(defun plain-node (node)
  ;; An active feature guard contributes a feature expression and a payload.
  ;; Keep the wrapper span on the record so deletion also removes its guard.
  (let ((start (node-start node)))
    (if (and (char= #\# (char *text* start))
             (< (1+ start) (length *text*))
             (find (char *text* (1+ start)) "+-"))
        (plain-node (car (last (node-children node))))
        node)))

(defun list-children (node)
  (let ((plain (plain-node node)))
    (when (char= #\( (char *text* (node-start plain)))
      (node-children plain))))

(defun source-line (offset)
  (loop with lo = 0 with hi = (length *newlines*)
        while (< lo hi)
        for middle = (floor (+ lo hi) 2)
        if (< (aref *newlines* middle) offset) do (setf lo (1+ middle))
        else do (setf hi middle)
        finally (return (1+ lo))))

(defun definition-name (kind signature)
  (cond ((symbolp signature) signature)
        ((and (consp signature) (not (equal kind "DECLARE")))
         (if (equal kind "DEFINE-CLASS")
             (first (or (cdr (member-if (lambda (s) (and (symbolp s) (string= s "=>")))
                                         signature))
                        signature))
             (first signature)))))

(defun symbol-token-p (node)
  (and node (symbolp (node-value node))
       (let ((indicator (qualifier (node-value node))))
         (or (stringp indicator) (eq indicator :current)))
       (not (find (char *text* (node-start node)) "'`,#("))))

(defun record-definition (form container)
  (let* ((items (list-children form))
         (head (and items (node-value (first items))))
         (kind (and (symbolp head) (symbol-name head))))
    (when (member kind '("DEFINE" "DECLARE" "DEFINE-TYPE" "DEFINE-STRUCT" "DEFINE-CLASS")
                  :test #'equal)
      (cond
        ((equal (owner head) "COALTON")
         (let* ((signature (and (second items) (node-value (second items))))
                (name (and (second items) (definition-name kind signature))))
           (unless (and (symbolp name) (owner name)
                        (or (not (member kind '("DEFINE" "DECLARE") :test #'equal)) (third items)))
             (error "Malformed ~A at character ~D." kind (node-start form)))
           (unless (string= name (string-upcase name))
             (unsupported "Case-sensitive definition name at character ~D." (node-start form)))
           (make-string-hash-table
            "type" (string-downcase kind) "name" (string-downcase name) "package" (owner name)
            "start" (node-start form) "end" (node-end form) "line" (source-line (node-start form))
            "expression_start" (node-start (plain-node form))
            "container_start" (node-start container) "container_end" (node-end container)
            "text" (subseq *text* (node-start form) (node-end form)))))
        ((and (eq (qualifier head) :current) (null (current-namespace)))
         (unsupported "Unresolved ~A at character ~D." kind (node-start form)))))))

(defun symbol-key (symbol)
  (cons (owner symbol) (symbol-name symbol)))

(defun pattern-names (pattern)
  (typecase pattern
    (symbol (list (symbol-key pattern)))
    (cons (mapcan #'pattern-names (rest pattern)))))

(defun direct-calls (form caller known-functions)
  ;; Traverse ordinary applications and IF/PROGN. Bind parameters of DEFINE
  ;; and FN. Binding groups, patterns, escaped Lisp and macros with special
  ;; argument grammar are opaque rather than guessed as function calls.
  (let* ((items (list-children form))
         (signature (node-value (second items)))
         (bound (when (consp signature) (mapcan #'pattern-names (rest signature))))
         (calls nil))
    (labels
        ((body (nodes scope)
           (dolist (node nodes)
             (let* ((parts (list-children node))
                    (op (and parts (node-value (first parts)))))
               (cond
                 ((and (symbolp op) (string= op "LET")
                       (third parts) (symbolp (node-value (third parts)))
                       (string= "=" (node-value (third parts))) (fourth parts))
                  (walk (fourth parts) scope)
                  (setf scope (append (pattern-names (node-value (second parts))) scope)))
                 ((and (symbolp op) (member (symbol-name op) '("DEFINE" "<-") :test #'equal))
                  (return))
                 (t (walk node scope))))))
         (walk (node scope)
           (let* ((parts (list-children node))
                  (token (first parts))
                  (op (and token (node-value token)))
                  (name (and (symbolp op) (symbol-name op)))
                  (language-op (and (equal (owner op) "COALTON") name)))
             (when (and token name (symbol-token-p token))
               (cond
                 ((equal language-op "FN")
                  (let ((args (and (second parts) (node-value (second parts)))))
                    (when (listp args)
                      (body (cddr parts) (append (mapcan #'pattern-names args) scope)))))
                 ((member language-op '("IF" "PROGN" "WHEN" "UNLESS" "AND" "OR") :test #'equal)
                  (body (rest parts) scope))
                 ((member language-op '("LET" "LET*" "REC" "DECLARE" "DEFINE" "DO" "MATCH"
                                 "COND" "LISP"
                                 "FOR*" "DYNAMIC-BIND" "HANDLE" "RESUMABLE" "RESUME-TO"
                                 "PROTECT" "TYPE-OF" "BREAK" "CONTINUE"
                                 "QUOTE" "THE" "FOR" "LOOP" "RETURN" "WITH" "CATCH" "THROW"
                                 "WHILE" "WHILE-LET" "IF-LET" "WHEN-LET" "<-" "=")
                          :test #'equal))
                 (t
                  (let* ((key (symbol-key op)) (lexical (member key scope :test #'equal)))
                    (when (and (car key) (string= name (string-upcase name)) (not lexical))
                      (push (make-string-hash-table
                             "name" (string-downcase name) "package" (car key)
                             "start" (node-start token) "end" (node-end token)
                             "line" (source-line (node-start token)) "form_name" caller)
                            calls))
                    ;; An unknown callee may be a macro that introduces bindings.
                    (when (or lexical (gethash key known-functions))
                      (body (rest parts) scope)))))))))
      (body (cddr items) bound))
    (nreverse calls)))

(defun scan-source (stream)
  (let ((client (make-instance 'index-client))
        (forms nil) (references nil) (known-functions (make-hash-table :test #'equal)))
    (loop for top = (eclector.parse-result:read client stream nil nil)
          while top
          for items = (list-children top)
          for head = (and items (node-value (first items)))
          for name = (and (symbolp head) (symbol-name head))
          for args = (mapcar #'node-value (rest items))
          do (cond
               ((and (equal name "DEFPACKAGE") (equal (owner head) "COMMON-LISP"))
                (register-namespace (designator (first args)) (rest args)))
               ((and (equal name "IN-PACKAGE") (equal (owner head) "COMMON-LISP"))
                (setf *current-package-name* (canonical-package (designator (first args)))))
               ((equal name "IN-READTABLE")
                (unless (and (symbolp (first args))
                             (or (equal (symbol-name (first args)) "STANDARD")
                                 (and (equal (symbol-name (first args)) "COALTON")
                                      (equal (owner (first args)) "COALTON"))))
                  (unsupported "Unknown readtable at character ~D." (node-start top))))
               ((coalton-head-p head)
                (dolist (form (rest items))
                  (let ((record (record-definition form top)))
                    (when record
                      (push record forms)
                      (let ((name (gethash "name" record)) (kind (gethash "type" record)))
                        (when (member kind '("define" "declare") :test #'equal)
                          (setf (gethash (cons (gethash "package" record) (string-upcase name))
                                         known-functions) t))
                        (when (equal "define" kind)
                          (dolist (call (direct-calls form name known-functions))
                            (push call references))))))))
               ((and (equal name "COALTON-TOPLEVEL") (eq (qualifier head) :current)
                     (not (current-namespace)))
                (unsupported "Unresolved COALTON-TOPLEVEL at character ~D." (node-start top)))))
    (make-string-hash-table "status" "ok" "forms" (coerce (nreverse forms) 'vector)
                            "references" (coerce (nreverse references) 'vector)
                            "reference_coverage" "direct calls in supported expressions")))

(defun analyze-source (text &key path)
  "Index direct Coalton definitions in TEXT using character offsets. PATH is informational.
The isolated caller must load its trusted Coalton compiler before requesting analysis."
  (declare (ignore path))
  (with-input-from-string (stream text)
    (handler-case
        (let* ((parser (find-package "COALTON-IMPL/PARSER/READER"))
               (installer (and parser (find-symbol "INSTALL-COALTON-READER-SYNTAX" parser)))
               (metadata (and parser (find-symbol "*READER-SOURCE-TABLE*" parser))))
          (unless (and installer (fboundp installer) metadata (boundp metadata))
            (unsupported "The installed Coalton compiler reader does not provide [] and ƒ syntax."))
          (multiple-value-bind (ordinary coalton) (source-readtables installer)
            (let* ((eclector.readtable:*readtable* ordinary) (*coalton-table* coalton)
                   (*text* text) (*read-eval* nil) (*list-depth* 0) (*await-head* nil)
                   (*newlines* (coerce (loop for ch across text for i from 0
                                              when (char= ch #\Newline) collect i) 'vector))
                   (*namespaces* (make-hash-table :test #'equal)) (*qualifiers* (make-hash-table))
                   (*current-package-name* "COMMON-LISP-USER")
                   ;; The compiler's short-lambda reader interns each letter parameter.
                   (scratch (make-package (symbol-name (gensym "CL-MCP-COALTON-")) :use nil)))
              (unwind-protect
                   (let ((*package* scratch))
                     (progv (list metadata) (list (make-hash-table :test #'eq))
                       (register-namespace "COMMON-LISP-USER" nil)
                       (scan-source stream)))
                (delete-package scratch)))))
      (error (condition)
        (make-string-hash-table
         "status" (if (typep condition 'unsupported-syntax) "unsupported" "invalid")
         "forms" #() "references" #() "offset" (file-position stream)
         "message" (let ((*print-circle* t) (*print-level* 3) (*print-length* 6))
                     (princ-to-string condition)))))))
