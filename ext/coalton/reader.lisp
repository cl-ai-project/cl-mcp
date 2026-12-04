(defpackage #:cl-mcp/ext/coalton/reader
  (:use #:cl)
  (:import-from #:alexandria #:copy-hash-table #:proper-list-p)
  (:import-from #:eclector.parse-result #:parse-result-client)
  (:import-from #:cl-mcp/src/utils/hash #:make-string-hash-table)
  (:export #:analyze-source))

(in-package #:cl-mcp/ext/coalton/reader)

(declaim (ftype (function (string &key (:path t)) hash-table) analyze-source))

;; The compiler's syntax hooks return s-expressions for [] and ƒ. The index uses the
;; corresponding *source* children from Eclector, never an expanded compiler AST.
(defclass index-client (parse-result-client) ())

(defstruct node value children start end)

(defstruct namespace uses imports nicknames exports)

(defvar *text*)
(defvar *newlines*)
(defvar *current-package-name*)
(defvar *namespaces*)
(defvar *qualifiers*)
(defvar *coalton-table*)
(defvar *list-depth*)
(defvar *await-head*)

(defvar *diagnostic-offset*)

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
          ((equal resolved "NAMED-READTABLES") "EDITOR-HINTS.NAMED-READTABLES")
          (entry (car entry))
          (t resolved))))

(defun trusted-package (name)
  ;; Only these packages come from the controlled analysis process bootstrap.
  (when (member name '("COALTON" "COMMON-LISP" "COALTON-PRELUDE" "COALTON-USER"
                       "EDITOR-HINTS.NAMED-READTABLES") :test #'equal)
    (find-package name)))

(defun namespace-owner (name package &optional seen)
  "Resolve NAME in PACKAGE using only trusted packages and snapshot declarations."
  (when (member package seen :test #'equal) (return-from namespace-owner nil))
  (let ((state (cdr (gethash package *namespaces*))) (trusted (trusted-package package)))
    (cond
      (state
       (let ((import (assoc name (namespace-imports state) :test #'equal)))
         (when import
           (return-from namespace-owner
             (if (equal package (cdr import)) package
                 (namespace-owner name (cdr import) (cons package seen))))))
       (let ((owners nil))
         (dolist (used (namespace-uses state))
           (let ((lib (trusted-package used)) (decl (cdr (gethash used *namespaces*))))
             (cond
               (lib
                (multiple-value-bind (symbol visibility) (find-symbol name lib)
                  (when (eq :external visibility)
                    (pushnew (package-name (symbol-package symbol)) owners :test #'equal))))
               (decl
                (when (member name (namespace-exports decl) :test #'equal)
                  (let ((origin (namespace-owner name used (cons package seen))))
                    (unless origin (return-from namespace-owner nil))
                    (pushnew origin owners :test #'equal))))
               (t (return-from namespace-owner nil)))))
         (cond ((null owners) package) ((null (cdr owners)) (first owners)))))
      (trusted
       (multiple-value-bind (symbol status) (find-symbol name trusted)
         (if status (package-name (symbol-package symbol)) package))))))

(defun owner (value)
  (when (symbolp value)
    (let ((name (symbol-name value)) (indicator (qualifier value)))
      (cond ((stringp indicator)
             (let ((package (canonical-package indicator)))
               (if (or (gethash package *namespaces*) (trusted-package package))
                   (namespace-owner name package)
                   package)))
            ((eq indicator :current) (namespace-owner name *current-package-name*))))))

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
  ;; Even an inactive #. has one reader operand. Consume it under Eclector's
  ;; existing suppression binding without invoking an evaluator.
  (if (and (char= character #\.)
           (eclector.reader:state-value eclector.base:*client* '*read-suppress*))
      (eclector.reader:read stream t nil t)
      (progn
        (setf *diagnostic-offset* (max 0 (- (file-position stream) 2)))
        (unsupported "Unsupported reader dispatch #~C at character ~D."
                     character *diagnostic-offset*))))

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
          ((equal kind "EXPORT")
           (dolist (arg args) (pushnew (designator arg) (namespace-exports state) :test #'equal)))
          ((equal kind "NICKNAMES") (setf aliases (mapcar #'designator args))))))
    (unless uses-seen (push "COMMON-LISP" (namespace-uses state)))
    ;; Pending definitions retain the package context of their source position.
    (setf *namespaces* (copy-hash-table *namespaces*))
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

(defun class-signature (signature)
  (when (consp signature)
    (let ((arrow (member-if (lambda (s) (and (symbolp s) (string= s "=>"))) signature)))
      (cond ((null arrow) signature)
            ((eq arrow signature) nil)
            ((and (consp (second arrow)) (null (cddr arrow))) (second arrow))
            (t (rest arrow))))))

(defun class-parameters-p (params)
  (flet ((variablep (value) (eq (qualifier value) :keyword)))
    (let ((dependencies (member-if #'consp params)))
      (and (variablep (first params))
           (every #'variablep (ldiff params dependencies))
           (every (lambda (dependency)
                    (and (proper-list-p dependency)
                         (let ((arrow (member-if (lambda (s) (and (symbolp s) (string= s "->")))
                                                 dependency)))
                           (and arrow (not (eq dependency arrow)) (rest arrow)
                                (every #'variablep (ldiff dependency arrow))
                                (every #'variablep (rest arrow))))))
                  dependencies)))))

(defun proper-source-list-p (node)
  ;; Dotted notation can produce a proper raw list, e.g. (f . (x)). In that
  ;; case the raw elements differ from the children actually present in source.
  (let* ((plain (plain-node node)) (value (node-value plain)) (items (list-children plain)))
    (and items (proper-list-p value)
         (= (length value) (length items))
         (every (lambda (item raw) (eql (node-value item) raw)) items value))))

(defun valid-list-tree-p (node)
  ;; A Coalton LISP form embeds arbitrary Common Lisp data (including dotted
  ;; lists). Check the enclosing list and leave its embedded language alone.
  (let* ((plain (plain-node node)) (parts (list-children plain))
         (op (and parts (node-value (first parts)))))
    (or (char/= #\( (char *text* (node-start plain)))
        (null (node-value plain))
        (and (proper-source-list-p plain)
             (or (and (symbolp op) (equal (owner op) "COALTON") (string= op "LISP"))
                 (every #'valid-list-tree-p parts))))))

(defun type-source-p (node)
  ;; Compound function and quantified types contain nested groups (including
  ;; singleton binder lists). Every terminal in those groups is a type token.
  (labels ((type-tokens-p (node)
             (let* ((plain (plain-node node)) (value (node-value plain)))
               (cond ((and (symbolp value) (qualifier value)) t)
                     ((char/= #\( (char *text* (node-start plain))) nil)
                     ((null value) t)
                     (t (and (proper-source-list-p plain)
                             (every #'type-tokens-p (node-children plain))))))))
    (let ((value (node-value node)))
      (and (or (and (symbolp value) value) (and (consp value) (cdr value)))
           (type-tokens-p node)))))

(defun validate-definition (form kind items)
  (let* ((sig-node (second items))
         (signature (and sig-node (node-value sig-node)))
         (params (and (consp signature) (rest signature)))
         (body (cddr items))
         (members (if (and body (stringp (node-value (first body)))) (rest body) body))
         (class-head (and (equal kind "DEFINE-CLASS") (class-signature signature)))
         (name (cond (class-head (first class-head)) ((consp signature) (first signature))
                     (t signature))))
    (labels ((keyword-token-p (s) (eq :keyword (qualifier s)))
             (identifierp (s)
               (and (symbolp s) (let ((q (qualifier s))) (or (eq :current q) (stringp q)))))
             (member-shape-p (node)
               (let ((parts (list-children node)))
                 (and (proper-source-list-p node) (identifierp (node-value (first parts)))
                      (or (and (= 2 (length parts)) (type-source-p (second parts)))
                          (and (= 3 (length parts)) (stringp (node-value (second parts)))
                               (type-source-p (third parts))))))))
      (unless (and (proper-source-list-p form) sig-node (identifierp name)
                   (or (atom signature)
                       (and (proper-source-list-p sig-node) (valid-list-tree-p sig-node)))
                   (cond
                     ((equal kind "DEFINE") (and body (every #'valid-list-tree-p body)))
                     ((equal kind "DECLARE")
                      (and (atom signature) body (null (rest body)) (type-source-p (first body))))
                     ((equal kind "DEFINE-CLASS")
                      (and (consp class-head) (class-parameters-p (rest class-head))
                           (every #'member-shape-p members)))
                     ((equal kind "DEFINE-STRUCT")
                      (and (every #'keyword-token-p params) (every #'member-shape-p members)))
                     ((equal kind "DEFINE-TYPE")
                      (and (or (atom signature) params) (every #'keyword-token-p params)
                           (every (lambda (member)
                                    (or (stringp (node-value member))
                                        (identifierp (node-value member))
                                        (and (proper-source-list-p member)
                                             (identifierp (first (node-value member)))
                                             (every #'type-source-p
                                                    (rest (list-children member))))))
                                  members)))))
        (error "Malformed ~A at character ~D." kind *diagnostic-offset*))
      name)))

(defun symbol-token-p (node)
  (and node (symbolp (node-value node))
       (let ((indicator (qualifier (node-value node))))
         (or (stringp indicator) (eq indicator :current)))
       (not (find (char *text* (node-start node)) "'`,#("))))

(defun record-definition (form container)
  (setf *diagnostic-offset* (node-start form))
  (unless (proper-source-list-p form)
    (error "Expected a proper Coalton form at character ~D." *diagnostic-offset*))
  (let* ((items (list-children form))
         (head (node-value (first items)))
         (kind (and (symbolp head) (symbol-name head))))
    (unless (symbol-token-p (plain-node (first items)))
      (error "Expected a Coalton operator symbol at character ~D." *diagnostic-offset*))
    (when (member kind '("DEFINE" "DECLARE" "DEFINE-TYPE" "DEFINE-STRUCT" "DEFINE-CLASS")
                  :test #'equal)
      (let ((operator-package (owner head)))
        (unless operator-package
          (unsupported "Unresolved ~A at character ~D." kind *diagnostic-offset*))
        (when (equal operator-package "COALTON")
          (let* ((name (validate-definition form kind items)) (package (owner name)))
            (unless package
              (unsupported "Unresolved defining package of ~A at character ~D."
                           name *diagnostic-offset*))
            (unless (string= name (string-upcase name))
              (unsupported "Case-sensitive definition name at character ~D." *diagnostic-offset*))
            (make-string-hash-table
             "type" (string-downcase kind) "name" (string-downcase name) "package" package
             "start" (node-start form) "end" (node-end form) "line" (source-line (node-start form))
             "expression_start" (node-start (plain-node form))
             "container_start" (node-start container) "container_end" (node-end container)
             "text" (subseq *text* (node-start form) (node-end form)))))))))

(defun symbol-key (symbol)
  (let* ((package (owner symbol))
         (import (unless package (unresolved-import-package symbol))))
    ;; A qualified spelling of an explicitly imported name denotes the same binding.
    (values (cons (or package import) (symbol-name symbol)) import)))

(defun pattern-names (pattern)
  (typecase pattern
    (symbol (list (symbol-key pattern)))
    (cons (mapcan #'pattern-names (rest pattern)))))

(defun unresolved-import-package (symbol)
  "Return the declared source of an import whose package is outside this snapshot."
  (let* ((indicator (qualifier symbol))
         (namespace (cond ((eq indicator :current) *current-package-name*)
                          ((stringp indicator) (canonical-package indicator))))
         (state (cdr (gethash namespace *namespaces*)))
         (package (and state
                       (cdr (assoc (symbol-name symbol) (namespace-imports state)
                                   :test #'equal)))))
    (when (and package (not (gethash package *namespaces*)) (not (trusted-package package)))
      package)))

(defun trusted-coalton-function-p (package name)
  "Whether PACKAGE and NAME identify a function exported by the loaded Coalton or prelude."
  (and package
       (not (gethash package *namespaces*))
       (loop for library in '("COALTON" "COALTON-PRELUDE")
             for trusted = (trusted-package library)
             thereis (when trusted
                       (multiple-value-bind (symbol visibility) (find-symbol name trusted)
                         (and (eq visibility :external)
                              (equal package (package-name (symbol-package symbol)))
                              (fboundp symbol)
                              (not (macro-function symbol))
                              (not (special-operator-p symbol))))))))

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
                  (token (and parts (plain-node (first parts))))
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
                  (multiple-value-bind (key import) (symbol-key op)
                    (let ((lexical (member key scope :test #'equal))
                          (package (car key)))
                      (when (and package (string= name (string-upcase name)) (not lexical))
                        (let ((reference (make-string-hash-table
                                          "name" (string-downcase name) "package" package
                                          "start" (node-start token) "end" (node-end token)
                                          "line" (source-line (node-start token))
                                          "form_name" caller)))
                          (when import (setf (gethash "unresolved_import" reference) t))
                          (push reference calls)))
                      ;; An unknown callee may be a macro that introduces bindings.
                      (when (or lexical (gethash key known-functions)
                                (trusted-coalton-function-p package name))
                        (body (rest parts) scope))))))))))
      (body (cddr items) bound))
    (nreverse calls)))

(defun validate-readtable (top head args)
  (let ((name (first args)))
    (unless (and (equal (owner head) "EDITOR-HINTS.NAMED-READTABLES")
                 (proper-source-list-p top) (= (length args) 1) (symbolp name)
                 (or (and (or (eq (qualifier name) :keyword) (equal (owner name) "KEYWORD"))
                          (string= name "STANDARD"))
                     (and (equal (owner name) "COALTON") (string= name "COALTON"))))
      (unsupported "Unresolved readtable declaration at character ~D." (node-start top)))))

(defun outline-entry (top items)
  (when (and items (symbolp (node-value (first items))))
    (let* ((head (node-value (first items)))
           (name (and (second items) (designator (node-value (second items)))))
           (entry (make-string-hash-table
                   "type" (string-downcase head) "start" (node-start top) "end" (node-end top)
                   "line" (source-line (node-start top)))))
      (when name (setf (gethash "name" entry) (string-downcase name)))
      entry)))

(defun scan-source (stream)
  (let ((client (make-instance 'index-client)) (known-functions (make-hash-table :test #'equal))
        (forms nil) (pending nil) (outline nil) (containers nil) (references nil))
    (loop for top = (progn (setf *diagnostic-offset* nil)
                           (eclector.parse-result:read client stream nil nil))
          while top
          for items = (list-children top)
          for head = (and items (node-value (first items)))
          for name = (and (symbolp head) (symbol-name head))
          for args = (mapcar #'node-value (rest items))
          do (setf *diagnostic-offset* (node-start top))
             (cond
               ((coalton-head-p head)
                (unless (proper-source-list-p top)
                  (error "Dotted Coalton container at character ~D." *diagnostic-offset*))
                (push (make-string-hash-table "start" (node-start top) "end" (node-end top))
                      containers)
                (dolist (form (rest items))
                  (let ((record (record-definition form top)))
                    (when record
                      (push record forms)
                      (let ((name (gethash "name" record)) (kind (gethash "type" record)))
                        (when (member kind '("define" "declare") :test #'equal)
                          (setf (gethash (cons (gethash "package" record) (string-upcase name))
                                         known-functions) t))
                        (when (equal "define" kind)
                          (push (list form name *current-package-name* *namespaces*) pending)))))))
               (t
                (cond
                  ((and (equal name "DEFPACKAGE") (equal (owner head) "COMMON-LISP"))
                   (register-namespace (designator (first args)) (rest args)))
                  ((and (equal name "IN-PACKAGE") (equal (owner head) "COMMON-LISP"))
                   (setf *current-package-name* (canonical-package (designator (first args)))))
                  ((equal name "IN-READTABLE") (validate-readtable top head args))
                  ((and (member name '("COALTON-TOPLEVEL" "DEFPACKAGE" "IN-PACKAGE") :test #'equal)
                        (null (owner head)))
                   (unsupported "Unresolved ~A at character ~D." name (node-start top))))
                (let ((entry (outline-entry top items))) (when entry (push entry outline))))))
    (dolist (item (nreverse pending))
      (destructuring-bind (form name *current-package-name* *namespaces*) item
        (setf *diagnostic-offset* (node-start form))
        (dolist (reference (direct-calls form name known-functions))
          (push reference references))))
    (make-string-hash-table "status" "ok" "forms" (coerce (nreverse forms) 'vector)
                            "common_lisp_forms" (coerce (nreverse outline) 'vector)
                            "coalton_containers" (coerce (nreverse containers) 'vector)
                            "references" (coerce (nreverse references) 'vector)
                            "reference_coverage" "direct calls in supported expressions")))

(defun analyze-source (text &key path)
  "Index direct Coalton definitions in TEXT using character offsets. PATH is informational.
The isolated caller must load the trusted coalton/library system before requesting analysis."
  (declare (ignore path))
  (let ((*diagnostic-offset* nil))
    (with-input-from-string (stream text)
      (handler-case
          (let* ((parser (find-package "COALTON-IMPL/PARSER/READER"))
                 (installer (and parser (find-symbol "INSTALL-COALTON-READER-SYNTAX" parser)))
                 (metadata (and parser (find-symbol "*READER-SOURCE-TABLE*" parser))))
            (unless (and installer (fboundp installer) metadata (boundp metadata))
              (unsupported "The installed Coalton compiler reader lacks [] and ƒ syntax."))
            (multiple-value-bind (ordinary coalton) (source-readtables installer)
              (let ((eclector.readtable:*readtable* ordinary) (*coalton-table* coalton)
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
           "forms" #() "references" #() "offset" (or *diagnostic-offset* (file-position stream))
           "message" (let ((*print-circle* t) (*print-level* 3) (*print-length* 6))
                       (princ-to-string condition))))))))
