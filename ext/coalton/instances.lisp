(defpackage #:cl-mcp/ext/coalton/instances
  (:use #:cl)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht #:json-bool #:text-content)
  (:import-from #:cl-mcp/src/utils/sanitize #:encode-json-text)
  (:export #:list-instances-response))

(in-package #:cl-mcp/ext/coalton/instances)

(defun %compiler-symbols (package-name names)
  (let ((package (find-package package-name)))
    (when package
      (let ((symbols (mapcar (lambda (name) (find-symbol name package)) names)))
        (when (every #'identity symbols)
          symbols)))))

(defun %instance-record (instance predicate constraints printer-variables)
  ;; Coalton's printer assigns variables in encounter order. Share one context
  ;; between the head and its constraints so the same variable has the same name.
  (progv printer-variables (list (make-hash-table :test #'equalp) t (char-code #\A) 0)
    (make-ht "head" (prin1-to-string (funcall predicate instance))
             "constraints" (map 'vector #'prin1-to-string (funcall constraints instance)))))

(defun %instance-page (instances offset limit predicate constraints printer-variables)
  (let ((rows (loop for instance in (nthcdr offset instances)
                    repeat limit
                    collect (%instance-record instance predicate constraints printer-variables))))
    (coerce rows 'vector)))

(defun %status-report (status class message)
  (make-ht "status" status "class" class "message" message "instances" #()))

(defun %query-instances (params)
  (let* ((class (gethash "class" params))
         (entry (find-package "COALTON-IMPL/ENTRY"))
         (environment (and entry (find-symbol "*GLOBAL-ENVIRONMENT*" entry))))
    (when (or (null entry) (and environment (not (boundp environment))))
      (return-from %query-instances
        (%status-report "coalton-not-loaded" class
                        "Load coalton/library or your Coalton system in this REPL first.")))
    (let ((operations (%compiler-symbols "COALTON-IMPL/TYPECHECKER/ENVIRONMENT"
                                         '("LOOKUP-CLASS" "LOOKUP-CLASS-INSTANCES"
                                           "TY-CLASS-INSTANCE-PREDICATE"
                                           "TY-CLASS-INSTANCE-CONSTRAINTS")))
          (printer-variables (%compiler-symbols "COALTON-IMPL/TYPECHECKER/BASE"
                                                '("*PPRINT-TYVAR-DICT*"
                                                  "*COALTON-PRETTY-PRINT-TYVARS*"
                                                  "*PPRINT-VARIABLE-SYMBOL-CODE*"
                                                  "*PPRINT-VARIABLE-SYMBOL-SUFFIX*"))))
      (unless (and environment operations (every #'fboundp operations) printer-variables)
        (return-from %query-instances
          (%status-report "unsupported" class
                          "This Coalton version lacks the instance inspection API.")))
      (destructuring-bind (lookup-class lookup-instances predicate constraints) operations
        (let* ((state (symbol-value environment))
               (package (find-package (gethash "class_package" params)))
               (symbol (and package (find-symbol (gethash "class_name" params) package))))
          (unless (and symbol (funcall lookup-class state symbol :no-error t))
            (return-from %query-instances
              (%status-report "class-not-found" class
                              "The loaded Coalton environment has no class with that name.")))
          (let* ((instances (funcall lookup-instances state symbol :no-error t))
                 (offset (gethash "offset" params))
                 (limit (gethash "limit" params))
                 (total (length instances)))
            (with-standard-io-syntax
              (let ((*package* (find-package "KEYWORD")) (*print-readably* nil))
                (make-ht "status" "ok"
                         "class" (prin1-to-string symbol)
                         "instances" (%instance-page instances (min offset total) limit
                                                     predicate constraints printer-variables)
                         "total_count" total "offset" offset "limit" limit
                         "has_more" (json-bool (< (+ offset limit) total)))))))))))

(defun list-instances-response (params)
  "Return a bounded page of registered instances from this Lisp image's Coalton environment."
  (let* ((report (%query-instances params))
         (version (gethash "protocol_version" params))
         (payload (make-ht "content" (text-content (encode-json-text report)))))
    (when (and version (string>= version "2025-06-18"))
      (setf (gethash "structuredContent" payload) report))
    payload))
