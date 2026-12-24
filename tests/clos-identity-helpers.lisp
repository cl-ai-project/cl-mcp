;;;; Shared lifetime of the CLOS identity fixture.

(defpackage #:cl-mcp/tests/clos-identity-helpers
  (:use #:cl)
  (:import-from #:bordeaux-threads #:make-lock #:with-lock-held)
  (:import-from #:sb-introspect #:definition-source-pathname #:find-definition-source)
  (:import-from #:cl-mcp/src/clos-core #:clos-describe-report)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/code-refs-core #:sequence->list)
  (:export #:*identity-file* #:identity-report #:method-specialized-on))

(in-package #:cl-mcp/tests/clos-identity-helpers)

(declaim (optimize (safety 3) (debug 3)))

(defparameter *identity-file*
  (asdf:system-relative-pathname :cl-mcp "tests/fixtures/clos-identity-fixture.lisp")
  "Source of the package, name and EQL specializer identity examples.")

(defvar *identity-lock* (make-lock "CLOS identity fixture"))

(defun %remove-fixture-string-methods (source)
  "Remove only ACT's string EQL methods defined by SOURCE.
Other specializers compare EQL across loads and their methods are replaced."
  (let* ((package (find-package "CL-MCP-IDENTITY-A"))
         (name (and package (find-symbol "ACT" package)))
         (gf (and name (fboundp name) (fdefinition name))))
    (when (typep gf 'generic-function)
      (dolist (method (copy-list (sb-mop:generic-function-methods gf)))
        (let ((specializer (first (sb-mop:method-specializers method))))
          (when (and (typep specializer 'sb-mop:eql-specializer)
                     (stringp (sb-mop:eql-specializer-object specializer))
                     (let ((path (ignore-errors
                                  (definition-source-pathname
                                   (find-definition-source method)))))
                       (and path (uiop:pathname-equal source path))))
            (remove-method gf method)))))))

(defun %check-method-list (entry)
  "Fail before any lookup if a report omits methods needed for identity checks."
  (let ((total (gethash "method_count" entry))
        (listed (length (gethash "methods" entry))))
    (assert (and (not (eq t (gethash "truncated" entry))) (eql total listed)) ()
            "The method list for ~:@(~A~) is truncated. Received ~D of ~S methods."
            (gethash "name" entry) listed total)))

(defun identity-report (designator &key (limit 50))
  "Compile the fixture, capture a complete report and discard its fresh string method."
  (with-lock-held (*identity-lock*)
    (let ((source (truename *identity-file*))
          (*project-root* (asdf:system-source-directory :cl-mcp)))
      ;; A long-lived worker may still carry methods from earlier test runs.
      (%remove-fixture-string-methods source)
      (unwind-protect
           (progn
             (uiop:with-temporary-file (:pathname fasl :type "fasl")
               (with-compilation-unit (:override t :source-namestring (namestring source))
                 (handler-bind ((warning #'muffle-warning))
                   (load (compile-file source :output-file fasl :verbose nil :print nil)))))
             (let ((report (clos-describe-report designator :limit limit)))
               (map nil #'%check-method-list (gethash "generic_functions" report))
               report))
        (%remove-fixture-string-methods source)))))

(defun method-specialized-on (methods name)
  "Find the method whose first class specializer has the exact name NAME."
  (loop for method in methods
        for identity = (gethash "identity" method)
        for specializer = (first (sequence->list (gethash "specializers" identity)))
        when (and specializer (equal "class" (gethash "kind" specializer))
                  (equal name (gethash "name" specializer)))
          return method
        finally (error "No class specializer named ~S among ~D methods." name (length methods))))
