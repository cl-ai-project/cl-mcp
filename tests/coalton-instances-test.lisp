(defpackage #:cl-mcp/tests/coalton-instances-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok)
  (:import-from #:cl-mcp/tests/spec-wire-test #:with-wire-server #:with-session #:%tool)
  (:import-from #:cl-mcp/specs/spec-response-fixtures #:json-at #:json-true-p #:json-false-p))

(in-package #:cl-mcp/tests/coalton-instances-test)

(defparameter *fixture-package* "CL-MCP-COALTON-INSTANCES-FIXTURE")

(defun %load-classes (client route)
  (let ((root (uiop:native-namestring (asdf:system-source-directory "cl-mcp"))))
    (apply #'%tool client "fs-set-project-root" "path" root route))
  (let ((loaded (apply #'%tool client "load-system" "system" "coalton/library" route)))
    (ok (equal "loaded" (json-at loaded "status"))))
  (apply #'%tool client "repl-eval" "code"
         "(defpackage #:cl-mcp-coalton-instances-fixture
             (:use #:coalton #:coalton-prelude)
             (:export #:probe #:empty-probe))"
         route)
  (multiple-value-bind (reply text)
      (apply #'%tool client "repl-eval"
             "package" *fixture-package* "code"
             "(coalton-toplevel
                (define-class (Probe :a)
                  (probe? (:a -> Boolean)))
                (define-class (Empty-Probe :a)
                  (empty-probe? (:a -> Boolean)))
                (define-instance (Probe Integer)
                  (define (probe? _) True))
                (define-instance (Eq :b => (Probe (Tuple :a :b)))
                  (define (probe? _) True)))
              :classes-ready"
             route)
    (declare (ignore reply))
    (ok (search ":classes-ready" text :test #'char-equal))))

(defun %list-instances (client class &rest args)
  (json-at (apply #'%tool client "coalton-list-instances" "class" class args)
           "structuredContent"))

(defun %check-instance-pages (client route)
  (let* ((class (concatenate 'string *fixture-package* ":PROBE"))
         (first (apply #'%list-instances client class "limit" 1 route))
         (second (apply #'%list-instances client class "offset" 1 "limit" 1 route))
         (rows (concatenate 'list (json-at first "instances") (json-at second "instances")))
         (constrained (find-if (lambda (row) (plusp (length (json-at row "constraints")))) rows))
         (concrete (find-if (lambda (row) (zerop (length (json-at row "constraints")))) rows))
         (empty (apply #'%list-instances client
                       (concatenate 'string *fixture-package* ":EMPTY-PROBE") route))
         (missing (apply #'%list-instances client
                         (concatenate 'string *fixture-package* "::NO-SUCH-CLASS") route)))
    (ok (equal "ok" (json-at first "status")))
    (ok (equal class (json-at first "class")))
    (ok (eql 2 (json-at first "total_count")))
    (ok (eql 1 (length (json-at first "instances"))))
    (ok (json-true-p (json-at first "has_more")))
    (ok (eql 1 (length (json-at second "instances"))))
    (ok (json-false-p (json-at second "has_more")))
    (ok (search "INTEGER" (or (json-at concrete "head") "") :test #'char-equal))
    (ok (search "TUPLE" (or (json-at constrained "head") "") :test #'char-equal))
    (ok (search ":A :B" (or (json-at constrained "head") "") :test #'char-equal))
    (let ((constraints (json-at constrained "constraints")))
      (ok (eql 1 (length constraints)))
      (when (plusp (length constraints))
        (ok (search "EQ :B" (elt constraints 0) :test #'char-equal))))
    (ok (equal "ok" (json-at empty "status")))
    (ok (typep (json-at empty "instances") 'vector))
    (ok (eql 0 (length (json-at empty "instances"))))
    (ok (equal "class-not-found" (json-at missing "status")))
    (multiple-value-bind (reply text)
        (apply #'%tool client "repl-eval" "code"
               "(if (find-symbol \"NO-SUCH-CLASS\" \"CL-MCP-COALTON-INSTANCES-FIXTURE\")
                    :interned :not-interned)"
               route)
      (declare (ignore reply))
      (ok (search ":not-interned" text :test #'char-equal)))))

(deftest coalton-instances-follow-the-selected-repl
  (with-wire-server (port :worker-pool t :tool-groups '(:coalton))
    (with-session (client port)
      (let ((route '("agent_id" "coalton-fixture")))
        (%load-classes client route)
        (%check-instance-pages client route)
        (let ((cold (%list-instances client
                                     "CL-MCP-COALTON-INSTANCES-FIXTURE:PROBE"
                                     "agent_id" "other-repl")))
          (ok (equal "coalton-not-loaded" (json-at cold "status"))))))))

(deftest coalton-instances-use-the-inline-environment
  (with-wire-server (port :worker-pool nil :tool-groups '(:coalton))
    (with-session (client port)
      (%load-classes client nil)
      (%check-instance-pages client nil))))
