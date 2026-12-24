(defpackage #:cl-mcp/tests/coalton-instances-test
  (:use #:cl)
  ;; A run-tests worker inherits MCP_NO_WORKER_POOL=1. Finish loading the
  ;; provider before the nested TCP server selects its own pool mode.
  (:import-from #:cl-mcp/ext/coalton/parent)
  (:import-from #:rove #:deftest #:ok)
  (:import-from #:cl-mcp/tests/spec-wire-test #:with-wire-server #:with-session #:%tool)
  (:import-from #:cl-mcp/specs/spec-response-fixtures #:json-at #:json-true-p #:json-false-p))

(in-package #:cl-mcp/tests/coalton-instances-test)

(defparameter *fixture-package* "CL-MCP-COALTON-INSTANCES-FIXTURE")

(defun %load-classes (client route)
  (let ((root (uiop:native-namestring (asdf:system-source-directory "cl-mcp"))))
    (apply #'%tool client "fs-set-project-root" "path" root route))
  ;; The full tier has already loaded the library in the inline image.
  (let ((loaded (apply #'%tool client "load-system" "system" "coalton/library"
                       "force" yason:false route)))
    (ok (equal "loaded" (json-at loaded "status")) (json-at loaded "message")))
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

(defun %probe-tuple-p (head constraints)
  "Check the complete Probe tuple and its single constraint in either printer syntax."
  (let ((prefix (concatenate 'string *fixture-package* ":PROBE ")))
    (and (stringp head)
         (uiop:string-prefix-p prefix head)
         (member (subseq head (length prefix))
                 '("#[:A :B]" "(COALTON/CLASSES:TUPLE :A :B)" "(TUPLE :A :B)")
                 :test #'string-equal)
         (eql 1 (length constraints))
         (member (elt constraints 0) '("COALTON/CLASSES:EQ :B" "EQ :B") :test #'equalp))))

(deftest coalton-probe-checks-tuple-order-and-constraint
  (flet ((matches (argument &optional (constraints #("COALTON/CLASSES:EQ :B")))
           (%probe-tuple-p (format nil "~A:PROBE ~A" *fixture-package* argument)
                           constraints)))
    (ok (matches "#[:A :B]"))
    (ok (matches "(COALTON/CLASSES:TUPLE :A :B)"))
    (ok (matches "(TUPLE :A :B)" #("EQ :B")))
    (ok (not (matches "#[:B :A]")))
    (ok (not (matches "(COALTON/CLASSES:TUPLE :B :A)")))
    (ok (not (matches "(OTHER :A :B)")))
    (ok (not (matches "#[:A :B :C]")))
    (ok (not (matches "#[:A :B]" #("COALTON/CLASSES:EQ :A"))))
    (ok (not (matches "(TUPLE :A :B)" #("EQ :B" "EQ :A"))))))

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
    (ok (%probe-tuple-p (json-at constrained "head") (json-at constrained "constraints")))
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

(deftest coalton-forced-reload-reports-the-package-lock
  ;; Keep this in a disposable worker. Reloading the pinned library after
  ;; ASDF:CLEAR-SYSTEM tries to redefine a symbol in a locked package.
  (with-wire-server (port :worker-pool t :tool-groups '(:coalton))
    (with-session (client port)
      (%tool client "fs-set-project-root" "path"
             (uiop:native-namestring (asdf:system-source-directory "cl-mcp")))
      (flet ((load-library (force)
               (%tool client "load-system" "system" "coalton/library" "force" force)))
        (dotimes (i 2)
          (let ((loaded (load-library yason:false)))
            (ok (equal "loaded" (json-at loaded "status")) (json-at loaded "message"))))
        (let ((forced (load-library yason:true)))
          (ok (equal "error" (json-at forced "status")))
          (ok (search "Lock on package COALTON/EXPERIMENTAL/LOOPS"
                      (or (json-at forced "message") "") :test #'char-equal)))))))
