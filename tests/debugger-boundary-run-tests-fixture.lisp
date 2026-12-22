(defpackage #:cl-mcp/tests/debugger-boundary-run-tests-fixture
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok))

(in-package #:cl-mcp/tests/debugger-boundary-run-tests-fixture)

(define-condition run-tests-boundary-condition (condition) ())

(deftest control-stack-exhaustion
  (labels ((recurse (n) (1+ (recurse n))))
    (handler-case (recurse 1)
      (storage-condition () (ok t "caught stack exhaustion in the test")))))

(deftest ordinary-rove-failure
  (ok nil "ordinary Rove assertion failure"))

(deftest direct-condition-reaches-worker-boundary
  (error 'run-tests-boundary-condition))
