;;;; tests/test-runner-protocol-test.lisp
;;;;
;;;; The test runner's backend protocol, and the names its facade keeps.

(defpackage #:cl-mcp/tests/test-runner-protocol-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok #:testing)
  ;; The facade, which loads every backend.
  (:import-from #:cl-mcp/src/test-runner-core)
  (:import-from #:cl-mcp/src/test-runner/protocol
                #:*test-backends*
                #:backend-run-system
                #:backend-run-selected
                #:backend-registered-tests
                #:backend-forget-before-clear
                #:backend-forget-after-asd-reload))

(in-package #:cl-mcp/tests/test-runner-protocol-test)

(defun %eql-method (generic framework arity)
  "Return GENERIC's primary method specialized on (EQL FRAMEWORK), or NIL."
  (find-method generic '()
               (cons (sb-mop:intern-eql-specializer framework)
                     (make-list (1- arity) :initial-element (find-class t)))
               nil))

(deftest backends-are-listed-in-reload-order
  (ok (equal '(:rove :fiveam :prove :asdf) *test-backends*)
      "the reload calls the backends' hooks in this order"))

(deftest every-framework-backend-runs-a-system
  (dolist (framework '(:rove :fiveam :prove))
    (testing (string framework)
      (ok (%eql-method #'backend-run-system framework 2)
          "the facade loaded this backend's method")))
  (ok (find-method #'backend-run-system '() (list (find-class t) (find-class t)) nil)
      ":asdf and unknown frameworks fall back to asdf:test-system"))

(deftest only-rove-and-fiveam-select-tests
  (dolist (framework '(:prove :asdf :unknown))
    (testing (string framework)
      (ok (handler-case
              (progn (backend-run-selected framework "no-such-system" "x::y" nil) nil)
            (simple-error (e)
              (equal "Selective test execution is currently supported only with Rove"
                     (princ-to-string e))))
          "selection is refused with the message run-tests always gave")))
  (dolist (framework '(:rove :fiveam))
    (testing (string framework)
      (ok (%eql-method #'backend-run-selected framework 4)
          "this backend selects tests"))))

(deftest hooks-default-to-doing-nothing
  (ok (null (backend-registered-tests :prove)) "no registry without a method")
  (ok (null (backend-forget-before-clear :rove '("x"))) "no-op before clearing")
  (ok (null (backend-forget-after-asd-reload :fiveam "x")) "no-op after the .asd reload"))

(deftest reload-hooks-belong-to-their-backends
  (ok (%eql-method #'backend-forget-before-clear :fiveam 2)
      "FiveAM forgets its tests before the systems are cleared")
  (ok (%eql-method #'backend-forget-after-asd-reload :rove 2)
      "Rove forgets its suites after the .asd is read again"))

(deftest facade-keeps-its-exports
  (let ((names '()))
    (do-external-symbols (symbol '#:cl-mcp/src/test-runner-core)
      (push (symbol-name symbol) names))
    (ok (equal (sort names #'string<)
               (sort (list "RUN-TESTS" "DETECT-TEST-FRAMEWORK" "MAKE-LOAD-FAILURE-RESULT"
                           "MAKE-TIMEOUT-RESULT" "COERCE-TIMEOUT-SECONDS"
                           "CALL-WITH-TEST-RUN-DEADLINE" "*TEST-DEBUG-OUTPUT*"
                           "*LOAD-LOCK-WRAPPER*" "*MAX-TEST-OUTPUT-LENGTH*")
                     #'string<))
        "the nine names other modules import are still exported")))

(deftest coerce-timeout-seconds-has-one-home
  (ok (eq (find-symbol "COERCE-TIMEOUT-SECONDS" '#:cl-mcp/src/test-runner-core)
          (find-symbol "COERCE-TIMEOUT-SECONDS" '#:cl-mcp/src/utils/deadline))
      "the facade re-exports the symbol utils/deadline defines"))
