;;;; tests/test-runner-protocol-test.lisp
;;;;
;;;; The test runner's backend protocol, and the names its facade keeps.

(defpackage #:cl-mcp/tests/test-runner-protocol-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok #:testing)
  ;; The facade, which loads every backend.
  (:import-from #:cl-mcp/src/test-runner-core)
  (:import-from #:cl-mcp/src/test-runner/protocol
                #:%call-with-framework-hook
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

(defun %hook-target (value)
  "Return VALUE so the test can observe which calls went through the hook."
  value)

(deftest framework-hook-stays-on-the-run-thread-and-unwinds
  (let ((original (symbol-function '%hook-target)))
    (ok (equal '((:wrapped :here) :there)
               (catch 'done
                 (%call-with-framework-hook
                  '%hook-target
                  (lambda (next value) (list :wrapped (funcall next value)))
                  (lambda ()
                    (let ((thread (sb-thread:make-thread (lambda () (%hook-target :there)))))
                      (throw 'done (list (%hook-target :here) (sb-thread:join-thread thread)))))))))
    (ok (eq original (symbol-function '%hook-target)))
    (ok (eq :after (%hook-target :after)))))

(defvar *hooked* nil
  "True on a thread whose calls the test below wants hooked.")

(deftest framework-hook-can-follow-a-run-to-other-threads
  (flet ((on-a-thread (hooked)
           (sb-thread:join-thread
            (sb-thread:make-thread
             (lambda () (let ((*hooked* hooked)) (%hook-target :there)))))))
    (ok (equal '(:here (:wrapped :there) :there)
               (%call-with-framework-hook
                '%hook-target
                (lambda (next value) (list :wrapped (funcall next value)))
                (lambda () (list (%hook-target :here) (on-a-thread t) (on-a-thread nil)))
                :applies-p (lambda () *hooked*)))
        "APPLIES-P decides on the calling thread, the run's own included")))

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

(deftest re-exported-names-are-their-homes-symbols
  ;; A re-export that imported a same-named symbol from the wrong package would
  ;; still pass FACADE-KEEPS-ITS-EXPORTS, and a special variable bound through
  ;; one symbol would then go unseen through the other.
  (dolist (entry '(("COERCE-TIMEOUT-SECONDS" "CL-MCP/SRC/UTILS/DEADLINE")
                   ("MAKE-LOAD-FAILURE-RESULT" "CL-MCP/SRC/TEST-RUNNER/RESULT")
                   ("MAKE-TIMEOUT-RESULT" "CL-MCP/SRC/TEST-RUNNER/RESULT")
                   ("*TEST-DEBUG-OUTPUT*" "CL-MCP/SRC/TEST-RUNNER/RESULT")
                   ("*MAX-TEST-OUTPUT-LENGTH*" "CL-MCP/SRC/TEST-RUNNER/RESULT")
                   ("*LOAD-LOCK-WRAPPER*" "CL-MCP/SRC/TEST-RUNNER/RELOAD")))
    (destructuring-bind (name home) entry
      (testing name
        (multiple-value-bind (facade-symbol facade-status)
            (find-symbol name '#:cl-mcp/src/test-runner-core)
          (multiple-value-bind (home-symbol home-status) (find-symbol name home)
            (ok (and (eq facade-status :external)
                     (eq home-status :external)
                     (eq facade-symbol home-symbol))
                "the facade exports the very symbol its home package exports")))))))
