;;;; src/test-runner/protocol.lisp
;;;;
;;;; The operations RUN-TESTS and the reload ask of each test framework backend.

(defpackage #:cl-mcp/src/test-runner/protocol
  (:use #:cl)
  (:export #:*test-backends*
           #:backend-forget-after-asd-reload
           #:backend-forget-before-clear
           #:backend-registered-tests
           #:backend-run-selected
           #:backend-run-system))

(in-package #:cl-mcp/src/test-runner/protocol)

(defparameter *test-backends* '(:rove :fiveam :prove :asdf)
  "The framework keywords whose reload hooks %ENSURE-SYSTEM-LOADED calls, in order.")

(defgeneric backend-run-system (framework system-name)
  (:documentation "Run every test of SYSTEM-NAME with FRAMEWORK and return the result table."))

(defgeneric backend-run-selected (framework system-name test tests)
  (:documentation "Run only TEST, a name, or TESTS, a list of names, of SYSTEM-NAME with
FRAMEWORK and return the result table.  A framework without a method cannot
select tests.")
  (:method (framework system-name test tests)
    (declare (ignore framework system-name test tests))
    (error "Selective test execution is currently supported only with Rove")))

(defgeneric backend-registered-tests (framework)
  (:documentation "Return an EQ hash table whose keys are the test names FRAMEWORK can run.")
  (:method (framework)
    (declare (ignore framework))
    nil))

(defgeneric backend-forget-before-clear (framework system-names)
  (:documentation "Forget FRAMEWORK's tests made by the files a reload of SYSTEM-NAMES will
load again.  Called before ASDF:CLEAR-SYSTEM, while those systems are still
registered.")
  (:method (framework system-names)
    (declare (ignore framework system-names))
    nil))

(defgeneric backend-forget-after-asd-reload (framework system-name)
  (:documentation "Forget FRAMEWORK's tests made by the files ASDF's new plan for SYSTEM-NAME
will load.  Called after the system's .asd has been read again.")
  (:method (framework system-name)
    (declare (ignore framework system-name))
    nil))
