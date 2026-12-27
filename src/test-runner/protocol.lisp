;;;; src/test-runner/protocol.lisp
;;;;
;;;; The operations RUN-TESTS and the reload ask of each test framework backend, and
;;;; resolving TEST and TESTS names against a backend's registered tests.

(defpackage #:cl-mcp/src/test-runner/protocol
  (:use #:cl)
  (:import-from #:cl-mcp/src/code-refs-core #:parse-symbol-text)
  (:import-from #:cl-mcp/src/test-runner/result
                #:%test-id
                #:test-resolution-error)
  (:export #:%call-with-framework-hook
           #:%qualified-test-name
           #:%selected-test-symbols
           #:*test-backends*
           #:backend-discover-tests
           #:backend-forget-after-asd-reload
           #:backend-forget-before-clear
           #:backend-registered-tests
           #:backend-run-selected
           #:backend-run-system
           #:call-with-test-registration))

(in-package #:cl-mcp/src/test-runner/protocol)

(defparameter *test-backends* '(:rove :fiveam :prove :asdf)
  "The framework keywords whose reload hooks %ENSURE-SYSTEM-LOADED calls, in order.")

(defvar *framework-hook-lock* (sb-thread:make-mutex :name "test framework hooks")
  "Serializes changes to SBCL's encapsulations. Never held while running a test.")

(defun %call-with-framework-hook (name hook thunk &key applies-p)
  "Call THUNK with HOOK around calls to NAME on this thread. HOOK receives
the original function and its arguments. An optional backend may lack NAME.
SBCL installs wrappers process-wide, so each run gets a distinct tag and
passes other threads' calls through unchanged, even during overlapping runs.
APPLIES-P, a function of no arguments called on the thread that calls NAME,
decides instead whose calls HOOK is around, for a run that spans threads."
  (if (and name (fboundp name))
      (let* ((thread sb-thread:*current-thread*)
             (applies-p (or applies-p
                            (lambda () (eq thread sb-thread:*current-thread*))))
             (tag (gensym)))
        (flet ((dispatch (next &rest args)
                 (if (funcall applies-p)
                     (apply hook next args)
                     (apply next args))))
          (unwind-protect
               (progn
                 (sb-thread:with-mutex (*framework-hook-lock*)
                   (sb-int:encapsulate name tag #'dispatch))
                 (funcall thunk))
            (sb-thread:with-mutex (*framework-hook-lock*)
              (sb-int:unencapsulate name tag)))))
      (funcall thunk)))

(defgeneric call-with-test-registration (framework component thunk)
  (:documentation "Call THUNK once to load COMPONENT, tracking FRAMEWORK registrations.")
  (:method (framework component thunk)
    (declare (ignore framework component))
    (funcall thunk)))

(defmethod asdf/action:perform-with-restarts :around
    ((operation asdf:load-op) (component asdf:cl-source-file))
  ;; ASDF-FLV uses PERFORM :AROUND on the same specializers to isolate
  ;; file-local variables. Wrap the action without replacing that method.
  (labels ((load-with-backends (backends)
             (if backends
                 (call-with-test-registration
                  (first backends) component
                  (lambda () (load-with-backends (rest backends))))
                 (call-next-method))))
    (load-with-backends *test-backends*)))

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
  (:documentation "Return an EQ hash table whose keys are the test names FRAMEWORK can run,
or NIL when FRAMEWORK keeps no registry of its own.")
  (:method (framework)
    (declare (ignore framework))
    nil))

(defgeneric backend-discover-tests (framework system-name)
  (:documentation "List the qualified names of individual tests selectable in SYSTEM-NAME.
The caller has reloaded the system. Never run a test or invoke ASDF:TEST-SYSTEM.")
  (:method (framework system-name)
    (error 'test-resolution-error
           :system-name system-name
           :detail (format nil "Test discovery is unavailable for ~A." framework)
           :hint "Use discover_only with a Rove or FiveAM test system.")))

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

(defun %registered-test-names (framework)
  "Index the test names FRAMEWORK can run, including FiveAM suite names."
  (ecase framework
    ((:rove :fiveam) (backend-registered-tests framework))))

(defun %resolve-registered-test (name package framework registered)
  "Find NAME accessible in PACKAGE and registered with FRAMEWORK, without interning."
  (flet ((look-up (package)
           (multiple-value-bind (symbol status) (find-symbol name package)
             (when (and status (gethash symbol registered))
               (return-from %resolve-registered-test (values symbol package))))))
    (look-up package)
    ;; FiveAM also accepts the same name registered in its own package.
    (when (eq framework :fiveam)
      (look-up (find-package :fiveam))))
  (let ((available (loop for test being the hash-keys of registered
                         when (eq package (symbol-package test))
                           collect (symbol-name test))))
    (setf available (sort available #'string<))
    (error 'test-resolution-error
           :available (and available (coerce available 'vector))
           :detail (format nil "Test ~A::~A not found in the ~A registry."
                           (package-name package) name framework)
           :hint (format nil "The system was already reloaded. ~
                              ~:[No registered tests in ~A.~;Available in ~A: ~{~A~^, ~}.~]"
                         available (package-name package)
                         (subseq available 0 (min 20 (length available)))))))

(defun %coerce-test-symbol (test-name framework registered)
  "Resolve a qualified TEST-NAME against FRAMEWORK's REGISTERED names."
  (cond
    ((null test-name)
     (error 'test-resolution-error :detail "Test name must not be NIL"))
    ((symbolp test-name)
     (unless (symbol-package test-name)
       (error 'test-resolution-error
              :detail (format nil "Test symbol must be package-qualified: ~S" test-name)))
     (%resolve-registered-test (symbol-name test-name) (symbol-package test-name)
                               framework registered))
    ((stringp test-name)
     (multiple-value-bind (name pkg-name problem marker)
         (parse-symbol-text test-name :report-marker t)
       (unless pkg-name
         (error 'test-resolution-error
                :detail (or problem
                            (format nil "Test name must be fully qualified (pkg::name): ~A"
                                    test-name))
                :hint "Use a qualified name returned by discover_only."))
       (let ((pkg (find-package pkg-name)))
         (unless pkg
           (error 'test-resolution-error
                  :detail (format nil "Test package not found: ~A (selected ~A)."
                                  pkg-name test-name)
                  :hint "The system was already reloaded. Check the system and package names."))
         (when (and (eq marker :external)
                    (not (eq :external (nth-value 1 (find-symbol name pkg)))))
           (error 'test-resolution-error
                  :detail (format nil "~A is not an exported test name." test-name)
                  :hint "Use the package::name selector returned by discover_only."))
         (%resolve-registered-test name pkg framework registered))))
    (t
     (error 'test-resolution-error
            :detail (format nil "Test name must be a string or symbol: ~S" test-name)))))

(defun %selected-test-symbols (test tests framework)
  "Resolve TEST or TESTS completely before running any tests. Return the symbols
and, as a second value, their requested packages. An imported symbol alone
does not identify which Rove suite was selected."
  (let ((items (cond
                 (test (list test))
                 ((vectorp tests) (coerce tests 'list))
                 ((listp tests) tests)
                 (t (error 'test-resolution-error
                           :detail "tests must be an array of test names"))))
        (registered (%registered-test-names framework)))
    (when (null items)
      (error 'test-resolution-error :detail "tests must contain at least one test name"))
    (loop for item in items
          for (name package) = (multiple-value-list (%coerce-test-symbol item framework registered))
          collect name into names
          collect package into packages
          finally (return (values names packages)))))

(defun %qualified-test-name (symbol)
  "Return SYMBOL written PACKAGE::NAME, or :NAME for a keyword."
  (%test-id symbol))
