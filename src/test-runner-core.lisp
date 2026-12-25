;;;; src/test-runner-core.lisp
;;;;
;;;; Entry point of the test runner.  Each framework backend lives in
;;;; src/test-runner/; this package keeps the names other modules import.

(defpackage #:cl-mcp/src/test-runner-core
  (:use #:cl)
  (:documentation "Run tests with RUN-TESTS; the names other modules import from the test runner.")
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:import-from #:cl-mcp/src/utils/project-files
                #:registered-system-source #:add-system-source)
  (:import-from #:cl-mcp/src/log
                #:log-event)
  (:import-from #:cl-mcp/src/utils/deadline
                #:call-with-deadline-thread
                #:coerce-timeout-seconds)
  (:import-from #:cl-mcp/src/test-runner/detection
                #:%declared-test-frameworks
                #:%framework-from-image)
  (:import-from #:cl-mcp/src/test-runner/result
                #:*max-test-output-length*
                #:*test-debug-output*
                #:make-load-failure-result
                #:make-resolution-failure-result
                #:make-timeout-result
                #:test-resolution-error)
  (:import-from #:cl-mcp/src/test-runner/protocol
                #:backend-discover-tests
                #:backend-run-selected
                #:backend-run-system)
  (:import-from #:cl-mcp/src/test-runner/asdf-fallback
                #:run-asdf-fallback)
  (:import-from #:cl-mcp/src/test-runner/reload
                #:%call-with-load-lock
                #:%ensure-system-loaded
                #:*load-lock-wrapper*)
  (:import-from #:cl-mcp/src/test-runner/fiveam
                #:%find-fiveam-suites-for-system)
  ;; Every backend, for its methods on the protocol.
  (:import-from #:cl-mcp/src/test-runner/prove)
  (:import-from #:cl-mcp/src/test-runner/rove)
  (:export #:run-tests
           #:detect-test-framework
           #:make-load-failure-result
           #:make-timeout-result
           #:coerce-timeout-seconds
           #:call-with-test-run-deadline
           #:*test-debug-output*
           #:*load-lock-wrapper*
           #:*max-test-output-length*))

(in-package #:cl-mcp/src/test-runner-core)

(defun detect-test-framework (system-name)
  "Detect which test framework SYSTEM-NAME uses.
Return :ROVE, :FIVEAM, :PROVE, or :ASDF (fallback), without loading systems.

Look for known frameworks in the system's own :depends-on first, then in
its transitive dependencies.  When several frameworks are declared, prefer
FiveAM if the system has registered FiveAM suites.  Otherwise use the first
declared framework in *TEST-FRAMEWORK-SYSTEMS* order.

Use :ASDF for a registered system with no known framework in its
dependencies.  Only guess from the loaded packages when ASDF has not
registered the system."
  (let ((declared (%declared-test-frameworks system-name)))
    (cond ((null declared)
           (if (ignore-errors (asdf:registered-system system-name))
               :asdf
               (%framework-from-image)))
          ((null (rest declared)) (first declared))
          ((and (member :fiveam declared)
                (%find-fiveam-suites-for-system system-name))
           :fiveam)
          (t (first declared)))))

(defun %resolve-framework (system-name framework)
  "Resolve FRAMEWORK argument to a backend keyword.
When FRAMEWORK is NIL or \"auto\", detect from SYSTEM-NAME."
  (cond
    ((null framework)
     (detect-test-framework system-name))
    ((and (stringp framework)
          (string-equal framework "auto"))
     (detect-test-framework system-name))
    ((stringp framework)
     (intern (string-upcase framework) :keyword))
    ((symbolp framework)
     (intern (string-upcase (symbol-name framework)) :keyword))
    (t
     (error "framework must be a string or symbol: ~S" framework))))

(defun call-with-test-run-deadline (thunk timeout-seconds)
  "Run THUNK (a test run) on a dedicated thread, answering by TIMEOUT-SECONDS.
Returns three values: a result, a status keyword, and whether the run thread
was left behind.

  :OK       THUNK returned; the result is its value.
  :TIMEOUT  TIMEOUT-SECONDS elapsed first; the result is those seconds.
  :ERROR    THUNK signalled; the result is the condition object.

Running off the caller's thread is what keeps one wedged suite from taking the
session down.  A suite that leaves a blocking call running -- a server accept
loop, say -- cannot be interrupted; run inline it pins the worker's single
connection thread, and every later tool call for that session hangs with it.
Here the caller is answered at the deadline no matter what the suite left
running.

The third value is true when the run thread outlived both the cooperative
unwind and DESTROY-THREAD.  Such a thread is still executing: it may hold
*ASDF-LOAD-LOCK* or a lock of the suite's own, so the caller should tell the
user the worker needs replacing rather than present a plain timeout.

See CALL-WITH-DEADLINE-THREAD for how the deadline is enforced, and for why a
run that completes while the deadline is being enforced still yields its real
result instead of a timeout."
  (multiple-value-bind (result status leaked)
      (call-with-deadline-thread thunk timeout-seconds :name "mcp-run-tests")
    (when leaked
      (ignore-errors
       (log-event :warn "test.runner.deadline.thread-leaked"
                  "timeout" timeout-seconds
                  "thread" "mcp-run-tests")))
    (values (if (eq status :ok) (first result) result) status leaked)))

(defun %run-loaded-tests (system-name framework test tests discover-only)
  "Dispatch the loaded system outside the ASDF load lock."
  (handler-case
      (let ((fw (%resolve-framework system-name framework))
            (selective-requested-p (or test tests)))
        (log-event :info "test.runner" "action" (if discover-only "discover" "run-tests")
                   "system" system-name
                   "framework" (string-downcase (symbol-name fw)) "test"
                   (cond (test (princ-to-string test)) (tests "selected")
                         (t "all")))
        (let ((library (case fw (:rove "Rove") (:fiveam "FiveAM"))))
          (cond
            (discover-only
             (when (and library (not (find-package fw)))
               (error 'test-resolution-error
                      :detail (format nil "~A is not loaded for ~A." library system-name)
                      :hint "Check the test system and its framework."))
             (let ((names (sort (backend-discover-tests fw system-name) #'string<)))
               (make-ht "system" system-name "framework" (string-downcase (symbol-name fw))
                        "discovered" (length names) "tests" (coerce names 'vector))))
            ((and library (not (find-package fw)))
             (when selective-requested-p
               (error
                "Selective test execution with TEST/TESTS requires ~A for system ~A"
                library system-name))
             (log-event :warn "test.runner" "message"
                        (format nil "~A not loaded, using ASDF fallback" library))
             (run-asdf-fallback system-name))
            (selective-requested-p
             (backend-run-selected fw system-name test tests))
            (t
             (backend-run-system fw system-name)))))
    (test-resolution-error (e)
      (make-resolution-failure-result e system-name))))

(defun run-tests (system-name &key framework test tests discover-only)
  "Run tests for SYSTEM-NAME using the specified or auto-detected FRAMEWORK.
If TEST is provided, run only that specific test.
If TESTS is provided, run those specific tests (array/list of fully qualified names).
With DISCOVER-ONLY, reload and list selectable Rove or FiveAM tests without
running them. Loading a system can itself execute arbitrary top-level code.
Returns a hash table with structured results.

Two failure categories are converted into structured hashes so callers always
receive machine-readable data rather than an opaque RPC error:
  - System-load failures (%ENSURE-SYSTEM-LOADED) -> MAKE-LOAD-FAILURE-RESULT
    (framework :load-error).
  - Test-target resolution failures, signaled as TEST-RESOLUTION-ERROR by the
    Rove and FiveAM paths (no matching suite, unknown test name, missing test
    package) -> MAKE-RESOLUTION-FAILURE-RESULT (framework :unresolved).
Other errors (framework-internal bugs) still propagate normally so genuine
failures remain visible.

Only the load phase runs through *LOAD-LOCK-WRAPPER* (see its docstring).
The framework run is deliberately left outside it: test code is arbitrary and
may itself block on the caller's lock."
  (when (and discover-only (or test tests))
    (return-from run-tests
      (make-resolution-failure-result
       (make-condition 'test-resolution-error
                       :detail "discover_only cannot be combined with test or tests."
                       :hint "Discover names first, then select tests in a separate call.")
       (asdf:coerce-name system-name))))
  (when (and test tests) (error "Specify either TEST or TESTS, not both"))
  ;; Normalize the designator once, at the entry point.  RUN-TESTS is exported
  ;; and the Rove path accepts a symbol, but LOG-EVENT serializes its values
  ;; with yason, which cannot encode a symbol: the encoder signals mid-object,
  ;; IGNORE-ERRORS inside the logger swallows it, and the half-written line
  ;; then swallows the next one, corrupting the NDJSON stream a client is
  ;; reading.  Coercing here keeps every downstream consumer on strings.
  ;;
  ;; ASDF:COERCE-NAME downcases symbol designators and preserves strings,
  ;; matching ASDF:FIND-SYSTEM's lookup rules.
  (setf system-name (asdf:coerce-name system-name))
  ;; %ensure-system-loaded re-raises load failures via (error "~A" ...),
  ;; so simple-error is the precise contract.  Catching plain ERROR would
  ;; mask serious-condition subclasses or interactive-interrupt that
  ;; should bubble up as bugs rather than be silently bucketed into a
  ;; load-failure result.
  (let ((root *project-root*)
        (source-file nil))
    (handler-case
        (%call-with-load-lock
         (lambda ()
           (%ensure-system-loaded system-name)
           (setf source-file (registered-system-source system-name))))
      (simple-error (load-err)
        (return-from run-tests
          (make-load-failure-result system-name load-err))))
    (add-system-source (%run-loaded-tests system-name framework test tests discover-only)
                       source-file root)))
