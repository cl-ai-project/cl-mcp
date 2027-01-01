;;;; src/worker/handlers.lisp
;;;;
;;;; Method handlers for worker JSON-RPC server.  Each handler wraps
;;;; a core function and builds the response structure expected by
;;;; the MCP tool layer.  The worker server's %dispatch-request
;;;; wraps handler return values in a JSON-RPC result envelope, so
;;;; handlers return just the payload hash-table.

(defpackage #:cl-mcp/src/worker/handlers
  (:use #:cl)
  (:import-from #:cl-mcp/src/repl-core
                #:repl-eval)
  (:import-from #:cl-mcp/src/code-core
                #:code-find-definition
                #:code-describe-symbol
                #:symbol-not-describable
                #:symbol-not-describable-name
                #:symbol-package-missing
                #:code-find-references-report
                #:generic-function-method-count)
  (:import-from #:cl-mcp/src/clos-core
                #:clos-describe-report)
  (:import-from #:cl-mcp/src/clos-verify-core
                #:verify-entries)
  (:import-from #:cl-mcp/src/system-loader-core
                #:load-system
                #:*system-load-lock-wrapper*)
  (:import-from #:cl-mcp/src/test-runner/batch #:validate-test-targets #:run-test-batch)
  (:import-from #:cl-mcp/src/test-runner/image #:test-image #:unavailable-drift)
  (:import-from #:cl-mcp/src/test-runner/saved #:call-with-saved-load #:attach-saved-report)
  (:import-from #:cl-mcp/src/test-runner-core
                #:run-tests
                #:call-with-test-run-deadline
                #:make-timeout-result
                #:*load-lock-wrapper*)
  (:import-from #:cl-mcp/src/inspect-core
                #:inspect-object-by-id)
  (:import-from #:cl-mcp/src/macroexpand-request #:lisp-macroexpand)
  (:import-from #:cl-mcp/src/lisp-edit-form-core
                #:file-unparseable-error #:file-unparseable-path
                #:file-unparseable-unavailable-readtable)
  (:import-from #:cl-mcp/src/project-root
                #:*project-root*
                #:register-project-root-source-registry)
  (:import-from #:cl-mcp/src/worker/fasl-cache
                #:isolate-project-fasls
                #:ensure-project-fasls-isolated)
  (:import-from #:cl-mcp/src/log
                #:log-event)
  (:import-from #:cl-mcp/src/utils/deadline
                #:call-with-deadline-thread
                #:coerce-timeout-seconds)
  (:import-from #:cl-mcp/src/utils/paths
                #:broad-root-p
                #:registered-source-namestring
                #:native-path-namestring)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht
                #:text-content
                #:arg-validation-error #:validation-message #:json-bool #:transient-error)
  (:import-from #:cl-mcp/src/tools/response-builders
                #:build-eval-response
                #:build-load-system-response
                #:build-run-tests-response
                #:build-code-find-response
                #:build-code-describe-response
                #:build-code-describe-not-found-response
                #:build-tool-refusal-response
                #:build-code-find-references-response
                #:build-inspect-response
                #:expand-and-build-response)
  (:import-from #:alexandria #:hash-table-alist)
  (:import-from #:cl-mcp/extensions #:worker-method-systems #:worker-method-default-timeout)
  (:import-from #:cl-mcp/src/utils/sanitize
                #:decode-json-text #:sanitize-for-json #:sanitize-error-message)
  (:import-from #:cl-mcp/src/worker/server
                #:register-method)
  (:import-from #:cl-mcp/src/worker/init-hook
                #:with-asdf-load-lock
                #:*asdf-load-lock-timeout*
                #:handle-init-start
                #:handle-init-status)
  (:export #:register-all-handlers #:register-worker-handler))

(in-package #:cl-mcp/src/worker/handlers)

;;; ---------------------------------------------------------------------------
;;; Internal helpers
;;; ---------------------------------------------------------------------------

(defun %bool-default (params key default)
  "Extract boolean KEY from PARAMS hash-table with DEFAULT.
Distinguishes between key-not-present (use DEFAULT) and
key-present-with-false (use NIL)."
  (multiple-value-bind (val present-p)
      (gethash key params)
    (if present-p val default)))

;;; ---------------------------------------------------------------------------
;;; worker/eval
;;; ---------------------------------------------------------------------------

(defun %handle-eval (params)
  "Evaluate code and return the same response structure as define-tool
\"repl-eval\": content, stdout, stderr, and optional result_object_id,
result_preview, and error_context."
  (let* ((code (gethash "code" params))
         (package (gethash "package" params))
         (print-level (gethash "print_level" params))
         (print-length (gethash "print_length" params))
         ;; Coerced for the same reason %HANDLE-LOAD-SYSTEM coerces: params
         ;; arrive unvalidated here, and %REPL-EVAL-WITH-TIMEOUT treats a
         ;; non-real value as "no deadline at all" -- so a string would run
         ;; unbounded while the proxy, which does accept it, budgets for it
         ;; and kills the worker when that budget runs out.
         (raw-timeout (gethash "timeout_seconds" params))
         (timeout-seconds (coerce-timeout-seconds raw-timeout))
         (max-output-length (gethash "max_output_length" params))
         (safe-read (gethash "safe_read" params))
         (retain-result (%bool-default params "retain_result" t))
         (include-result-preview (%bool-default params "include_result_preview" t))
         (preview-max-depth (gethash "preview_max_depth" params))
         (preview-max-elements (gethash "preview_max_elements" params))
         (locals-preview-frames (gethash "locals_preview_frames" params))
         (locals-preview-max-depth (gethash "locals_preview_max_depth" params))
         (locals-preview-max-elements (gethash "locals_preview_max_elements" params))
         (locals-preview-skip-internal (%bool-default params "locals_preview_skip_internal" t))
         (start (when (gethash "queue_timeout_seconds" params) (get-internal-real-time))))
    (unless code
      (error "code is required"))
    (when (and raw-timeout (null timeout-seconds))
      (error "timeout_seconds must be a positive number"))
    ;; Checked for the same reason timeout_seconds is: params arrive
    ;; unvalidated here, and REPL-EVAL's declaimed ftype would turn a bad one
    ;; into a raw TYPE-ERROR naming an internal type, rather than a message
    ;; naming the argument the client got wrong.
    (when (and max-output-length
               (not (and (integerp max-output-length)
                         (not (minusp max-output-length)))))
      (error "max_output_length must be a non-negative integer"))
    (multiple-value-bind (printed raw-value stdout stderr error-context timed-out)
        (repl-eval code
                   :package (or package *package*)
                   :print-level print-level
                   :print-length print-length
                   ;; Always a server-side deadline, as run-tests has: without
                   ;; one an accidental (loop) pins this worker's single
                   ;; connection thread, and the proxy -- which budgets for
                   ;; this same default -- eventually gives up and kills the
                   ;; worker, resetting the session for what should have been
                   ;; a timeout report.
                   :timeout-seconds (or timeout-seconds 300)
                   :max-output-length max-output-length
                   :safe-read safe-read
                   :locals-preview-frames locals-preview-frames
                   :locals-preview-max-depth locals-preview-max-depth
                   :locals-preview-max-elements locals-preview-max-elements
                   :locals-preview-skip-internal locals-preview-skip-internal)
      (build-eval-response printed raw-value stdout stderr error-context
                           :evaluation-start start
                           :retain-result retain-result
                           :include-result-preview include-result-preview
                           :preview-max-depth (or preview-max-depth 1)
                           :preview-max-elements (or preview-max-elements 8)
                           :max-output-length max-output-length
                           :timed-out timed-out))))

;;; ---------------------------------------------------------------------------
;;; worker/load-system
;;; ---------------------------------------------------------------------------

(defun %handle-load-system (params)
  "Load an ASDF system.  Returns the same structure as define-tool
\"load-system\".  Serializes against every other cl-mcp-mediated ASDF load
through *ASDF-LOAD-LOCK*.

The lock is taken from inside LOAD-SYSTEM's own deadline thread rather than
around the call, by way of *SYSTEM-LOAD-LOCK-WRAPPER*, so the thread doing the
ASDF work is the thread holding the lock.  Wrapping the call instead would
release the lock the moment this handler was answered -- and a load that
outlived its deadline is still running inside ASDF, so the next load would
start a second ASDF operation alongside the first.  It also keeps the wait for
the lock inside the caller's timeout_seconds instead of ahead of it, which
matters because the proxy only allows that timeout plus a small margin before
it gives up and kills the worker."
  (let* ((system (gethash "system" params))
         (force (%bool-default params "force" t))
         (clear-fasls (gethash "clear_fasls" params))
         (raw-timeout (gethash "timeout_seconds" params))
         ;; Params arrive straight off the wire here, so the value has had no
         ;; type check: calling PLUSP on it directly turns a string into a raw
         ;; TYPE-ERROR reported as "Internal error during load-system".
         (timeout-seconds (coerce-timeout-seconds raw-timeout)))
    (unless system
      (error "system is required"))
    (when (and raw-timeout (null timeout-seconds))
      (error "timeout_seconds must be a positive number"))
    (let* ((budget (or timeout-seconds 120))
           (registered-source nil)
           (ht (let ((*system-load-lock-wrapper*
                       (lambda (thunk)
                         ;; Bound inside the lambda, not around it: this runs
                         ;; on the deadline thread, which does not inherit
                         ;; bindings made here.
                         ;; A margin below the load's own budget, so which of
                       ;; the two fires is settled by design rather than by
                       ;; the deadline poller's 50 ms granularity.  The lock
                       ;; message names the thread holding it and what to do;
                       ;; the load's generic timeout does not.  Proportional
                       ;; rather than "one second less": timeout_seconds
                       ;; accepts fractions, and a fixed second inverts the
                       ;; ordering for anything under two.
                       (let ((*asdf-load-lock-timeout* (* budget 9/10)))
                           (with-asdf-load-lock
                             (multiple-value-prog1 (funcall thunk)
                               (setf registered-source
                                     (registered-source-namestring system))))))))
                 (load-system system
                              :force force
                              :clear-fasls clear-fasls
                              :dependency-warnings (gethash "dependency_warnings" params)
                              :timeout-seconds budget))))
      ;; Private worker metadata. The parent consumes it before publication.
      (when (and registered-source (equal "external" (gethash "asd_location" ht))
                 (equal "loaded" (gethash "status" ht)))
        (setf (gethash "_registered_source_directory" ht) registered-source))
      (let ((profile (gethash "_coalton_profile" params)))
        (when (and (hash-table-p profile) (equal (gethash "status" ht) "loaded"))
          (handler-case
              (progn
                (let ((*asdf-load-lock-timeout* (min 2 budget)))
                   (with-asdf-load-lock
                     (asdf:load-system "cl-mcp/ext/coalton/runtime")))
                (setf (gethash "_coalton_metadata" ht)
                      (uiop:symbol-call :cl-mcp/ext/coalton/runtime
                                        :registered-metadata profile)))
            (error (condition)
              (log-event :debug "coalton.metadata-unavailable"
                         "reason" (sanitize-error-message condition))))))
      (build-load-system-response system ht))))

;;; ---------------------------------------------------------------------------
;;; worker/run-tests
;;; ---------------------------------------------------------------------------

(defun %handle-run-tests (params)
  "Run tests for a system.  Returns the same structure as define-tool
\"run-tests\".  Honors timeout_seconds to limit test execution time.
Holds *ASDF-LOAD-LOCK* only for RUN-TESTS' force-reload phase, by binding
*LOAD-LOCK-WRAPPER*, so a load here cannot overlap a concurrent load.  The
test run itself must NOT hold the lock: the suite may take a lock of its
own or block on one, and a test that blocked on *ASDF-LOAD-LOCK* while the
lock sat with its holder waiting for the run would deadlock.

The run executes on its own thread under CALL-WITH-TEST-RUN-DEADLINE, so
it cannot pin this worker's single connection thread.  That matters for a
suite that leaves something blocking behind -- a server accept loop, say:
SB-EXT:WITH-TIMEOUT cannot interrupt a blocking foreign call, so run
inline such a suite would wedge the connection thread and every later tool
call for this session with it.  Polling bounds the wait regardless, and the
caller is answered at the deadline even while the suite is still blocked."
  (let ((system (gethash "system" params))
        (framework (gethash "framework" params))
        (test (gethash "test" params))
        (tests (gethash "tests" params))
        (timeout (coerce-timeout-seconds (gethash "timeout_seconds" params))))
    (validate-test-targets params)
    (when (gethash "systems" params)
      (let ((seconds (or timeout 300)))
        (return-from %handle-run-tests
          (run-test-batch
           (gethash "systems" params) framework seconds
           :load-wrapper (lambda (thunk)
                           (let ((*asdf-load-lock-timeout* (* seconds 9/10)))
                             (with-asdf-load-lock (funcall thunk))))))))
    ;; Always enforce a server-side deadline so the worker's connection
    ;; thread is never blocked indefinitely.  Use the documented default
    ;; (300 s) when the client omits timeout_seconds.
    (let* ((effective-timeout (or timeout 300))
           (observations (and (gethash "clean" params) (make-ht)))
           (load-done (and observations (sb-thread:make-semaphore)))
           (capture observations))
      (flet ((do-run ()
               ;; The lock covers RUN-TESTS' force-reload only; see the
               ;; docstring for why the test run itself must stay outside it.
               (let ((*load-lock-wrapper*
                       (lambda (thunk)
                         ;; Bound to the caller's budget, as %HANDLE-LOAD-SYSTEM
                         ;; does, so the lock's own diagnostic can actually be
                         ;; reached: left at the global default a caller asking
                         ;; for less than that always meets the run deadline
                         ;; first and never sees which thread held the lock.
                         (let ((*asdf-load-lock-timeout*
                                 (* effective-timeout 9/10)))
                           (with-asdf-load-lock
                             ;; Nested RUN-TESTS still takes the lock but cannot
                             ;; replace this run's observations or publish twice.
                             (if (shiftf capture nil)
                                 (unwind-protect
                                      (call-with-saved-load thunk system (gethash "image" params)
                                                            observations)
                                   (sb-thread:signal-semaphore load-done))
                                 (funcall thunk)))))))
                 (run-tests system
                            :framework framework
                            :discover-only (gethash "discover_only" params)
                            :test test
                            :tests tests))))
        (multiple-value-bind (result status thread-leaked)
            (call-with-test-run-deadline #'do-run effective-timeout)
          (let* ((raw (ecase status
                        (:ok result)
                        (:timeout
                         (make-timeout-result result :thread-leaked
                                              (and thread-leaked (not observations))))
                        (:error (error result))))
                 (report (build-run-tests-response raw :retain-objects (not observations))))
            (if observations
                ;; Publish only after the load has stopped writing. A test
                ;; still running at the deadline cannot change the snapshot.
                (attach-saved-report
                 report (when (or (not thread-leaked) (sb-thread:try-semaphore load-done))
                          observations))
                report)))))))

(defun %handle-test-image (params)
  "Take a short, read-only snapshot for a separate worker's saved-source run."
  (handler-case
      (sb-ext:with-timeout 3
        (let ((*asdf-load-lock-timeout* 1))
          (with-asdf-load-lock (test-image (gethash "system" params)))))
    (sb-ext:timeout () (unavailable-drift "The live inventory timed out."))
    (error () (unavailable-drift "The live inventory could not be read."))))

;;; ---------------------------------------------------------------------------
;;; worker/code-find
;;; ---------------------------------------------------------------------------

(defun %handle-code-find (params)
  "Find symbol definition.  Returns the same structure as define-tool
\"code-find\", or an isError payload when the symbol is not found."
  (let ((symbol (gethash "symbol" params))
        (package (gethash "package" params)))
    (unless symbol
      (error "symbol is required"))
    (handler-case
        (multiple-value-bind (path line on-disk stale)
            (code-find-definition symbol :package package)
          (build-code-find-response symbol path line on-disk stale))
      ((or symbol-package-missing arg-validation-error) (condition)
        (build-tool-refusal-response condition)))))

;;; ---------------------------------------------------------------------------
;;; worker/code-describe
;;; ---------------------------------------------------------------------------

(defun %handle-code-describe (params)
  "Describe a symbol.  Returns the same structure as define-tool
\"code-describe\", or an isError payload when the symbol is bound as nothing
it can describe."
  (let ((symbol (gethash "symbol" params))
        (package (gethash "package" params)))
    (unless symbol
      (error "symbol is required"))
    (handler-case
        (multiple-value-bind (name type arglist doc path line stale)
            (code-describe-symbol symbol :package package)
          (build-code-describe-response
           name type arglist doc path line
           :method-count (generic-function-method-count symbol :package package)
           :stale stale))
      (symbol-not-describable (condition)
        (build-code-describe-not-found-response
         (symbol-not-describable-name condition)))
      ((or symbol-package-missing arg-validation-error) (condition)
        (build-tool-refusal-response condition)))))

;;; ---------------------------------------------------------------------------
;;; worker/code-find-references
;;; ---------------------------------------------------------------------------

(defun %handle-code-find-references (params)
  "Find symbol references.

PARAMS carries the parent's source scan under \"scan\"; this handler resolves
its sites against the symbols loaded in this image and merges them with xref.

A null \"limit\", which the parent sends, keeps every reference and returns
the report alone, without content text: the parent places the references the
scan could not see (it can parse source; this image cannot), cuts the list and
only then renders the text, so rendering every reference here would be thrown
away.  With a limit, the answer is the same structure as define-tool
\"code-find-references\"."
  (let ((symbol (gethash "symbol" params))
        (package (gethash "package" params))
        (project-only (%bool-default params "project_only" t))
        (limit (multiple-value-bind (limit presentp) (gethash "limit" params)
                 (if presentp limit 50)))
        (scan (gethash "scan" params)))
    (unless symbol
      (error "symbol is required"))
    (let ((report (code-find-references-report symbol
                                               :package package
                                               :project-only project-only
                                               :limit limit
                                               :scan scan)))
      (if limit
          (build-code-find-references-response report)
          report))))

(defun %handle-clos-describe (params)
  "Describe a class or generic function.  Returns the clos-describe report
without content text: the parent annotates it from the source files, which
this image cannot parse, and renders the text."
  (let ((symbol (gethash "symbol" params))
        (package (gethash "package" params))
        (limit (or (gethash "limit" params) 50)))
    (unless symbol
      (error "symbol is required"))
    (clos-describe-report symbol :package package :limit limit)))

(defun %handle-clos-verify-source (params)
  "Resolve and judge the parent's clos-describe source signatures against
their identities.  Returns WORKER/CLOS-VERIFY-SOURCE's payload: {results:
[...]} (CL-MCP/SRC/CLOS-VERIFY-CORE:VERIFY-ENTRIES), which the parent uses
to decide, per report entry, whether its source_signature candidates
matched, mismatched, or could not be verified (spec 3.1-3.4)."
  (let ((entries (gethash "entries" params)))
    (unless entries
      (error "entries is required"))
    (verify-entries entries)))

;;; ---------------------------------------------------------------------------
;;; worker/inspect-object
;;; ---------------------------------------------------------------------------

(defun %handle-inspect-object (params)
  "Inspect a registered object by ID.  Returns the same structure as
define-tool \"inspect-object\"."
  (let ((object-id (gethash "id" params))
        (max-depth (gethash "max_depth" params))
        (max-elements (gethash "max_elements" params)))
    (unless object-id
      (error "id is required"))
    (let ((inspection-result (inspect-object-by-id object-id
                                                   :max-depth (or max-depth 1)
                                                   :max-elements (or max-elements 50)
                                                   :offset (or (gethash "offset" params) 0))))
      (build-inspect-response inspection-result))))

;;; ---------------------------------------------------------------------------
;;; worker/macroexpand
;;; ---------------------------------------------------------------------------

(defun %handle-file-macroexpand (params)
  "Locate and expand a file form using this worker's packages and readtables."
  (flet ((failure (code message)
           (make-ht "file_error" (make-ht "code" code "message" message))))
    (handler-case
        (let* ((root (gethash "project_root" params))
               ;; Authorize the path against the root captured by the request.
               ;; A concurrent change may still be syncing the worker's root.
               (*project-root* (when root (uiop:parse-unix-namestring root :ensure-directory t)))
               (*default-pathname-defaults* (or *project-root* *default-pathname-defaults*)))
          (lisp-macroexpand :path (gethash "path" params)
                            :form-type (gethash "form_type" params)
                            :form-name (gethash "form_name" params)
                            :sub-form (gethash "sub_form" params)
                            :package (gethash "package" params)
                            :level (gethash "level" params)
                            :readtable (gethash "readtable" params)
                            :print-level (gethash "print_level" params)
                            :print-length (gethash "print_length" params)
                            :max-output-length (gethash "max_output_length" params)))
      (arg-validation-error (e)
        (failure -32602 (validation-message e)))
      (file-unparseable-error (e)
        (let ((missing (file-unparseable-unavailable-readtable e)))
          (failure -32602
                   (sanitize-for-json
                    (if missing
                        (format nil "Cannot parse ~A: readtable ~A is unavailable in this worker. ~
Load the system that registers it with load-system and retry."
                                (file-unparseable-path e) missing)
                        (princ-to-string e))))))
      (error (e)
        (failure -32603 (sanitize-for-json (sanitize-error-message e)))))))

(defun %handle-macroexpand (params)
  "Expand an addressed file form or a vector of source snippets."
  (when (gethash "path" params)
    (return-from %handle-macroexpand (%handle-file-macroexpand params)))
  (let ((forms (gethash "forms" params))
        (package (gethash "package" params))
        (level (or (gethash "level" params) "once"))
        (readtable (gethash "readtable" params))
        (note (gethash "note" params))
        (sub-form (gethash "sub_form" params)))
    (unless (and forms (plusp (length forms)))
      (error "forms is required"))
    (let ((entries (map 'list
                        (lambda (form)
                          (cons (gethash "label" form) (gethash "source" form)))
                        forms)))
      (expand-and-build-response
       entries
       :package package
       :level level
       :readtable readtable
       :print-level (gethash "print_level" params)
       :print-length (gethash "print_length" params)
       :max-output-length (gethash "max_output_length" params)
       :note note
       :sub-form-p (and sub-form t)))))

;;; ---------------------------------------------------------------------------
;;; worker/set-project-root
;;; ---------------------------------------------------------------------------

(defun %handle-set-project-root (params)
  "Set the worker's project root directory and change the working
directory.  Resolves symlinks via TRUENAME for canonical paths.
Returns a success payload."
  (let ((path (gethash "path" params)))
    (unless path
      (error "path is required"))
    ;; The parent sends a native namestring. Parse it as a POSIX path to
    ;; keep brackets in the directory name literal.
    (let ((dir-path (uiop:parse-unix-namestring path :ensure-directory t)))
      (unless (uiop/filesystem:directory-exists-p dir-path)
        (error "Directory does not exist: ~A" path))
      ;; The parent checks client roots before forwarding them. It also
      ;; sends this worker its startup root again before a per-worker hook.
      ;; That root can be HOME in a container. Accept the configured
      ;; directory itself, without making other broad roots selectable.
      (let ((resolved (truename dir-path)))
        (when (broad-root-p dir-path)
          (let ((configured (uiop:getenvp "MCP_PROJECT_ROOT")))
            (unless (and configured
                         (equal resolved
                                (uiop:truename*
                                 (uiop:parse-unix-namestring configured :ensure-directory t))))
              (error "Refusing to set project root to ~A -- too broad"
                     (native-path-namestring dir-path)))))
        (setf dir-path resolved))
      (setf *project-root* dir-path)
      (uiop/os:chdir dir-path)
      ;; Give the new root's systems precedence over same-named systems in
      ;; the inherited ASDF registry.
      (register-project-root-source-registry dir-path)
      (isolate-project-fasls dir-path)
      (log-event :info "worker.project-root.set"
                 "path" (native-path-namestring dir-path))
      (make-ht "content" (text-content
                          (format nil "Project root set to ~A"
                                  (native-path-namestring dir-path)))
               "path" (native-path-namestring dir-path)))))

;;; ---------------------------------------------------------------------------
;;; Public API
;;; ---------------------------------------------------------------------------

(defun %with-project-fasls-isolated (handler)
  "Return HANDLER behind a call to ENSURE-PROJECT-FASLS-ISOLATED, so whatever a
request compiles goes to this worker's own FASL cache even after an earlier
request cleared ASDF's configuration (issue #317).  Outside a worker process the
call does nothing."
  (lambda (params)
    (ensure-project-fasls-isolated)
    (funcall handler params)))

(defvar *extension-handlers* (make-hash-table :test 'equal :synchronized t)
  "Method implementations installed by trusted worker extension systems.")

(defun register-worker-handler (method handler)
  "Install HANDLER for the declared worker METHOD in this Lisp image.
HANDLER accepts the request parameters and returns the worker result payload.
Loading a provider again replaces its previous handler."
  (check-type method string)
  (check-type handler function)
  (setf (gethash method *extension-handlers*) handler))

(defun %extension-setup-timeout (message budget leaked)
  (make-ht "status" "extension-setup-timeout" "execution_status" "not-executed"
           "timeout_seconds" (if (integerp budget) budget (float budget 1d0))
           "worker_reuse" (if leaked "unsafe" "safe") "thread_leaked" (json-bool leaked)
           "content" (text-content message)))

(defun %call-cold-extension (method system loaded-systems params)
  ;; Loading and then running must fit in the same RPC. In particular the init thread may
  ;; hold the ASDF lock longer than the proxy will wait for a short request.
  (let* ((provider-default (worker-method-default-timeout method system))
         (budget (or (coerce-timeout-seconds
                      (and (hash-table-p params) (gethash "timeout_seconds" params)))
                     ;; The proxy allows 300 seconds when the caller supplies no deadline.
                     (min 300 (or (coerce-timeout-seconds provider-default) 300))))
         (lock-budget (min *asdf-load-lock-timeout* (* budget 9/10)))
         (registry *extension-handlers*)
         (handler-started nil))
    (flet ((load-and-call ()
             ;; The thread doing ASDF work owns the mutex. Let its more informative
             ;; init/lock diagnosis win before the outer deadline, as for load-system.
             (let ((*extension-handlers* registry)
                   (*asdf-load-lock-timeout* lock-budget))
               (let ((handler (with-asdf-load-lock
                                (asdf:load-system system)
                                (or (gethash method registry)
                                    (error "Worker extension ~S did not register method ~S."
                                           system method)))))
                 (setf (gethash system loaded-systems) t
                       handler-started t)
                 (funcall handler params)))))
      (multiple-value-bind (result status leaked)
          (call-with-deadline-thread #'load-and-call budget
                                     :name "mcp-worker-extension" :share-budget t
                                     ;; Spec providers can describe work that never started.
                                     ;; This fits inside the proxy's 30-second transport margin.
                                     :response-grace (if provider-default 5 0))
        (ecase status
          (:ok (values-list result))
          (:error
           (if (and provider-default (not handler-started) (typep result 'transient-error))
               (%extension-setup-timeout (princ-to-string result) budget leaked)
               (error result)))
          (:timeout
           (when (and provider-default (not handler-started))
             (return-from %call-cold-extension
               (%extension-setup-timeout
                (format nil "Provider ~S did not finish loading in time to run ~S." system method)
                budget leaked)))
           (error "The first call to ~S exceeded its ~A second deadline ~A.~:[~; ~
                   Its thread could not be stopped.~]"
                  method budget
                  (cond (handler-started "during execution. The handler may have made changes")
                        (leaked "during provider loading")
                        (t "during provider loading. The handler did not run"))
                  leaked)))))))

(defun %extension-handler (method system loaded-systems)
  ;; Each server has one connection. Its methods share one load of each provider.
  ;; Look up the current handler on every call so a Lisp reload takes effect.
  (lambda (params)
    (let ((handler (and (gethash system loaded-systems)
                        (gethash method *extension-handlers*))))
      (if handler
          (funcall handler params)
          (%call-cold-extension method system loaded-systems params)))))

(defun %register-extension-methods (server)
  ;; The creating parent supplies the installed catalog, including providers
  ;; declared by its Lisp startup code. A standalone server uses its own catalog.
  (let* ((manifest (uiop:getenv "MCP_WORKER_METHOD_SYSTEMS"))
         (systems (if manifest
                      (hash-table-alist (decode-json-text manifest))
                      (worker-method-systems)))
         (loaded-systems (make-hash-table :test 'equal)))
    (loop for (method . system) in systems
          count (register-method server method
                                 (%with-project-fasls-isolated
                                  (%extension-handler method system loaded-systems))
                                 :replace nil))))

(defun register-all-handlers (server)
  "Install core handlers and entry points for the declared worker extensions on SERVER.
Log how many methods this call registered."
  (loop for (method . handler)
          in (list (cons "worker/eval" #'%handle-eval)
                   (cons "worker/load-system" #'%handle-load-system)
                   (cons "worker/run-tests" #'%handle-run-tests)
                   (cons "worker/test-image" #'%handle-test-image)
                   (cons "worker/code-find" #'%handle-code-find)
                   (cons "worker/code-describe" #'%handle-code-describe)
                   (cons "worker/code-find-references" #'%handle-code-find-references)
                   (cons "worker/clos-describe" #'%handle-clos-describe)
                   (cons "worker/clos-verify-source" #'%handle-clos-verify-source)
                   (cons "worker/inspect-object" #'%handle-inspect-object)
                   (cons "worker/macroexpand" #'%handle-macroexpand)
                   (cons "worker/set-project-root" #'%handle-set-project-root)
                   (cons "worker/init-start" #'handle-init-start)
                   (cons "worker/init-status" #'handle-init-status))
        count (register-method server method (%with-project-fasls-isolated handler))
          into registered
        finally (let ((extensions (%register-extension-methods server)))
                  (log-event :info "worker.handlers.registered"
                             "count" (+ registered extensions))))
  server)
