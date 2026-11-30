;;;; src/tools/spec-entry.lisp
;;;;
;;;; One place where a request becomes a response: resolve the cl-spec API,
;;;; build the report, project it into a hash-table.
;;;;
;;;; Separate from SRC/TOOLS/SPEC-TOOLS.LISP because the worker handlers need
;;;; the same three steps and must not drag the proxy and the tool registry
;;;; into the worker image to get them.

(defpackage #:cl-mcp/src/tools/spec-entry
  (:use #:cl)
  (:import-from #:cl-mcp/src/spec-adapter-core
                #:resolve-cl-spec-api #:resolve-symbol-designator)
  (:import-from #:cl-mcp/src/spec-adapter-report
                #:%list-argument-error #:%describe-argument-error
                #:list-report
                #:symbol-report
                #:describe-report
                #:check-report #:%target-argument-error #:*default-check-timeout-seconds*)
  (:import-from #:cl-mcp/src/tools/spec-response-builders
                #:build-spec-list-response
                #:build-spec-symbol-response
                #:build-spec-describe-response
                #:build-spec-check-response)
  (:import-from #:cl-mcp/src/spec-execution
                #:resolve-check-wrapper #:call-with-check-deadline #:check-wrapper-message)
  (:import-from #:cl-mcp/src/tools/helpers #:json-bool)
  (:import-from #:cl-mcp/src/utils/deadline
                #:call-with-deadline-thread #:remaining-deadline-seconds)
  (:import-from #:cl-mcp/src/utils/request-debugger-boundary
                #:request-debugger-escape-error-p
                #:request-debugger-escape-error-display-text)
  (:export #:spec-read-argument-response #:mark-spec-operation-unstarted
           #:spec-list-response
           #:spec-symbol-response
           #:spec-describe-response
           #:spec-check-response
           #:parse-seed-string
           #:*default-introspection-timeout-seconds*))

(in-package #:cl-mcp/src/tools/spec-entry)

(defun parse-seed-string (text)
  "Return (values SEED NIL) for a decimal seed TEXT, or (values NIL MESSAGE).

A seed arrives as text and never as a JSON number.  cl-spec draws seeds below
2 to the 62nd, and a JSON number that large has already lost digits by the
time it reaches here -- accepting one would mean accepting a seed that cannot
reproduce anything and reporting it as if it could.

PARSE-INTEGER rather than the reader: this is a tool argument from outside the
image, and nothing about a seed calls for reader macros."
  (cond
    ((null text) (values nil nil))
    ((not (stringp text))
     (values nil "seed must be a string of decimal digits. Use {\"seed\":\"42\"}."))
    ((zerop (length text))
     (values nil "seed must not be empty"))
    ((notevery #'digit-char-p text)
     (values nil (format nil "seed must be decimal digits only, got ~S. A ~
cl-spec seed can exceed what JSON holds exactly as a number, so it travels as ~
text." text)))
    (t (handler-case (values (parse-integer text) nil)
         (error () (values nil (format nil "seed ~S is not an integer" text)))))))

(defun %string-arg (params name)
  "Return the string argument NAME from PARAMS, or NIL when absent or empty."
  (let ((value (and params (gethash name params))))
    (when (and (stringp value) (plusp (length value))) value)))

(defun %positive-integer-arg (params name default)
  "Return (values N NIL) for a positive integer argument, or (values NIL MESSAGE).

An absent argument takes DEFAULT.  Validated here rather than left to the
consumer: a negative character budget reached SUBSEQ as an end index and
signalled a type error, which the layer above then reported as \"this name is
not registered\"."
  (let ((value (and params (gethash name params))))
    (cond
      ((null value) (values default nil))
      ((and (integerp value) (plusp value)) (values value nil))
      (t (values nil (format nil "~A must be a positive integer, got ~S"
                             name value))))))

(defvar *maximum-trials* 1000000
  "Largest trial count spec-check will pass to a contract run.

A ceiling, not a bound on the work.  The run happens on a deadline thread that
cannot always be stopped, so a budget outliving its timeout keeps calling the
target inside the worker this session's repl-eval and load-system share; this
caps how many calls that can be, and a million calls of an arbitrary function
is still unbounded wall-clock time.  What would actually bound it is a
cooperative deadline the run checks, or retiring a worker on a leaked thread
-- which WORKER-REUSE already reports and nothing acts on -- and both are at a
layer below this argument.  Recorded rather than implied, because a number
that lets the bad case through is worth having only if nobody reads it as a
guarantee.")

(defun %bounded-integer-arg (params name maximum)
  "Read a positive integer and enforce its upper bound when MAXIMUM is non-NIL."
  (multiple-value-bind (value message) (%positive-integer-arg params name nil)
    (cond
      (message (values nil message))
      ((and value maximum (> value maximum))
       (values nil (format nil "~A must be at most ~:D; a larger budget can ~
outlive its timeout and go on calling the function in this worker"
                           name maximum)))
      (t (values value nil)))))

(defun %argument-error-response (message builder)
  "Return BUILDER's response for an argument MESSAGE, before cl-spec is asked."
  (funcall builder
           (list :status :invalid-arguments :verified nil :message message
                 :environment (%environment-stub))))

(defun %environment-stub ()
  "Return the environment plist for an answer given before cl-spec was asked.

An argument that is wrong is wrong whatever cl-spec is doing, and resolving
the API only to report a bad seed would put a version and a backend name on a
response that never looked at either."
  (list :cl-spec-loaded nil
        :cl-spec-status :not-consulted
        :lisp (format nil "~A ~A"
                      (lisp-implementation-type)
                      (lisp-implementation-version))))

(defun %malformed-designator-response (name builder)
  (let ((reason (nth-value 1 (resolve-symbol-designator name :syntax-only t))))
    (when reason
      (funcall builder (list :status :unresolved-symbol :input name :reason reason
                             :environment (%environment-stub))))))

(defun %read-error-response (params builder &key integer-key options-error target-key)
  (let ((message
          (or (when integer-key (nth-value 1 (%positive-integer-arg params integer-key nil)))
              (nth-value 1 (%positive-integer-arg params "timeout_seconds" nil))
              (when options-error (funcall options-error)))))
    (cond (message (%argument-error-response message builder))
          (target-key (%malformed-designator-response (gethash target-key params) builder)))))

(defun spec-read-argument-response (method params)
  "Return the diagnostic for a read request whose arguments are invalid on their own."
  (cond
    ((equal method "worker/spec-list")
     (%read-error-response
      params #'build-spec-list-response :integer-key "limit"
      :options-error (lambda ()
                       (%list-argument-error (or (%string-arg params "kind") "both")
                                             (%string-arg params "package")
                                             (or (gethash "package_mode" params) "home")
                                             (or (gethash "detail" params) "full")))))
    ((equal method "worker/spec-symbol")
     (%read-error-response params #'build-spec-symbol-response :target-key "symbol"))
    ((equal method "worker/spec-describe")
     (%read-error-response
      params #'build-spec-describe-response :integer-key "max_chars" :target-key "name"
      :options-error (lambda ()
                       (%describe-argument-error (gethash "kind" params)
                                                 (or (gethash "detail" params) "full")
                                                 (gethash "case" params)))))))

(defun mark-spec-operation-unstarted (response reuse thread-leaked &key in-worker)
  "Mark RESPONSE with the observed REUSE and JSON boolean THREAD-LEAKED.
IN-WORKER means the Lisp implementation in RESPONSE belongs to the current worker."
  (let ((environment (gethash "environment" response)))
    (when environment
      (setf (gethash "cl_spec_loaded" environment) nil
            (gethash "backend_available" environment) nil)
      (unless in-worker (setf (gethash "lisp" environment) nil))))
  (setf (gethash "worker_reuse" response) reuse
        (gethash "thread_leaked" response) thread-leaked
        (gethash "execution_status" response) "not-executed")
  response)

(defvar *default-introspection-timeout-seconds* 30
  "Budget for spec-symbol and spec-describe when the caller names none.

They read rather than run, but reading is not free: a listing digests every
property registered about a symbol, and a digest walks that property's whole
transitive spec closure and prints it.  Without a deadline a large registry
could hold the worker past the proxy's own ceiling, and a proxy timeout is not
a timeout report -- it kills the worker and resets the session's Lisp state.")

(defun %within-deadline (params builder thunk &optional method)
  "Run THUNK under the request's deadline and build its answer.

CALL-WITH-DEADLINE-THREAD answers :OK, :TIMEOUT or :ERROR, and the three are
kept apart here.  Folding :ERROR into the timeout report told a caller its
registry was too large to read when what actually happened was a bug in this
adapter -- the same mislabelling DESCRIBE-REPORT's blanket handler used to
make, in a second place."
  (multiple-value-bind (seconds message)
      (%positive-integer-arg params "timeout_seconds"
                             *default-introspection-timeout-seconds*)
    (if message
        (%argument-error-response message builder)
        (multiple-value-bind (value status leaked unstarted)
            (call-with-deadline-thread thunk seconds :name "mcp-spec-read")
          (when (and unstarted method)
            (let ((response
                    (or (spec-read-argument-response method params)
                        (funcall builder
                                 (list :status :timeout
                                       :message "The registry read did not start before its cutoff."
                                       :environment (%environment-stub))))))
              (return-from %within-deadline
                (mark-spec-operation-unstarted response (if leaked "unsafe" "safe")
                                               (json-bool leaked) :in-worker t))))
          (ecase status
            (:ok (first value))
            (:timeout
             (funcall builder
                      (list :status :timeout
                            :verified nil
                            :message
                            (format nil "reading the registry exceeded its ~
~A second deadline~:[ and its thread was stopped~; and its thread could not be ~
stopped, so this worker should be replaced~]. Nothing was read; raise ~
timeout_seconds or narrow the request."
                                    seconds leaked)
                            :environment (%environment-stub))))
            (:error
             (funcall builder
                      (list :status :internal-error
                            :verified nil
                            :message
                            (format nil "reading the registry failed in ~
cl-mcp: ~A"
                                    (if (request-debugger-escape-error-p value)
                                        (request-debugger-escape-error-display-text value)
                                        value))
                            :environment (%environment-stub)))))))))

(defun spec-list-response (params)
  "Return the spec-list response hash-table for PARAMS."
  (multiple-value-bind (limit message)
      (%positive-integer-arg params "limit" 200)
    (if message
        (%argument-error-response message #'build-spec-list-response)
        (%within-deadline
         params #'build-spec-list-response
         (lambda ()
           (multiple-value-bind (api status) (resolve-cl-spec-api)
             (build-spec-list-response
              (list-report api status
                           :kind (or (%string-arg params "kind") "both")
                           :package (%string-arg params "package")
                           :package-mode (or (gethash "package_mode" params) "home")
                           :detail (or (gethash "detail" params) "full")
                           :tag (%string-arg params "tag")
                           :limit limit))))
         "worker/spec-list"))))

(defun spec-symbol-response (params)
  "Return the spec-symbol response hash-table for PARAMS."
  (%within-deadline
   params #'build-spec-symbol-response
   (lambda ()
     (multiple-value-bind (api status) (resolve-cl-spec-api)
       (build-spec-symbol-response
        (symbol-report api status (gethash "symbol" params)
                       :package (%string-arg params "package")
                       :include-runtime (multiple-value-bind (value present)
                                            (gethash "include_runtime" params)
                                          (if present value t))))))
   "worker/spec-symbol"))

(defun spec-describe-response (params)
  "Return the spec-describe response hash-table for PARAMS."
  (multiple-value-bind (max-chars message)
      (%positive-integer-arg params "max_chars" 8000)
    (if message
        (%argument-error-response message #'build-spec-describe-response)
        (%within-deadline
         params #'build-spec-describe-response
         (lambda ()
           (multiple-value-bind (api status) (resolve-cl-spec-api)
             (build-spec-describe-response
              (describe-report api status
                               (gethash "kind" params)
                               (gethash "name" params)
                               :package (%string-arg params "package")
                               :detail (or (gethash "detail" params) "full")
                               :case (gethash "case" params)
                               :max-chars max-chars))))
         "worker/spec-describe"))))

(defun %wrapped-check-response (wrapper seconds thunk recover)
  "Run THUNK in WRAPPER's environment and report a wrapper-level error or timeout."
  (multiple-value-bind (value status leaked unstarted)
      (call-with-check-deadline thunk seconds :wrapper wrapper :name "mcp-spec-check-around")
    (when unstarted
      ;; Let the provider report the selected work under its exhausted budget.
      (return-from %wrapped-check-response (funcall thunk)))
    (when (eq status :timeout)
      (let ((partial (funcall recover leaked)))
        (when partial (return-from %wrapped-check-response partial))))
    (if (eq status :ok)
        (first value)
        (let* ((timeoutp (eq status :timeout))
               (reuse (if leaked "unsafe" "unknown"))
               (message (if timeoutp
                            (format nil "around_function or its checks exceeded ~A seconds. ~
worker_reuse: ~A." seconds reuse)
                            (check-wrapper-message value)))
               (result (build-spec-check-response
                        (list :status (if timeoutp :timeout :internal-error)
                              :verified nil :message message
                              :environment (%environment-stub)))))
          (setf (gethash "worker_reuse" result) reuse
                (gethash "thread_leaked" result) (json-bool leaked))
          result))))

(defun spec-check-response (params &key validate-only)
  "Return the spec-check response for PARAMS, including an optional project wrapper.
With VALIDATE-ONLY, return only an error that can be established without the worker."
  (multiple-value-bind (seed seed-error) (parse-seed-string (gethash "seed" params))
    (multiple-value-bind (max-value-chars chars-error)
        (%positive-integer-arg params "max_value_chars" 2000)
      (multiple-value-bind (trials trials-error)
          (%bounded-integer-arg params "trials" (unless validate-only *maximum-trials*))
        (multiple-value-bind (wrapper wrapper-error)
            (resolve-check-wrapper (gethash "around_function" params) :syntax-only validate-only)
          (let* ((detail (or (gethash "detail" params) "full"))
                 (seconds (or (gethash "timeout_seconds" params) *default-check-timeout-seconds*))
                 (message (or seed-error chars-error trials-error wrapper-error
                              (unless (member detail '("full" "summary") :test #'equal)
                                "detail must be full or summary")
                              (unless (realp seconds) "timeout_seconds must be a real number"))))
            (when message
              (return-from spec-check-response
                (%argument-error-response message #'build-spec-check-response)))
            (when validate-only
              (let* ((property (%string-arg params "property"))
                     (symbol (%string-arg params "symbol"))
                     (function (%string-arg params "function"))
                     (problem (%target-argument-error property symbol function trials
                                                      (%string-arg params "profile"))))
                (return-from spec-check-response
                  (if problem
                      (build-spec-check-response
                       (list* :detail detail :around-function (gethash "around_function" params)
                              :environment (%environment-stub) problem))
                      (%malformed-designator-response (or property symbol function)
                                                     #'build-spec-check-response)))))
            (let ((wrapped (and wrapper (plusp (remaining-deadline-seconds seconds))))
                  (checkpoint nil))
              (labels ((render (report)
                         (build-spec-check-response
                          (list* :detail detail :around-function (gethash "around_function" params)
                                 report)))
                       (answer ()
                         (multiple-value-bind (api status) (resolve-cl-spec-api)
                           (render
                            (check-report
                             api status :property (%string-arg params "property")
                             :symbol (%string-arg params "symbol")
                             :function (%string-arg params "function")
                             :trials trials :package (%string-arg params "package")
                             :profile (%string-arg params "profile") :seed seed
                             :expect-definition-digest (%string-arg params "expect_definition_digest")
                             :timeout-seconds seconds :max-value-chars max-value-chars
                             :checkpoint (when wrapped
                                           (lambda (recover) (setf checkpoint recover))))))))
                (if wrapped
                    (%wrapped-check-response
                     wrapper seconds #'answer
                     (lambda (leaked)
                       (when checkpoint (render (funcall checkpoint leaked)))))
                    (answer))))))))))
