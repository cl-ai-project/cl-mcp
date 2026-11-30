;;;; Parent-side responses when a spec worker could not start its provider.

(defpackage #:cl-mcp/src/tools/spec-setup
  (:use #:cl)
  (:import-from #:cl-mcp/src/proxy #:*use-worker-pool* #:proxy-to-worker)
  (:import-from #:cl-mcp/src/tools/helpers #:result #:json-bool)
  (:import-from #:cl-mcp/src/spec-adapter-core #:%split-designator)
  (:import-from #:cl-mcp/src/spec-adapter-report #:%check-run-report #:%unstarted-check)
  (:import-from #:cl-mcp/src/tools/spec-response-builders #:build-spec-check-response)
  (:import-from #:cl-mcp/src/tools/spec-entry #:%positive-integer-arg #:%string-arg)
  (:import-from #:cl-mcp/src/tools/spec-setup-validation #:spec-argument-error-response)
  (:import-from #:cl-mcp/src/tools/spec-input #:%message)
  (:import-from #:cl-mcp/src/tools/spec-batch #:%unexecuted-item #:%batch-response)
  (:export #:dispatch-spec-call))

(in-package #:cl-mcp/src/tools/spec-setup)

(defun %requested-name (text package)
  ;; Preserve the request without looking up a symbol in the parent's packages.
  (multiple-value-bind (prefix name) (%split-designator text)
    (let ((context (or prefix (and package (plusp (length package)) package)
                       "COMMON-LISP-USER")))
      (list :name name :package context
            :qualified (if prefix text (format nil "~A::~A" context name))))))

(defun %unstarted-check-response (params message start budget leaked)
  (let* ((keys (remove-if-not (lambda (key) (%string-arg params (string-downcase key)))
                              '(:property :function :symbol)))
         (key (when (= 1 (length keys)) (first keys)))
         (requested (when key (%requested-name (%string-arg params (string-downcase key))
                                               (%string-arg params "package"))))
         (explicit (member key '(:function :property)))
         (kind (if (eq :function key) :contract :property))
         (rows (when explicit (list (%unstarted-check requested kind nil nil message))))
         (selection (list :mode (case key
                                  (:property "explicit") (:function "contract") (:symbol "about"))
                          :kind kind
                          :requested (when key (list key requested))
                          :selected (when explicit (list requested)) :count (length rows)
                          :source "the request" :coverage "The worker registry was not consulted."
                          :notes (list message)))
         (digest (%string-arg params "expect_definition_digest"))
         (report (%check-run-report rows selection kind (%string-arg params "profile") budget start
                                    digest '(:cl-spec-status :not-consulted) leaked nil)))
    (setf (getf report :status) :incomplete
          (getf report :verified) nil
          (getf report :message) message
          (getf report :detail) (gethash "detail" params)
          (getf report :around-function) (gethash "around_function" params)
          (getf report :reproduction-faithful) (if digest :unknown :not-checked))
    (pushnew :not-run (getf report :verification-gaps))
    (let ((response (build-spec-check-response report)))
      (setf (gethash "selection_complete" response) (json-bool nil))
      response)))

(defun %unstarted-batch (params message reuse)
  (let* ((combined (gethash "symbol" params))
         ;; Only the worker could resolve aliases or discover a symbol's properties.
         ;; Preserve distinct explicit requests even when their packages exist only there.
         (rows (unless combined
                 (loop for field in '("functions" "properties")
                       for kind in '(:contract :property)
                       append (loop for name in (remove-duplicates
                                                 (coerce (gethash field params) 'list)
                                                 :from-end t :test #'equal)
                                    collect (%unexecuted-item (cons kind name) "not-run"
                                                              message))))))
    (%batch-response rows :status (if combined "timeout" "incomplete")
                     :selection-complete nil :reuse reuse :message message)))

(defun %setup-timeout-response (method params marker start read-builder)
  (let* ((message (gethash "text" (aref (gethash "content" marker) 0)))
         (reuse (gethash "worker_reuse" marker))
         (response
           (or (spec-argument-error-response method params)
               (cond
                 (read-builder
                  (funcall read-builder (list :status :timeout :message message
                                              :environment '(:cl-spec-status :not-consulted))))
                 ((equal method "worker/spec-check")
                  (%unstarted-check-response params message start (gethash "timeout_seconds" marker)
                                             (equal reuse "unsafe")))
                 ((equal method "worker/spec-check-batch")
                  (%unstarted-batch params message reuse))
                 (t (%message :timeout message
                              :input-kind (if (nth-value 1 (gethash "recipe" params))
                                              "recipe" "arguments")))))))
    ;; Only the worker can observe its Lisp implementation, loaded systems and backend.
    (let ((environment (gethash "environment" response)))
      (when environment
        (setf (gethash "cl_spec_loaded" environment) nil
              (gethash "backend_available" environment) nil
              (gethash "lisp" environment) nil)))
    (setf (gethash "worker_reuse" response) reuse
          (gethash "thread_leaked" response) (gethash "thread_leaked" marker)
          (gethash "execution_status" response) "not-executed")
    response))

(defun dispatch-spec-call (id method params handler &optional read-builder)
  "Run the spec HANDLER inline or forward METHOD to the worker that owns the registry.
READ-BUILDER identifies read operations whose timeouts require positive whole seconds."
  (result id
          (if (or (not *use-worker-pool*)
                  (and read-builder
                       (nth-value 1 (%positive-integer-arg params "timeout_seconds" nil))))
              ;; The normal read handler validates the arguments before consulting cl-spec.
              (funcall handler params)
              (let ((start (get-internal-real-time))
                    (answer (proxy-to-worker id method params :preserve-json-types t)))
                (if (and (equal "extension-setup-timeout" (gethash "status" answer))
                         (equal "not-executed" (gethash "execution_status" answer)))
                    (%setup-timeout-response method params answer start read-builder)
                    answer)))))
