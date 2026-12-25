;;;; src/test-runner/clean.lisp
;;;; Parent side of run-tests(clean=true). Never bind the verifier to a session.

(defpackage #:cl-mcp/src/test-runner/clean
  (:use #:cl)
  (:import-from #:cl-mcp/src/pool #:find-session-worker #:call-with-verification-worker)
  (:import-from #:cl-mcp/src/proxy
                #:*use-worker-pool* #:*worker-generation-check*
                #:%effective-rpc-timeout #:%clamp-timeout-param #:%proxy-error-result)
  (:import-from #:bordeaux-threads #:with-lock-held)
  (:import-from #:cl-mcp/src/state #:*current-session-id* #:*transport-session-id*
                #:repl-sessions #:repl-sessions-lock #:verification-request)
  (:import-from #:cl-mcp/src/request-lifecycle
                #:register-request #:unregister-request #:cancellation-requested-p
                #:note-request-phase #:note-request-worker #:begin-send #:note-response
                #:request-outcome)
  (:import-from #:cl-mcp/src/test-runner/image #:test-image #:unavailable-drift)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:import-from #:cl-mcp/src/utils/sanitize #:sanitize-error-message #:encode-json-line)
  (:import-from #:cl-mcp/src/worker-client
                #:spawn-worker #:worker-rpc #:kill-worker #:rpc-not-sent
                #:+max-json-line-bytes+)
  (:export #:run-clean-tests))

(in-package #:cl-mcp/src/test-runner/clean)

(declaim (optimize (safety 3) (debug 2)))

;; A standby can already have run an init hook. Start a new, unbound
;; worker instead, with at most one extra process across all clients.
(defvar *verification-lock* (sb-thread:make-mutex :name "saved source verification"))

(defun %snapshot (worker system)
  ;; The session worker never runs the tests. In particular, cancelling the
  ;; request must never signal it, even while collecting comparison data.
  (handler-case
      (cond ((not *use-worker-pool*) (test-image system :inline t))
            (worker
             (worker-rpc worker "worker/test-image" (make-ht "system" system)
                         :lock-timeout 0.1 :timeout 30))
            (t (unavailable-drift "No session worker was running.")))
    (rpc-not-sent () (unavailable-drift "The session worker is busy."))
    (error () (unavailable-drift "Could not read the session image."))))

(defun %call-with-worker (function)
  (if *use-worker-pool*
      (call-with-verification-worker function)
      (let ((worker nil))
        (unwind-protect
             (progn (setf worker (spawn-worker)) (funcall function worker))
          (when worker (kill-worker worker))))))

(defun %verify (request params)
  (let ((live (and *use-worker-pool* (find-session-worker *current-session-id*))))
    (when (and live *worker-generation-check* (not (funcall *worker-generation-check* live)))
      (return-from %verify
        (%proxy-error-result "Worker generation changed." :not-executed)))
    (note-request-phase request :acquiring)
    (let ((image (%snapshot live (gethash "system" params))))
      ;; Comparison is optional. Never sacrifice the test run for a large image.
      (setf (gethash "clean" params) t
            (gethash "image" params)
            (if (> (length (encode-json-line image)) (floor +max-json-line-bytes+ 4))
                (unavailable-drift "The live inventory is too large.")
                image)))
    (when (cancellation-requested-p request)
      (return-from %verify (%proxy-error-result "Verification cancelled." :not-executed)))
    (%call-with-worker
     (lambda (child)
       (note-request-worker request child)
       (worker-rpc child "worker/run-tests" params
                   :timeout (%effective-rpc-timeout (%clamp-timeout-param params))
                   :before-send (lambda () (begin-send request))
                   :after-receive (lambda () (note-response request))
                   :preserve-json-types t)))))

(defun run-clean-tests (state id params)
  "Run PARAMS in a disposable worker with its own cache, preserving the session image."
  (or (sb-thread:with-mutex (*verification-lock* :wait-p nil)
        ;; Deleting a session closes admission under this same lock. The
        ;; session owns this exact record even if the client reuses the ID.
        (let ((request
                (with-lock-held ((repl-sessions-lock state))
                  (when (repl-sessions state)
                    (setf (verification-request state)
                          (register-request (or *transport-session-id* *current-session-id*)
                                            id))))))
          (unless request
            (return-from run-clean-tests
              (%proxy-error-result "The session has closed." :not-executed)))
          (unwind-protect
               (handler-case (%verify request params)
                 (error (e)
                   (%proxy-error-result
                    (if (cancellation-requested-p request)
                        "Verification cancelled."
                        (format nil "Saved-source check failed: ~A" (sanitize-error-message e)))
                    (request-outcome request))))
            (with-lock-held ((repl-sessions-lock state))
              (setf (verification-request state) nil))
            (unregister-request request))))
      (%proxy-error-result "Another saved-source check is running." :not-executed)))
