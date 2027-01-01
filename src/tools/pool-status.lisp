;;;; src/tools/pool-status.lisp
;;;;
;;;; MCP tool for worker pool diagnostics.

(defpackage #:cl-mcp/src/tools/pool-status
  (:use #:cl)
  (:import-from #:cl-mcp/src/tools/define-tool
                #:define-tool)
  (:import-from #:cl-mcp/src/tools/helpers
                #:text-content #:result #:json-bool)
  (:import-from #:cl-mcp/src/pool
                #:pool-status-info)
  (:export #:pool-status))

(in-package #:cl-mcp/src/tools/pool-status)

(define-tool "pool-status"
  :description "Return worker pool diagnostic information including per-worker
details and pool-level summary.  No arguments required.
Returns pool_running, total_workers, standby_count, bound_count,
max_pool_size, warmup_target, init_owner_session, init_owner_worker,
init_disabled and init_failures (the worker init hook), and a workers array
(empty, with the counts at 0, while the pool is not running).
init_owner_session uses the same abbreviated session id as the workers array.

Each entry in the workers array is an object with keys:
id (integer), session (string or null; a longer id is cut to its first 8
characters plus \"...\"), tcp_port (integer), pid (integer), state (the
worker's state in lower case: normally \"bound\" or \"standby\". A disposable
\"verifying\" worker and a crashed worker not yet reaped show their own states
and count towards bound_count),
leaked_threads (integer): threads a deadline could not stop, as of that
worker's last answer. Bound workers include idle_seconds since the last
RPC response (zero during an exchange). With per-worker initialization,
init=initializing means the hook is in progress. Pending calls proceed
automatically at init=ready. Retry a call only if its setup wait expired
with execution_status=not-executed.
In JSON, check for both state=bound and init_state=running. A crashed
worker can retain its last init_state (initializing, running or failed).
On failure, check last_init_error. A non-zero leaked_threads count means a
run exceeded its timeout and could not be interrupted. The worker retires
before the next request if a thread is still running, resetting the session."
  :args ()
  :body
  (let ((info (pool-status-info)))
    (setf (gethash "content" info)
          (text-content
           (with-output-to-string (s)
             (format s "Pool: ~D workers (~D bound, ~D standby)~@[ [stopped]~]"
                     (gethash "total_workers" info)
                     (gethash "bound_count" info)
                     (gethash "standby_count" info)
                     (not (gethash "pool_running" info)))
             (format s "~&Max pool size: ~A, Warmup target: ~A"
                     (gethash "max_pool_size" info)
                     (gethash "warmup_target" info))
             (when (or (gethash "init_owner_session" info)
                       (gethash "init_disabled" info)
                       (plusp (or (gethash "init_failures" info) 0)))
               (format s "~&Init hook: owner=~A~@[ (worker #~A)~] disabled=~A failures=~A"
                       (or (gethash "init_owner_session" info) "none")
                       (gethash "init_owner_worker" info)
                       (if (gethash "init_disabled" info) "true" "false")
                       (gethash "init_failures" info)))
             (let ((workers (gethash "workers" info)))
               (when (and workers (plusp (length workers)))
                 (format s "~&~%Workers:")
                 (loop for w across workers
                       do (format s "~&  #~A [~A] pid=~A port=~A~@[ session=~A~]~
                                     ~[~:;~:* leaked_threads=~D as of its last ~
                                     answer; if still running it retires on ~
                                     its next request~]"
                                  (gethash "id" w)
                                  (gethash "state" w)
                                  (gethash "pid" w)
                                  (gethash "tcp_port" w)
                                  (gethash "session" w)
                                  (or (gethash "leaked_threads" w) 0))
                          (when (gethash "idle_seconds" w)
                            (format s " idle_seconds=~D" (gethash "idle_seconds" w)))
                          (let ((init (gethash "init_state" w)))
                            ;; Keep failure diagnostics after a crash, but never
                            ;; suggest the worker is ready or will become ready.
                            (when (and init (or (equal init "failed")
                                                (equal "bound" (gethash "state" w))))
                              (format s " init=~A~@[ (~A)~]"
                                      (if (equal init "running") "ready" init)
                                      (gethash "last_init_error" w))))))))))
    ;; Keep the native flags until the text above has tested them.
    (dolist (key '("pool_running" "init_disabled"))
      (setf (gethash key info) (json-bool (gethash key info))))
    (result id info)))
