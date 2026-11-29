;;;; tests/pool-startup-latency-test.lisp
;;;;
;;;; Characterization tests for the cost of bringing the worker pool
;;;; online from a cold start.
;;;;
;;;; initialize-pool spawns *worker-pool-warmup* standby workers before
;;;; returning control to its caller.  Each spawn forks an SBCL child,
;;;; loads slynk, and waits for a handshake -- several seconds per
;;;; standby on a cold FASL cache.  When cl-mcp:run is invoked over
;;;; stdio this delays the "stdio.start" log event and the first
;;;; JSON-RPC response, racing the MCP client's handshake timeout and
;;;; surfacing to the user as "Failed to connect" even though the
;;;; server starts cleanly.
;;;;
;;;; These tests pin the contract: bringing the pool online must not
;;;; block on subprocess launches.

(defpackage #:cl-mcp/tests/pool-startup-latency-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok #:skip)
  (:import-from #:cl-mcp/src/pool
                #:*worker-pool-warmup*
                #:*health-check-interval-seconds*
                #:*shutdown-replenish-wait-seconds*
                #:initialize-pool
                #:shutdown-pool
                #:get-or-assign-worker
                #:release-session)
  (:import-from #:cl-mcp/src/worker-client
                #:worker)
  (:import-from #:cl-mcp/src/run
                #:run)
  (:import-from #:cl-mcp/tests/test-helpers
                #:spawn-available-p))

(in-package #:cl-mcp/tests/pool-startup-latency-test)

(defun %elapsed-seconds (thunk)
  "Run THUNK; return elapsed wall-clock seconds as a single-float."
  (let ((start (get-internal-real-time)))
    (funcall thunk)
    (coerce (/ (- (get-internal-real-time) start)
               internal-time-units-per-second)
            'single-float)))

(defmacro %with-fast-pool-defaults ((&key warmup) &body body)
  "Bind pool dynamic vars to test-friendly defaults around BODY.
HEALTH-CHECK-INTERVAL is set high so the monitor does not race the test.
SHUTDOWN-REPLENISH-WAIT is short so teardown is snappy."
  `(let ((*worker-pool-warmup* ,warmup)
         (*health-check-interval-seconds* 60.0d0)
         (*shutdown-replenish-wait-seconds* 0.01d0))
     ,@body))

(deftest initialize-pool-returns-fast-with-zero-warmup
  (testing "initialize-pool with warmup=0 returns within 1 second"
    (%with-fast-pool-defaults (:warmup 0)
      (unwind-protect
           (let ((elapsed (%elapsed-seconds #'initialize-pool)))
             (ok (< elapsed 1.0)
                 (format nil "warmup=0 init took ~,3F s (bound 1.0)"
                         elapsed)))
        (shutdown-pool)))))

(deftest initialize-pool-returns-fast-with-positive-warmup
  (testing "initialize-pool with warmup=2 returns within 2 seconds
(spawning warm standbys must not block the caller -- they belong on
a background replenish thread)"
    (unless (spawn-available-p)
      (skip "sbcl not available"))
    (%with-fast-pool-defaults (:warmup 2)
      (unwind-protect
           (let ((elapsed (%elapsed-seconds #'initialize-pool)))
             (ok (< elapsed 2.0)
                 (format nil "warmup=2 init took ~,3F s (bound 2.0)"
                         elapsed)))
        (shutdown-pool)))))

(deftest pool-eventually-reaches-warmup-target
  (testing "after initialize-pool returns, the standby count reaches
the warmup target within a generous bound"
    (unless (spawn-available-p)
      (skip "sbcl not available"))
    (%with-fast-pool-defaults (:warmup 2)
      ;; No defensive reset is needed: the replenishment flag belongs to a
      ;; pool generation, and INITIALIZE-POOL starts a new one.
      (unwind-protect
           (progn
             (initialize-pool)
             (let ((deadline (+ (get-internal-real-time)
                                (* 90 internal-time-units-per-second))))
               (loop
                 while (< (get-internal-real-time) deadline)
                 when (= 2 (length cl-mcp/src/pool::*standby-workers*))
                   return nil
                 do (sleep 0.1)))
             (ok (= 2 (length cl-mcp/src/pool::*standby-workers*))
                 (format nil "expected 2 standbys within 90 s, got ~D"
                         (length cl-mcp/src/pool::*standby-workers*))))
        (shutdown-pool)))))

(defparameter +initialize-line+
  (concatenate 'string
               "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\","
               "\"params\":{\"protocolVersion\":\"2024-11-05\","
               "\"capabilities\":{},"
               "\"clientInfo\":{\"name\":\"latency-probe\",\"version\":\"0.0.1\"}}}"
               (string #\Newline)))

(deftest stdio-handshake-responds-quickly-under-warmup
  (testing "cl-mcp:run :transport :stdio responds to initialize within
3 seconds even with warmup=2.  Captures the user-visible symptom
(harness Failed to connect when warmup eats the handshake budget)."
    (unless (spawn-available-p)
      (skip "sbcl not available"))
    (%with-fast-pool-defaults (:warmup 2)
      (let ((in (make-string-input-stream +initialize-line+))
            (out (make-string-output-stream)))
        (unwind-protect
             (let ((elapsed
                     (%elapsed-seconds
                      (lambda ()
                        (run :transport :stdio :in in :out out
                             :worker-pool t)))))
               (let ((response (get-output-stream-string out)))
                 (ok (search "\"protocolVersion\"" response)
                     "stdio response includes protocolVersion")
                 (ok (< elapsed 3.0)
                     (format nil "stdio initialize took ~,3F s (bound 3.0)"
                             elapsed))))
          ;; Drain any in-flight replenish so subsequent tests start clean.
          ;; *shutdown-replenish-wait-seconds* is intentionally short here
          ;; for the latency assertion, so spawn-worker may still be running
          ;; in the background after run's shutdown-pool returns.  The
          ;; replenish loop self-terminates once *pool-running* is nil.
          (loop repeat 600  ; 60 s ceiling
                while (cl-mcp/src/pool::%replenish-running-p)
                do (sleep 0.1)))))))

(deftest stdio-agent-repl-returns-standard-content-and-closes-on-eof
  (if (not (spawn-available-p))
      (skip "SBCL launcher unavailable")
      (%with-fast-pool-defaults (:warmup 0)
        (let ((cl-mcp/src/proxy:*use-worker-pool* t)
              (cl-mcp/src/project-root::*session-project-roots* (make-hash-table :test 'equal))
              (in (make-string-input-stream
                   (format nil "~A~%~A~%"
                           (concatenate 'string
                                        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\","
                                        "\"params\":{\"protocolVersion\":\"2025-06-18\"}}")
                           (concatenate 'string
                                        "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/call\","
                                        "\"params\":{\"name\":\"repl-eval\","
                                        "\"arguments\":{\"agent_id\":\"review\","
                                        "\"code\":\"(+ 1 2)\"}}}"))))
              (out (make-string-output-stream)))
          (run :transport :stdio :in in :out out)
          (with-input-from-string (replies (get-output-stream-string out))
            (let* ((handshake (gethash "result" (yason:parse (read-line replies))))
                   (result (gethash "result" (yason:parse (read-line replies)
                                                          :json-arrays-as-vectors t)))
                   (text (gethash "text" (aref (gethash "content" result) 0))))
              (ok (equal "2025-06-18" (gethash "protocolVersion" handshake)))
              (ok (equal "3" text))
              (ok (null (read-line replies nil nil)) "stdout contains only MCP responses")))
          (ok (zerop (hash-table-count cl-mcp/src/project-root::*session-project-roots*))
              "stdio EOF forgets the dedicated REPL's project root")))))

(deftest first-tools-call-with-no-standby-completes-within-deadline
  (testing "with warmup=0, the first get-or-assign-worker call must
complete within *worker-startup-timeout* + buffer.  Pins the on-demand
spawn path that PR #108's async warmup left as the load-bearing
fallback when standbys are not yet ready."
    (unless (spawn-available-p)
      (skip "sbcl not available"))
    (%with-fast-pool-defaults (:warmup 0)
      (unwind-protect
           (progn
             (initialize-pool)
             (let* ((deadline-s
                      (+ cl-mcp/src/worker-client::*worker-startup-timeout* 5))
                    (assigned nil)
                    (elapsed
                      (%elapsed-seconds
                       (lambda ()
                         (setf assigned
                               (get-or-assign-worker "probe-session"))))))
               (ok (typep assigned 'worker)
                   "first call returns a worker instance")
               (ok (< elapsed deadline-s)
                   (format nil
                           "first get-or-assign-worker took ~,3F s (bound ~D)"
                           elapsed deadline-s))
               (let ((again (get-or-assign-worker "probe-session")))
                 (ok (eq again assigned)
                     "second call for same session returns same worker"))))
        (ignore-errors (release-session "probe-session"))
        (shutdown-pool)))))
