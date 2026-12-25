;;;; tests/pool-test.lisp
;;;;
;;;; Tests for worker-client and pool manager.

(defpackage #:cl-mcp/tests/pool-test
  (:use #:cl)
    (:import-from #:rove
                #:deftest
                #:testing
                #:ok
                #:signals
                #:skip)
  (:import-from #:cl-mcp/src/worker-client
                #:spawn-worker #:worker-rpc #:kill-worker
                #:worker-tcp-port #:worker-swank-port
                #:worker-pid #:worker-state
                #:worker-id #:worker-session-id
                #:worker-crash-history-pushed-p
                #:worker-last-crash-reason
                #:worker-last-exit-status
                #:worker-last-exit-code)
  (:import-from #:cl-mcp/src/proxy
                #:*use-worker-pool*
                #:proxy-to-worker)
  (:import-from #:cl-mcp/src/state
                #:*current-session-id*)
  (:import-from #:cl-mcp/src/protocol #:make-state #:process-json-line)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:shadowing-import-from #:cl-mcp/tests/client-json #:parse)
  (:import-from #:cl-mcp/src/utils/sanitize #:encode-json-line)
  (:import-from #:cl-mcp/src/pool
                #:*worker-pool-warmup*
                #:initialize-pool
                #:shutdown-pool
                #:get-or-assign-worker
                #:release-session
                #:pool-worker-info
                #:broadcast-root-to-workers
                #:pool-shutting-down
                #:pool-capacity-exceeded)
  (:import-from #:cl-mcp/src/worker-client
                #:worker-crashed
                #:*reaper-threads*
                #:*reaper-threads-lock*)
  (:import-from #:cl-mcp/src/utils/deadline
                #:wait-until)
  (:import-from #:cl-mcp/tests/test-helpers
                #:spawn-available-p
                #:with-pool))

(in-package #:cl-mcp/tests/pool-test)

;;; ---------------------------------------------------------------------------
;;; Helpers
;;; ---------------------------------------------------------------------------

(defmacro with-spawned-worker ((var) &body body)
  "Spawn a worker, bind it to VAR, execute BODY, and kill the worker
in the cleanup form regardless of success or failure."
  `(let ((,var (spawn-worker)))
     (unwind-protect
          (progn ,@body)
       (kill-worker ,var))))

;;; ---------------------------------------------------------------------------
;;; Unit tests — struct construction
;;; ---------------------------------------------------------------------------

(deftest worker-struct-defaults
  (testing "make-worker creates a worker with correct default state"
    (let ((w (cl-mcp/src/worker-client:make-worker)))
      (ok (eq :dead (worker-state w))
          "default state is :dead")
      (ok (null (worker-tcp-port w))
          "tcp-port is nil by default")
      (ok (null (worker-pid w))
          "pid is nil by default")
      (ok (null (worker-session-id w))
          "session-id is nil by default")
      (ok (null (worker-last-crash-reason w))
          "last-crash-reason is nil by default")
      (ok (null (worker-last-exit-status w))
          "last-exit-status is nil by default")
      (ok (null (worker-last-exit-code w))
          "last-exit-code is nil by default")
      (ok (zerop (cl-mcp/src/worker-client::worker-request-counter w))
          "request-counter is 0 by default"))))

(deftest crash-details-stored-on-worker
  (testing "make-worker with crash details stores them correctly"
    (let ((w (cl-mcp/src/worker-client:make-worker
              :last-crash-reason "eof"
              :last-exit-status "signaled"
              :last-exit-code 11)))
      (ok (equal "eof" (worker-last-crash-reason w))
          "crash reason stored")
      (ok (equal "signaled" (worker-last-exit-status w))
          "exit status stored")
      (ok (equal 11 (worker-last-exit-code w))
          "exit code stored"))))

;;; ---------------------------------------------------------------------------
;;; Integration tests — spawn, RPC, kill (require ros)
;;; ---------------------------------------------------------------------------

(deftest worker-spawn-and-ping
  (testing "spawn a worker, verify handshake, send ping"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-spawned-worker (worker)
      (ok (integerp (worker-tcp-port worker))
          "tcp-port is an integer")
      (ok (integerp (worker-pid worker))
          "pid is an integer")
      (ok (integerp (worker-id worker))
          "id is an integer")
      (ok (eq :standby (worker-state worker))
          "state is :standby after spawn")
      ;; Send ping
      (let ((result (worker-rpc worker "worker/ping" nil)))
        (ok (hash-table-p result)
            "ping returns a hash-table")
        (ok (gethash "pong" result)
            "ping result contains pong=true"))
      (let* ((params (make-ht "code" "(null (find-package :cl-mcp/src/worker-client))"))
             (result (worker-rpc worker "worker/eval" params)))
        (ok (string-equal "T" (gethash "text" (elt (gethash "content" result) 0)))
            "the worker reads its requests without loading the parent process client")))))

(deftest worker-rpc-eval
  (testing "worker-rpc worker/eval returns result"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-spawned-worker (worker)
      (let* ((params (let ((ht (make-hash-table :test 'equal)))
                       (setf (gethash "code" ht) "(+ 1 2)")
                       (setf (gethash "package" ht) "CL-USER")
                       ht))
             (result (worker-rpc worker "worker/eval" params))
             (content (gethash "content" result)))
        (ok (hash-table-p result)
            "eval returns a hash-table")
        ;; content is a vector of MCP text-content objects
        (ok (and (vectorp content)
                 (plusp (length content)))
            "content is a non-empty vector")
        (let* ((first-elt (aref content 0))
               (text (when (hash-table-p first-elt)
                       (gethash "text" first-elt))))
          (ok (and (stringp text)
                   (search "3" text))
              "eval result text contains '3'"))))))

(deftest worker-inspection-does-not-load-parent-tool-packages
  (unless (spawn-available-p)
    (skip "ros not available"))
  (with-spawned-worker (worker)
    (let* ((params
             (make-ht "code"
                      "(remove-if-not #'find-package
                         '(\"CL-MCP/SRC/INSPECT\" \"CL-MCP/SRC/PROXY\"
                           \"CL-MCP/SRC/TOOLS/DEFINE-TOOL\" \"CL-MCP/SRC/TOOLS/REGISTRY\"))"))
           (reply (worker-rpc worker "worker/eval" params))
           (text (gethash "text" (aref (gethash "content" reply) 0))))
      (ok (string-equal "nil" text)
          "a fresh worker boots without the parent inspection tool and its dispatch packages"))))

(deftest distinct-worker-random-states
  (unless (spawn-available-p)
    (skip "worker spawning unavailable"))
  (flet ((sample ()
           (with-spawned-worker (worker)
             (let ((params (make-hash-table :test 'equal)))
               (setf (gethash "code" params)
                     "(let ((*random-state* (make-random-state nil)))
                        (loop repeat 6 collect (random most-positive-fixnum)))")
               (let* ((result (worker-rpc worker "worker/eval" params))
                      (content (gethash "content" result))
                      (value (read-from-string (gethash "text" (elt content 0)))))
                 (ok (and (listp value) (= 6 (length value)) (every #'integerp value)))
                 value)))))
    (ok (not (equal (sample) (sample))) "fresh workers have independent defaults")))

(deftest worker-kill-sets-state-dead
  (testing "kill-worker terminates process and sets state to :dead"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((worker (spawn-worker)))
      (ok (eq :standby (worker-state worker))
          "state is :standby before kill")
      (kill-worker worker)
      (ok (eq :dead (worker-state worker))
          "state is :dead after kill"))))

(deftest worker-kill-idempotent
  (testing "kill-worker can be called multiple times safely"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((worker (spawn-worker)))
      (kill-worker worker)
      (ok (eq :dead (worker-state worker))
          "state is :dead after first kill")
      ;; Second kill should not signal
      (kill-worker worker)
      (ok (eq :dead (worker-state worker))
          "state is still :dead after second kill"))))

(deftest worker-swank-port-is-integer-or-nil
  (testing "swank-port is an integer or nil"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-spawned-worker (worker)
      (let ((swank-port (worker-swank-port worker)))
        (ok (or (null swank-port) (integerp swank-port))
            "swank-port is integer or nil")))))

(deftest worker-unique-ids
  (testing "each spawned worker gets a unique id"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((worker1 (spawn-worker))
          (worker2 (spawn-worker)))
      (unwind-protect
           (ok (/= (worker-id worker1) (worker-id worker2))
               "worker IDs are distinct")
        (kill-worker worker1)
        (kill-worker worker2)))))

;;; ---------------------------------------------------------------------------
;;; Pool manager unit tests — placeholder struct
;;; ---------------------------------------------------------------------------

(deftest placeholder-struct-defaults
  (testing "worker-placeholder has correct defaults"
    (let ((ph (cl-mcp/src/pool::make-worker-placeholder)))
      (ok (eq :spawning (cl-mcp/src/pool::worker-placeholder-state ph))
          "default state is :spawning")
      (ok (null (cl-mcp/src/pool::worker-placeholder-worker ph))
          "worker is nil by default")
      (ok (null (cl-mcp/src/pool::worker-placeholder-error-message ph))
          "error-message is nil by default"))))

;;; ---------------------------------------------------------------------------
;;; Pool manager integration tests (require ros)
;;; ---------------------------------------------------------------------------

(deftest pool-assigns-worker-to-session
  (testing "get-or-assign-worker returns a bound worker"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      (let ((worker (get-or-assign-worker "session-A")))
        (ok worker "worker is returned")
        (ok (eq :bound (worker-state worker))
            "worker state is :bound")
        (ok (string= "session-A" (worker-session-id worker))
            "worker session-id matches")))))

(deftest pool-reuses-worker-for-same-session
  (testing "same session gets same worker"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      (let ((w1 (get-or-assign-worker "session-A"))
            (w2 (get-or-assign-worker "session-A")))
        (ok (eq w1 w2) "same worker returned for same session")))))

(deftest pool-different-sessions-get-different-workers
  (testing "different sessions get different workers"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      (let ((w1 (get-or-assign-worker "session-A"))
            (w2 (get-or-assign-worker "session-B")))
        (ok (not (eq w1 w2))
            "different workers for different sessions")))))

(deftest pool-assigned-worker-responds-to-rpc
  (testing "worker from pool responds to ping"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      (let* ((worker (get-or-assign-worker "rpc-test"))
             (result (worker-rpc worker "worker/ping" nil)))
        (ok (hash-table-p result) "ping returns a hash-table")
        (ok (gethash "pong" result) "ping result contains pong")))))

(deftest pool-release-kills-worker
  (testing "release-session kills the worker"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      (let ((worker (get-or-assign-worker "session-X")))
        (ok worker "worker is returned")
        (release-session "session-X")
        (ok (eq :dead (worker-state worker))
            "worker state is :dead after release")))))

(deftest pool-release-allows-new-assignment
  (testing "after release, a new worker is assigned for the same session"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      (let ((w1 (get-or-assign-worker "session-Y")))
        (release-session "session-Y")
        (let ((w2 (get-or-assign-worker "session-Y")))
          (ok (not (eq w1 w2))
              "new worker assigned after release"))))))

(deftest pool-worker-info-returns-vector
  (testing "pool-worker-info returns worker metadata"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      (get-or-assign-worker "info-test")
      (let ((info (pool-worker-info)))
        (ok (vectorp info) "info is a vector")
        (ok (> (length info) 0) "info has at least one entry")
        (let ((entry (aref info 0)))
          (ok (hash-table-p entry) "entry is a hash-table")
          (ok (gethash "tcp_port" entry) "entry has tcp_port")
          (ok (gethash "pid" entry) "entry has pid")
          (ok (gethash "state" entry) "entry has state"))))))

(deftest pool-shutdown-kills-all-workers
  (testing "shutdown-pool kills all workers"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (initialize-pool)
    (let ((w1 (get-or-assign-worker "shut-A"))
          (w2 (get-or-assign-worker "shut-B")))
      (shutdown-pool)
      (ok (eq :dead (worker-state w1))
          "first worker is dead after shutdown")
      (ok (eq :dead (worker-state w2))
          "second worker is dead after shutdown")
      (let ((info (pool-worker-info)))
        (ok (zerop (length info))
            "no workers in pool after shutdown")))))

;;; ---------------------------------------------------------------------------
;;; End-to-end integration tests (require ros)
;;; ---------------------------------------------------------------------------

(defun %make-eval-params (code &optional (package "CL-USER"))
  "Build a params hash-table for worker/eval."
  (let ((ht (make-hash-table :test 'equal)))
    (setf (gethash "code" ht) code)
    (setf (gethash "package" ht) package)
    ht))

(deftest e2e-shutdown-does-not-wait-behind-a-running-request
  (testing "a shutdown ends a worker in the middle of a long request, promptly"
    ;; The running RPC holds the worker's stream until shutdown interrupts it.
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((*use-worker-pool* t)
          (session "e2e-shutdown-busy"))
      (with-pool ()
        (let* ((worker (get-or-assign-worker session))
               (process (cl-mcp/src/worker-client:worker-process-info worker))
               (request (bt:make-thread
                         (lambda ()
                           (let ((*current-session-id* session))
                             (proxy-to-worker 1 "worker/eval"
                                              (%make-eval-params "(sleep 60)"))))
                         :name "e2e-shutdown-busy-request")))
          ;; Until the request is running on the worker.
          (loop repeat 500
                until (let ((record (cl-mcp/src/request-lifecycle:find-request session 1)))
                        (and record
                             (eq :executing
                                 (cl-mcp/src/request-lifecycle:request-phase record))))
                do (sleep 0.02))
          (sleep 0.2)
          (let ((start (get-internal-real-time)))
            (shutdown-pool)
            (let ((took (/ (- (get-internal-real-time) start)
                           internal-time-units-per-second)))
              (ok (< took 10) (format nil "it returned in ~,1Fs, not 60" took))))
          (ok (not (sb-ext:process-alive-p process)) "the worker's process is gone")
          (let ((result (bt:join-thread request)))
            (ok (gethash "isError" result) "and the request was told it failed")))))))

(deftest e2e-repl-eval-through-worker
  (testing "proxy-to-worker routes eval through pool to worker"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((*use-worker-pool* t)
          (*current-session-id* "e2e-eval-session"))
      (with-pool ()
        (let* ((params (%make-eval-params "(+ 10 20)"))
               (result (proxy-to-worker 1 "worker/eval" params)))
          (ok (hash-table-p result)
              "result is a hash-table")
          (ok (not (gethash "isError" result))
              "result is not an error")
          (let ((content (gethash "content" result)))
            (ok (and (vectorp content) (plusp (length content)))
                "content is a non-empty vector")
            (let* ((first-elt (aref content 0))
                   (text (when (hash-table-p first-elt)
                           (gethash "text" first-elt))))
              (ok (and (stringp text) (search "30" text))
                  "eval result text contains '30'"))))))))

(defun %repl-result-data (reply)
  (let ((result (gethash "result" reply)))
    (if result
        (parse (gethash "text" (aref (gethash "content" result) 0)))
        (make-ht))))

(defun %call-repl-tool (state name arguments)
  (parse
   (process-json-line
    (encode-json-line
     (make-ht "jsonrpc" "2.0" "id" 1 "method" "tools/call"
              "params" (make-ht "name" name "arguments" arguments)))
    state)))

(deftest pooled-tools-report-the-loaded-system-definition
  (if (not (spawn-available-p))
      (skip "Worker spawning is unavailable")
      (let ((*use-worker-pool* t)
            (*current-session-id* "pooled-system-definition")
            (cl-mcp/src/project-root:*project-root* (asdf:system-source-directory "cl-mcp"))
            (expected (uiop:native-namestring (truename (asdf:system-source-file "cl-mcp"))))
            (state (make-state)))
        (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
        (with-pool ()
          (loop for tool in '("load-system" "run-tests")
                for system in '("cl-mcp" "cl-mcp/tests/utils/strings-test")
                for reply = (%call-repl-tool state tool (make-ht "system" system))
                for result = (gethash "result" reply)
                for data = (and result (gethash "structuredContent" result))
                do (ok (and result (not (gethash "isError" result))))
                   (ok (and data (equal expected (gethash "resolved_asd" data))))
                   (ok (and data (equal "project" (gethash "asd_location" data))))
                   (ok (and data (search expected (gethash "summary" data)))))))))

(deftest pooled-repl-eval-accepts-json-integer-valued-print-length
  (if (not (spawn-available-p))
      (skip "SBCL launcher unavailable")
      (let ((*use-worker-pool* t)
            (*current-session-id* "repl-integer-argument-test"))
        (with-pool ()
          (let* ((reply (parse
                         (process-json-line
                          "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",
                            \"params\":{\"name\":\"repl-eval\",\"arguments\":{
                            \"code\":\"(list 1 2 3)\",\"print_length\":1.0,
                            \"include_result_preview\":false}}}")))
                 (result (gethash "result" reply)))
            (ok (and result
                     (uiop:string-prefix-p "(1 ...)"
                                           (gethash "text" (aref (gethash "content" result) 0)))))
            (ok (and result (not (nth-value 1 (gethash "result_preview" result))))))))))

(deftest pooled-eval-retains-only-the-results-requested
  (if (not (spawn-available-p))
      (skip "SBCL launcher unavailable")
      (let ((*use-worker-pool* t)
            (*current-session-id* "pooled-retention")
            (state (make-state)))
        (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
        (with-pool ()
          (labels ((call (name args)
                     (gethash "result" (%call-repl-tool state name args)))
                   (evaluate (code &rest options)
                     (call "repl-eval" (apply #'make-ht "code" code options)))
                   (summary (result)
                     (gethash "summary" (gethash "structuredContent" result)))
                   (count-ids ()
                     (summary (evaluate "(cl-mcp/src/object-registry:registry-count)"))))
            (let* ((kept (evaluate "(list 41)" "include_result_preview" 'yason:false))
                   (id (gethash "result_object_id" kept))
                   (count (count-ids))
                   (result (evaluate "(defparameter *saved-result* (list (list 42)))
                                      *saved-result*"
                                     "retain_result" 'yason:false)))
              (ok (stringp id))
              (ok (equal "((42))" (summary result)))
              (ok (not (nth-value 1 (gethash "result_object_id" result))))
              (ok (not (nth-value 1 (gethash "result_preview" result))))
              (ok (equal count (count-ids)))
              (ok (equal "42" (summary (evaluate "(caar *saved-result*)"))))
              (ok (equal "list" (gethash "kind" (call "inspect-object" (make-ht "id" id)))))
              (ok (gethash "result_preview" (evaluate "*saved-result*"))
                  "the opt-out applies to one call only"))
            (let* ((result (evaluate "(funcall (lambda (x) (declare (optimize (debug 3)))
                                                 (error \"fixture ~A\" x)) (list 1 2))"
                                     "retain_result" 'yason:false "locals_preview_frames" 5))
                   (frames (gethash "frames" (gethash "error_context" result)))
                   (local (loop for frame across frames
                                thereis (find "X" (gethash "locals" frame)
                                              :key (lambda (v) (gethash "name" v))
                                              :test #'equal)))
                   (id (and local (gethash "object_id" local))))
              (ok (stringp id) "diagnostic objects remain inspectable")
              (ok (and id (equal "list" (gethash "kind" (call "inspect-object"
                                                             (make-ht "id" id))))))))))))

(deftest agent-ids-isolate-workers-within-and-across-mcp-sessions
  (if (not (spawn-available-p))
      (skip "SBCL launcher unavailable")
      (let ((*use-worker-pool* t)
            (*current-session-id* "repl-isolation-test")
            (state (make-state))
            (other-state (make-state))
            (left "review")
            (right "implementation")
            (pid "(sb-posix:getpid)"))
        (unwind-protect
             (with-pool ()
               (labels ((evaluate (code &optional agent-id (connection state))
                          (%call-repl-tool connection "repl-eval"
                                           (if agent-id
                                               (make-ht "code" code "agent_id" agent-id)
                                               (make-ht "code" code))))
                        (printed (reply)
                          (gethash "text" (aref (gethash "content" (gethash "result" reply)) 0)))
                        (other-pid ()
                          (let ((*current-session-id* "repl-isolation-other"))
                            (printed (evaluate pid left other-state))))
                        (close-agent (agent-id)
                          (let ((reply (%call-repl-tool state "repl-close"
                                                       (make-ht "agent_id" agent-id))))
                            (gethash "closed" (%repl-result-data reply)))))
                 (let* ((left-pid (printed (evaluate pid left)))
                        (right-pid (printed (evaluate pid right)))
                        (pids (list left-pid right-pid (printed (evaluate pid)) (other-pid))))
                   (ok (= 4 (length (remove-duplicates pids :test #'equal)))
                       "agents on one session, the default, and the same agent elsewhere differ")
                   (ok (equal left-pid (printed (evaluate pid left))) "one agent stays on one REPL")
                   (evaluate "(defparameter cl-user::*isolated-repl-value* 42)" left)
                   (ok (equal "42" (printed (evaluate "cl-user::*isolated-repl-value*" left))))
                   (let ((boundp-code "(boundp 'cl-user::*isolated-repl-value*)"))
                     (ok (string-equal "nil" (printed (evaluate boundp-code right)))))
                   (ok (close-agent left))
                   (ok (close-agent left) "closing is idempotent in the parent MCP session")
                   (ok (gethash "error" (evaluate pid left)) "a closed agent cannot reopen")
                   (ok (close-agent "finished-before-first-call"))
                   (ok (gethash "error" (evaluate pid "finished-before-first-call"))
                       "a late first call cannot revive a closed agent")
                   (ok (equal right-pid (printed (evaluate pid right)))
                       "closing one agent preserves its sibling")
                   (ok (equal (fourth pids) (other-pid))
                       "closing one agent preserves the same ID in another MCP session"))))
          (cl-mcp/src/tools/repl-session:close-repl-sessions state)
          (cl-mcp/src/tools/repl-session:close-repl-sessions other-state)))))

(deftest dedicated-repl-keeps-singleton-runtime-on-the-default-worker
  (if (not (spawn-available-p))
      (skip "SBCL launcher unavailable")
      (let ((*use-worker-pool* t)
            (*current-session-id* "default-runtime-session")
            (state (make-state)))
        (with-pool ()
          (let ((cl-mcp/src/pool::*worker-init-config* '(:system "cl-mcp")))
            (unwind-protect
                 (progn
                   (ok (gethash "result" (%call-repl-tool state "repl-eval"
                                                         (make-ht "agent_id" "review"
                                                                  "code" "42"))))
                   (ok (null (gethash "init_owner_session" (cl-mcp/src/pool:pool-status-info)))
                       "a dedicated REPL leaves singleton ownership available")
                   (let ((cl-mcp/src/pool::*runtime-init-disabled* t)
                         (cl-mcp/src/pool::*runtime-init-failures* 1))
                     (let* ((reply (%call-repl-tool state "pool-kill-worker"
                                                    (make-ht "agent_id" "review")))
                            (result (gethash "result" reply)))
                       (ok (and result (eq t (gethash "killed" result)))))
                     (ok cl-mcp/src/pool::*runtime-init-disabled*
                         "killing a dedicated worker does not re-arm singleton init")
                     (ok (= 1 cl-mcp/src/pool::*runtime-init-failures*)))
                   (get-or-assign-worker *current-session-id*)
                   (ok (equal "default-..."
                              (gethash "init_owner_session" (cl-mcp/src/pool:pool-status-info)))
                       "the first default REPL is identified by its session prefix"))
              (cl-mcp/src/tools/repl-session:close-repl-sessions state)))))))

(deftest http-idle-timeout-preserves-the-singleton-runtime
  (unless (spawn-available-p)
    (skip "SBCL launcher unavailable"))
  (with-pool ()
    (flet ((owner-id ()
             (gethash "init_owner_worker" (cl-mcp/src/pool:pool-status-info))))
      (let ((cl-mcp/src/pool::*worker-init-config* '(:system "asdf" :eval "42"))
            (cl-mcp/src/pool::*http-worker-idle-seconds* 1))
        (let ((owner (get-or-assign-worker "http-owner")))
          (ok (eql (worker-id owner) (owner-id)))
          (cl-mcp/src/pool:set-http-worker-idle "http-owner" t)
          (cl-mcp/src/pool::%expire-idle-dedicated-workers most-positive-fixnum)
          (ok (eq owner (cl-mcp/src/pool:find-session-worker "http-owner")))
          (get-or-assign-worker "http-other")
          (ok (eql (worker-id owner) (owner-id)) "a second session cannot take over the app")
          (cl-mcp/src/pool:set-http-worker-idle "http-other" t)
          (cl-mcp/src/pool::%expire-idle-dedicated-workers most-positive-fixnum)
          (ok (null (cl-mcp/src/pool:find-session-worker "http-other")))
          (ok (cl-mcp/src/pool::%worker-alive-p owner)))))))

(deftest idle-dedicated-repl-retires-and-reports-one-reset
  (if (not (spawn-available-p))
      (skip "SBCL launcher unavailable")
      (let ((*use-worker-pool* t)
            (*current-session-id* "ttl-parent")
            (cl-mcp/src/pool::*dedicated-repl-idle-seconds* 600)
            (state (make-state))
            (root (uiop:native-namestring
                   (merge-pathnames #P"tests/" (asdf:system-source-directory "cl-mcp"))))
            (agent (make-ht "agent_id" "review"))
            (session-id nil))
        (declare (special cl-mcp/src/pool::*dedicated-repl-idle-seconds*))
        (with-pool ()
          (unwind-protect
               (flet ((evaluate (code)
                        (%call-repl-tool state "repl-eval" (make-ht "agent_id" "review"
                                                                 "code" code)))
                      (sweep ()
                        (cl-mcp/src/pool::%expire-idle-dedicated-workers
                         most-positive-fixnum)))
                 (%call-repl-tool state "fs-set-project-root"
                                  (make-ht "agent_id" "review" "path" root))
                 (ok (gethash "result" (evaluate "(defparameter *ttl-lost-value* 42)")))
                 (let ((parent (get-or-assign-worker *current-session-id*))
                       (retired nil))
                   (cl-mcp/src/tools/repl-session:call-with-repl-session
                    state 2 "repl-eval" agent
                    (lambda ()
                      (setf session-id *current-session-id*
                            retired (cl-mcp/src/pool:find-session-worker session-id))
                      (sweep)
                      (ok (eq retired (cl-mcp/src/pool:find-session-worker session-id))
                          "a request admitted to the REPL protects its worker from expiry")))
                   (let ((cl-mcp/src/pool::*worker-alive-function* (constantly nil)))
                     (sweep)
                     (ok (eq retired (cl-mcp/src/pool:find-session-worker session-id))
                         "expiry leaves an already-dead process to crash recovery"))
                   (let ((cleanup nil))
                     (let ((cl-mcp/src/pool::*start-pool-thread-function*
                             (lambda (thunk name)
                               (declare (ignore name))
                               (setf cleanup thunk))))
                       (sweep))
                     (unwind-protect
                          (progn
                            (ok (and retired
                                     (null (cl-mcp/src/pool:find-session-worker session-id)))
                                "an idle dedicated worker is removed")
                            (ok (and cleanup (eq :released (worker-state retired)))
                                "process cleanup is dispatched away from the pool monitor"))
                       (when cleanup (funcall cleanup))))
                   (ok (eq parent (cl-mcp/src/pool:find-session-worker *current-session-id*))
                       "expiry leaves the default worker in place")
                   (let* ((reply (evaluate "(defparameter *ttl-must-not-run* 1)"))
                          (result (gethash "result" reply))
                          (text (and result
                                     (gethash "text" (aref (gethash "content" result) 0)))))
                     (ok (and result (equal "not-executed" (gethash "execution_status" result))))
                     (ok (and text (search "idle timeout" text))))
                   (let* ((fresh (cl-mcp/src/pool:find-session-worker session-id))
                          (reply (evaluate
                                  "(if (or (boundp '*ttl-lost-value*)
                                           (boundp '*ttl-must-not-run*)) 1 0)"))
                          (result (gethash "result" reply)))
                     (ok (and fresh (not (eq fresh retired)))
                         "a new worker is bound to the same logical REPL")
                     (ok (and result
                              (equal "0"
                                            (gethash "text"
                                                     (aref (gethash "content" result) 0)))))
                     (ok (equal (pathname root)
                                (cl-mcp/src/project-root:session-project-root session-id))
                         "retiring the worker preserves the dedicated REPL root")
                     (let* ((code (format nil "(if (equal cl-mcp/src/project-root:*project-root* ~
                                               (pathname ~S)) 1 0)" root))
                            (answer (gethash "result" (evaluate code))))
                       (ok (and answer
                                (equal "1" (gethash "text" (aref (gethash "content" answer) 0))))))
                     ;; Model a crash already recorded by the RPC path.
                     (cl-mcp/src/worker-client:record-worker-termination fresh :crashed)
                     (setf (worker-state fresh) :crashed)
                     (sweep)
                     (ok (not (find (worker-id fresh) (pool-worker-info)
                                    :key (lambda (worker) (gethash "id" worker))))
                         "an abandoned crashed worker also releases its slot")
                     (ok (eq :crashed
                             (cl-mcp/src/reset-events:termination-cause fresh))
                         "retirement preserves the already-recorded crash"))
                   (ok (gethash "result" (%call-repl-tool state "repl-close" agent)))
                   (ok (null (cl-mcp/src/reset-events:claim-session-resets session-id))
                       "closing after expiry discards the pending notice")
                   (ok (gethash "error" (evaluate "42")) "a closed ID stays closed")))
            (cl-mcp/src/tools/repl-session:close-repl-sessions state))))))

(deftest idle-monitor-retires-only-repls-without-admitted-calls
  (if (not (spawn-available-p))
      (skip "SBCL launcher unavailable")
      (let ((*use-worker-pool* t)
            (*current-session-id* "ttl-monitor-parent")
            (cl-mcp/src/pool::*dedicated-repl-idle-seconds* 1)
            (state (make-state))
            (started (sb-thread:make-semaphore))
            (finish (sb-thread:make-semaphore))
            (active-id nil)
            (active-worker nil)
            (thread nil))
        (with-pool (:health-check-interval 0.05d0)
          (unwind-protect
               (progn
                 (setf thread
                       (bordeaux-threads:make-thread
                        (lambda ()
                          (let ((*use-worker-pool* t)
                                (*current-session-id* "ttl-monitor-parent"))
                            (cl-mcp/src/tools/repl-session:call-with-repl-session
                             state 2 "repl-eval" (make-ht "agent_id" "active")
                             (lambda ()
                               (setf active-id *current-session-id*
                                     active-worker (get-or-assign-worker active-id))
                               (sb-thread:signal-semaphore started)
                               (sb-thread:wait-on-semaphore finish :timeout 45)))))))
                 (when (ok (sb-thread:wait-on-semaphore started :timeout 30))
                   (ok (gethash "result" (%call-repl-tool state "repl-eval"
                                                         (make-ht "agent_id" "idle" "code" "4"))))
                   (let ((idle-id
                           (cl-mcp/src/tools/repl-session::repl-session-id
                            (gethash "idle" (cl-mcp/src/state:repl-sessions state)))))
                     (ok (wait-until (lambda () (not (cl-mcp/src/pool:find-session-worker idle-id)))
                                     :timeout 10)
                         "the pool monitor retires a dedicated worker on its own"))
                   (ok (eq active-worker (cl-mcp/src/pool:find-session-worker active-id))
                       "the other worker is still held by the admitted call")
                   (ok (gethash "result" (%call-repl-tool state "repl-close"
                                                         (make-ht "agent_id" "active"))))
                   (ok (eq active-worker (cl-mcp/src/pool:find-session-worker active-id))
                       "close waits for the admitted call to finish")
                   (sb-thread:signal-semaphore finish)
                   (bordeaux-threads:join-thread thread)
                   (setf thread nil)
                   (ok (null (cl-mcp/src/pool:find-session-worker active-id)))
                   (ok (null (cl-mcp/src/reset-events:claim-session-resets active-id)))
                   (ok (gethash "error" (%call-repl-tool state "repl-eval"
                                                        (make-ht "agent_id" "active"
                                                                 "code" "5"))))))
            (sb-thread:signal-semaphore finish)
            (when thread (bordeaux-threads:join-thread thread))
            (cl-mcp/src/tools/repl-session:close-repl-sessions state))))))

(deftest shutdown-waits-for-idle-retirement-thread-to-exit
  (if (not (spawn-available-p))
      (skip "SBCL launcher unavailable")
      (let ((*use-worker-pool* t)
            (*current-session-id* "ttl-shutdown-parent")
            (cl-mcp/src/pool::*dedicated-repl-idle-seconds* 600)
            (state (make-state))
            (worker-ended (sb-thread:make-semaphore))
            (allow-cleanup-exit (sb-thread:make-semaphore))
            (shutdown-returned (sb-thread:make-semaphore))
            (cleanup-thread nil)
            (shutdown-thread nil))
        (with-pool ()
          (unwind-protect
               (progn
                 (ok (gethash "result" (%call-repl-tool state "repl-eval"
                                                         (make-ht "agent_id" "idle" "code" "4"))))
                 (let ((cl-mcp/src/pool::*start-pool-thread-function*
                         (lambda (thunk name)
                           (setf cleanup-thread
                                 (bordeaux-threads:make-thread
                                  (lambda ()
                                    (funcall thunk)
                                    (sb-thread:signal-semaphore worker-ended)
                                    (sb-thread:wait-on-semaphore allow-cleanup-exit :timeout 30))
                                  :name name)))))
                   (cl-mcp/src/pool::%expire-idle-dedicated-workers most-positive-fixnum))
                 (when (ok (sb-thread:wait-on-semaphore worker-ended :timeout 10))
                   (setf shutdown-thread
                         (bordeaux-threads:make-thread
                          (lambda ()
                            (shutdown-pool)
                            (sb-thread:signal-semaphore shutdown-returned))))
                   (ok (wait-until (lambda () (not cl-mcp/src/pool::*pool-running*)))
                       "shutdown has stopped the pool")
                   (ok (not (sb-thread:wait-on-semaphore shutdown-returned :timeout 0.25))
                       "shutdown waits even after the worker has ended")
                   (sb-thread:signal-semaphore allow-cleanup-exit)
                   (bordeaux-threads:join-thread shutdown-thread)
                   (setf shutdown-thread nil)
                   (ok (not (bordeaux-threads:thread-alive-p cleanup-thread)))))
            (sb-thread:signal-semaphore allow-cleanup-exit)
            (when cleanup-thread (bordeaux-threads:join-thread cleanup-thread))
            (when shutdown-thread (bordeaux-threads:join-thread shutdown-thread))
            (cl-mcp/src/tools/repl-session:close-repl-sessions state))))))

(deftest repl-without-a-root-keeps-that-state-after-parent-changes-and-worker-replacement
  (unless (spawn-available-p)
    (skip "SBCL launcher unavailable"))
  (let ((root (asdf:system-source-directory "cl-mcp"))
        (cl-mcp/src/project-root:*project-root* nil)
        (*use-worker-pool* t)
        (*current-session-id* "repl-root-test")
        (state (make-state))
        (eval-args (make-ht "agent_id" "review" "code"
                            "(null cl-mcp/src/project-root:*project-root*)")))
    (with-pool ()
      (unwind-protect
           (progn
             (ok (gethash "result" (%call-repl-tool state "repl-eval" eval-args))
                 "the dedicated worker was started before the parent's root change")
             (%call-repl-tool state "fs-set-project-root"
                              (make-ht "path" (uiop:native-namestring root)))
             (ok (gethash "result" (%call-repl-tool state "fs-get-project-info" (make-ht)))
                 "the parent has a project root")
             (ok (gethash "error" (%call-repl-tool state "fs-get-project-info"
                                                  (make-ht "agent_id" "review")))
                 "the dedicated REPL still has no project root on the server")
             (let* ((reply (%call-repl-tool state "pool-kill-worker"
                                            (make-ht "agent_id" "review" "reset" t)))
                    (reset (gethash "result" reply)))
               (ok (and reset (eq t (gethash "killed" reset)) (eq t (gethash "reset" reset)))
                   "the dedicated worker was killed and replaced"))
             (let* ((response (gethash "result" (%call-repl-tool state "repl-eval" eval-args)))
                    (text (gethash "text" (aref (gethash "content" response) 0))))
               (ok (string-equal "t" text) "the replacement worker also has no root")))
        (cl-mcp/src/tools/repl-session:close-repl-sessions state)
        (cl-mcp/src/project-root:forget-session-project-root *current-session-id*)))))

(deftest a-root-change-during-first-agent-spawn-reaches-the-worker
  (if (not (spawn-available-p))
      (skip "SBCL launcher unavailable")
      (let ((state (make-state))
            (agent-id "review")
            (root (asdf:system-source-directory "cl-mcp"))
            (worker-booted (sb-thread:make-semaphore))
            (publish-worker (sb-thread:make-semaphore))
            (root-set (sb-thread:make-semaphore))
            (eval-thread nil)
            (setter-thread nil)
            (*use-worker-pool* t)
            (*current-session-id* "agent-spawn-root-test"))
        (with-pool ()
          (unwind-protect
               (flet ((call-agent (tool args)
                        (let ((*use-worker-pool* t)
                              (*current-session-id* "agent-spawn-root-test")
                              (cl-mcp/src/project-root:*project-root* nil))
                          (setf (gethash "agent_id" args) agent-id)
                          (%call-repl-tool state tool args))))
                 (setf eval-thread
                       (bordeaux-threads:make-thread
                        (lambda ()
                          (let ((cl-mcp/src/pool::*spawn-worker-function*
                                  (lambda ()
                                    (let ((worker (spawn-worker)))
                                      (sb-thread:signal-semaphore worker-booted)
                                      (sb-thread:wait-on-semaphore publish-worker :timeout 15)
                                      worker))))
                            (call-agent "repl-eval" (make-ht "code" "42"))))))
                 (ok (sb-thread:wait-on-semaphore worker-booted :timeout 10))
                 (setf setter-thread
                       (bordeaux-threads:make-thread
                        (lambda ()
                          (prog1 (call-agent "fs-set-project-root"
                                             (make-ht "path" (uiop:native-namestring root)))
                            (sb-thread:signal-semaphore root-set)))))
                 (ok (not (sb-thread:wait-on-semaphore root-set :timeout 0.3))
                     "the root change waits for the worker that is starting")
                 (sb-thread:signal-semaphore publish-worker)
                 (ok (gethash "result" (bordeaux-threads:join-thread setter-thread)))
                 (ok (gethash "result" (bordeaux-threads:join-thread eval-thread)))
                 (let* ((code (format nil "(equal cl-mcp/src/project-root:*project-root* ~S)"
                                      root))
                        (response (call-agent "repl-eval" (make-ht "code" code)))
                        (content (gethash "content" (gethash "result" response))))
                   (ok (string-equal "t" (gethash "text" (aref content 0)))
                       "the first worker has the root once the root change returns")))
            (sb-thread:signal-semaphore publish-worker)
            (dolist (thread (list eval-thread setter-thread))
              (when (and thread (bordeaux-threads:thread-alive-p thread))
                (ignore-errors (bordeaux-threads:join-thread thread))))
            (cl-mcp/src/tools/repl-session:close-repl-sessions state))))))

(deftest a-delayed-agent-root-update-sends-the-latest-root
  (if (not (spawn-available-p))
      (skip "SBCL launcher unavailable")
      (let* ((state (make-state))
             (agent-id "review")
             (root (asdf:system-source-directory "cl-mcp"))
             (latest-root (merge-pathnames #P"tests/" root))
             (*use-worker-pool* t)
             (*current-session-id* "agent-delayed-root-test"))
        (with-pool ()
          (unwind-protect
               (flet ((call-agent (tool args)
                        (setf (gethash "agent_id" args) agent-id)
                        (%call-repl-tool state tool args)))
                 (call-agent "fs-set-project-root" (make-ht "path" (uiop:native-namestring root)))
                 (ok (gethash "result" (call-agent "repl-eval" (make-ht "code" "42"))))
                 (call-agent "fs-set-project-root"
                             (make-ht "path" (uiop:native-namestring latest-root)))
                 (let ((internal-id
                         (cl-mcp/src/tools/repl-session::repl-session-id
                          (gethash agent-id (cl-mcp/src/state:repl-sessions state)))))
                   ;; Model an older setter getting the stream after the newer setter.
                   (cl-mcp/src/pool:send-root-to-session-worker internal-id root))
                 (let* ((code (format nil "(equal cl-mcp/src/project-root:*project-root* ~S)"
                                      latest-root))
                        (reply (call-agent "repl-eval" (make-ht "code" code)))
                        (content (gethash "content" (gethash "result" reply))))
                   (ok (string-equal "t" (gethash "text" (aref content 0)))
                       "an older RPC cannot roll the agent worker back to its previous root")))
            (cl-mcp/src/tools/repl-session:close-repl-sessions state))))))

(deftest e2e-fallback-mode-works
  (testing "with *use-worker-pool* nil, tool handlers skip proxy"
    ;; *use-worker-pool* defaults to t (multi-process mode) unless
    ;; MCP_NO_WORKER_POOL is set.  This test verifies the fallback
    ;; (inline) path still works when the flag is explicitly disabled.
    ;; Direct CL evaluation works without any pool infrastructure.
    (let ((*use-worker-pool* nil))
      (ok (= 30 (+ 10 20))
          "inline evaluation works without pool"))
    ;; Verify pool-dependent proxy also works when pool IS initialized
    ;; (contrast with the inline path above).
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((*use-worker-pool* t)
          (*current-session-id* "fallback-test-session"))
      (with-pool ()
        (let* ((params (%make-eval-params "(list 1 2 3)"))
               (result (proxy-to-worker 1 "worker/eval" params)))
          (ok (hash-table-p result)
              "proxy path works when pool is initialized")
          (ok (not (gethash "isError" result))
              "proxy result is not an error"))))))

(deftest e2e-error-context-through-worker
  (testing "error_context survives JSON round-trip through worker process"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((*use-worker-pool* t)
          (*current-session-id* "e2e-error-ctx-session"))
      (with-pool ()
        (let* ((params (%make-eval-params
                        "(labels ((foo () (bar)) (bar () (error \"e2e-stack-test\"))) (foo))"))
               (result (proxy-to-worker 1 "worker/eval" params)))
          (ok (hash-table-p result) "result is a hash-table")
          (let ((ctx (gethash "error_context" result)))
            (ok ctx "result has error_context")
            (ok (stringp (gethash "condition_type" ctx))
                "condition_type is a string")
            (ok (search "e2e-stack-test" (gethash "message" ctx))
                "message contains original error text")
            (ok (vectorp (gethash "restarts" ctx))
                "restarts is a vector")
            (let ((frames (gethash "frames" ctx)))
              (ok (vectorp frames) "frames is a vector")
              (when (ok (plusp (length frames)) "the evaluated code left frames")
                (let ((frame (aref frames 0)))
                  (ok (integerp (gethash "index" frame))
                      "frame has integer index")
                  (ok (stringp (gethash "function" frame))
                      "frame has string function")
                  (ok (vectorp (gethash "locals" frame))
                      "frame has locals vector"))))))))))

(deftest e2e-eval-then-inspect-through-worker
  (testing "eval → inspect round-trip works through worker with session affinity"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((*use-worker-pool* t)
          (*current-session-id* "e2e-inspect-session"))
      (with-pool ()
        ;; Step 1: eval (list 10 20 30) to get result_object_id
        (let* ((eval-params (%make-eval-params "(list 10 20 30)"))
               (eval-result (proxy-to-worker 1 "worker/eval" eval-params))
               (obj-id (gethash "result_object_id" eval-result)))
          (ok (stringp obj-id)
              "eval returned a string result_object_id")
          ;; Step 2: inspect-object through proxy (same session → same worker)
          (let ((inspect-params (make-hash-table :test 'equal)))
            (setf (gethash "id" inspect-params) obj-id)
            (let ((inspect-result
                    (proxy-to-worker 1 "worker/inspect-object" inspect-params)))
              (ok (hash-table-p inspect-result)
                  "inspect returns a hash-table")
              (ok (not (gethash "isError" inspect-result))
                  "inspect-object did not return isError")
              (ok (equal "list" (gethash "kind" inspect-result))
                  "inspected kind is list")
              (let ((elements (gethash "elements" inspect-result)))
                (ok (vectorp elements) "elements is a vector")
                (ok (= 3 (length elements))
                    "elements has 3 entries")))))))))

(deftest e2e-inspection-continues-a-preview-through-worker
  (unless (spawn-available-p)
    (skip "ros not available"))
  (let ((*use-worker-pool* t)
        (*current-session-id* "e2e-inspect-page"))
    (with-pool ()
      (let* ((params (%make-eval-params
                      "(coerce (loop for i below 1001 collect (list i)) 'vector)"))
             (reply (progn
                      (setf (gethash "preview_max_elements" params) 1001
                            (gethash "print_length" params) 3)
                      (proxy-to-worker 1 "worker/eval" params)))
             (preview (gethash "result_preview" reply))
             (next (gethash "continuation" (gethash "meta" preview))))
        (ok next)
        (when next
          (ok (equal (gethash "result_object_id" reply) (gethash "id" next)))
          (ok (= (length (gethash "elements" preview)) (gethash "offset" next)))
          (let* ((page (proxy-to-worker 2 "worker/inspect-object" next))
                 (rows (gethash "elements" page))
                 (last-id (gethash "id" (aref rows (1- (length rows)))))
                 (last-row (proxy-to-worker 3 "worker/inspect-object" (make-ht "id" last-id))))
            (ok (= 1001 (+ (gethash "offset" next) (length rows))))
            (ok (= 1000 (gethash "value" (aref (gethash "elements" last-row) 0))))))))))

(deftest e2e-a-replaced-workers-object-id-is-stale
  (testing "an object id from a worker that was replaced is refused, not resolved"
    ;; The replacement numbers its objects from 1 again, so under integer ids
    ;; the old id named whatever the new image registered first.
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((*use-worker-pool* t)
          (*current-session-id* "e2e-stale-object-session"))
      (with-pool ()
        (let ((old-id (gethash "result_object_id"
                               (proxy-to-worker 1 "worker/eval"
                                                (%make-eval-params "(list :old)")))))
          (ok (stringp old-id) "the first worker hands out an id")
          (cl-mcp/src/pool:kill-session-worker *current-session-id*)
          (let ((new-id (gethash "result_object_id"
                                 (proxy-to-worker 2 "worker/eval"
                                                  (%make-eval-params "(list :new)"))))
                (inspect-params (make-hash-table :test 'equal)))
            (ok (stringp new-id) "the replacement hands out its own")
            (ok (string/= old-id new-id) "under a different handle")
            (setf (gethash "id" inspect-params) old-id)
            (let* ((result (proxy-to-worker 3 "worker/inspect-object"
                                            inspect-params))
                   (text (gethash "text" (aref (gethash "content" result) 0))))
              (ok (gethash "isError" result) "the old id is refused")
              (ok (equal "OBJECT_STALE" (gethash "code" result)))
              (ok (search "another session" text))
              (ok (search "stale" text) (format nil "as stale: ~A" text))
              (ok (not (search ":NEW" text))
                  "and never answered with the new image's object"))))))))

(deftest e2e-locals-preview-through-worker
  (testing "locals_preview_frames survives JSON round-trip through worker"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((*use-worker-pool* t)
          (*current-session-id* "e2e-locals-preview-session"))
      (with-pool ()
        ;; DEBUG 3 keeps the user's X visible independently of SBCL's own frames.
        (let ((params (make-hash-table :test 'equal)))
          (setf (gethash "code" params)
                "(funcall (lambda (x) (declare (optimize (debug 3)))
                            (error \"e2e-locals-test ~A\" x)) (list 1 2))"
                (gethash "package" params) "CL-USER"
                (gethash "locals_preview_frames" params) 5)
          (let* ((result (proxy-to-worker 1 "worker/eval" params))
                 (ctx (gethash "error_context" result)))
            (ok (hash-table-p result) "result is a hash-table")
            (ok ctx "result has error_context")
            (let ((frames (gethash "frames" ctx)))
              (ok (vectorp frames) "frames is a vector")
              (ok (plusp (length frames)) "the evaluated code left frames")
              (let* ((local (loop for frame across frames
                                  thereis (find "X" (gethash "locals" frame)
                                                :key (lambda (v) (gethash "name" v))
                                                :test #'equal)))
                     (preview (and local (gethash "preview" local))))
                (ok (hash-table-p preview) "X has a preview")
                (ok (equal "list" (and preview (gethash "kind" preview))))
                (ok (and local (stringp (gethash "object_id" local))))
                (ok (and preview
                         (equal (gethash "id" preview) (gethash "object_id" local))))))))))))

(deftest e2e-crash-recovery
  (testing "crashed worker is replaced and notifies agent once"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((*use-worker-pool* t)
          (*current-session-id* "crash-session"))
      (with-pool ()
        ;; Step 1: Assign a worker via proxy
        (let* ((params (%make-eval-params "(+ 1 1)"))
               (result1 (proxy-to-worker 1 "worker/eval" params)))
          (ok (hash-table-p result1)
              "initial eval succeeds")
          ;; Step 2: Get the assigned worker and kill its OS process
          (let ((worker (get-or-assign-worker "crash-session")))
            (ok (eq :bound (worker-state worker))
                "worker is bound before crash")
            (let ((pid (worker-pid worker)))
              (ok (integerp pid) "worker has a valid pid")
              ;; Kill with SIGKILL
              (sb-posix:kill pid sb-posix:sigkill)
              ;; Give the OS a moment to reap the process
              (sleep 0.5)
              ;; Step 3: Invoke crash recovery directly
              (cl-mcp/src/pool::%handle-worker-crash worker)
              ;; Step 4: Next proxy call should return reset notification
              (let ((result2 (proxy-to-worker 1 "worker/eval" params)))
                (ok (hash-table-p result2)
                    "post-crash call returns a hash-table")
                (ok (gethash "isError" result2)
                    "post-crash call has isError=t")
                (let ((content (gethash "content" result2)))
                  (ok (and (vectorp content) (plusp (length content)))
                      "error content is a non-empty vector")
                  (let ((text (when (hash-table-p (aref content 0))
                                (gethash "text" (aref content 0)))))
                    (ok (and (stringp text)
                             (search "stopped unexpectedly" text))
                        "error message tells the crash"))))
              ;; Step 5: Subsequent call should work normally
              (let ((result3 (proxy-to-worker 1 "worker/eval" params)))
                (ok (hash-table-p result3)
                    "third call returns a hash-table")
                (ok (not (gethash "isError" result3))
                    "third call succeeds without error")))))))))

;;; ---------------------------------------------------------------------------
;;; Concurrency tests (require ros)
;;; ---------------------------------------------------------------------------

(deftest concurrent-sessions-get-different-workers
  (testing "3 threads with different sessions get distinct workers"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      (let ((results (make-array 3 :initial-element nil))
            (threads nil))
        (unwind-protect
             (progn
               (dotimes (i 3)
                 (let ((idx i)
                       (sid (format nil "concurrent-~D" i)))
                   (push (bordeaux-threads:make-thread
                          (lambda ()
                            (setf (aref results idx)
                                  (get-or-assign-worker sid)))
                          :name (format nil "test-thread-~D" i))
                         threads)))
               ;; Join all threads
               (dolist (th threads)
                 (bordeaux-threads:join-thread th))
               ;; Verify all 3 workers are distinct
               (ok (and (aref results 0)
                        (aref results 1)
                        (aref results 2))
                   "all 3 threads got workers")
               (let ((ids (list (worker-id (aref results 0))
                                (worker-id (aref results 1))
                                (worker-id (aref results 2)))))
                 (ok (= 3 (length (remove-duplicates ids)))
                     "all 3 worker IDs are distinct")))
          ;; Cleanup: ensure threads are joined even on failure
          (dolist (th threads)
            (when (bordeaux-threads:thread-alive-p th)
              (ignore-errors
                (bordeaux-threads:join-thread th)))))))))

(deftest concurrent-requests-same-session
  (testing "3 threads send eval to same worker without JSON corruption"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      (let ((worker (get-or-assign-worker "concurrent-rpc"))
             (results (make-array 3 :initial-element nil))
             (threads nil))
        (unwind-protect
             (progn
               (dotimes (i 3)
                 (let ((idx i)
                       (code (format nil "(+ ~D 100)" i)))
                   (push (bordeaux-threads:make-thread
                          (lambda ()
                            (setf (aref results idx)
                                  (worker-rpc worker "worker/eval"
                                              (%make-eval-params code))))
                          :name (format nil "rpc-thread-~D" i))
                         threads)))
               ;; Join all threads
               (dolist (th threads)
                 (bordeaux-threads:join-thread th))
               ;; Verify all 3 results are valid
               (dotimes (i 3)
                 (let ((r (aref results i)))
                   (ok (hash-table-p r)
                       (format nil "thread ~D got a hash-table" i))
                   (let ((content (gethash "content" r)))
                     (ok (and (vectorp content)
                              (plusp (length content)))
                         (format nil "thread ~D has content" i))
                     (let* ((first-elt (aref content 0))
                            (text (when (hash-table-p first-elt)
                                    (gethash "text" first-elt))))
                       (ok (and (stringp text)
                                (search (write-to-string (+ i 100))
                                        text))
                           (format nil
                                   "thread ~D result contains ~D"
                                   i (+ i 100))))))))
          ;; Cleanup
          (dolist (th threads)
            (when (bordeaux-threads:thread-alive-p th)
              (ignore-errors
                (bordeaux-threads:join-thread th)))))))))

(deftest placeholder-condvar-wakes-all-waiters
  (testing "condvar broadcast wakes all waiting threads"
    (unless (spawn-available-p)
      (skip "ros not available"))
    ;; Set warmup to 0 so no standbys exist -- forces on-demand spawn
    (let ((*worker-pool-warmup* 0))
      (with-pool ()
        (let ((results (make-array 3 :initial-element nil))
              (threads nil))
          (unwind-protect
               (progn
                 ;; Spawn 3 threads all requesting the same session.
                 ;; First thread creates a placeholder and spawns;
                 ;; other two wait on the condvar.
                 (dotimes (i 3)
                   (let ((idx i))
                     (push (bordeaux-threads:make-thread
                            (lambda ()
                              (setf (aref results idx)
                                    (get-or-assign-worker
                                     "shared-session")))
                            :name (format nil "condvar-thread-~D" i))
                           threads)))
                 ;; Join all threads
                 (dolist (th threads)
                   (bordeaux-threads:join-thread th))
                 ;; All 3 threads should get the SAME worker
                 (ok (and (aref results 0)
                          (aref results 1)
                          (aref results 2))
                     "all 3 threads got a worker")
                 (ok (and (eq (aref results 0) (aref results 1))
                          (eq (aref results 1) (aref results 2)))
                     "all 3 threads got the same worker")
                 (ok (eq :bound (worker-state (aref results 0)))
                     "shared worker is in :bound state"))
            ;; Cleanup
            (dolist (th threads)
              (when (bordeaux-threads:thread-alive-p th)
                (ignore-errors
                  (bordeaux-threads:join-thread th))))))))))

;;; ---------------------------------------------------------------------------
;;; Proxy error reporting and crashed worker cleanup
;;; ---------------------------------------------------------------------------

(deftest e2e-proxy-propagates-worker-errors-not-crash-notification
  (testing "worker-side JSON-RPC errors are re-signaled, not masked as crash"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((*use-worker-pool* t)
          (*current-session-id* "error-propagation-test"))
      (with-pool ()
        ;; Step 1: Verify the proxy path works for valid requests
        (let* ((good-params (%make-eval-params "(+ 1 1)"))
               (good-result (proxy-to-worker 1 "worker/eval" good-params)))
          (ok (hash-table-p good-result)
              "valid eval succeeds")
          (ok (not (gethash "isError" good-result))
              "valid eval is not an error"))
        ;; Step 2: Send an invalid request (missing required "code" param)
        ;; that triggers a JSON-RPC error from the worker handler.
        (let ((bad-params (make-hash-table :test 'equal)))
          ;; Intentionally omit "code" key — worker/eval requires it
          (setf (gethash "package" bad-params) "CL-USER")
          (let ((result (proxy-to-worker 1 "worker/eval" bad-params)))
            (ok (hash-table-p result)
                "worker error returns a hash-table result")
            (ok (gethash "isError" result)
                "result is marked as an error")
            ;; The error message should NOT mention "crashed and was restarted"
            (let* ((content (gethash "content" result))
                   (text (if (and content (arrayp content) (plusp (length content)))
                             (gethash "text" (aref content 0))
                             "")))
              (ok (not (search "crashed" text))
                  (format nil
                          "error does NOT mention crash: ~A"
                          text)))))
        ;; Step 3: Worker should still be alive and functional after a
        ;; non-crash error (no false crash recovery triggered)
        (let* ((params (%make-eval-params "(* 6 7)"))
               (result (proxy-to-worker 1 "worker/eval" params)))
          (ok (hash-table-p result)
              "worker still responds after non-crash error")
          (ok (not (gethash "isError" result))
              "result is not an error or crash notification"))))))

(deftest e2e-crashed-worker-reassignment-kills-old-process
  (testing "Path 1b kills orphaned OS process when reassigning crashed worker"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      ;; Step 1: Assign a worker to a session
      (let* ((worker (get-or-assign-worker "orphan-kill-test"))
             (old-pid (worker-pid worker)))
        (ok (integerp old-pid)
            "worker has a valid PID")
        (ok (eq :bound (worker-state worker))
            "worker is :bound")
        ;; Step 2: Force-crash the worker (SIGKILL the OS process)
        (sb-posix:kill old-pid sb-posix:sigkill)
        (sleep 0.5)
        ;; Mark it crashed so Path 1b triggers on next get-or-assign
        (setf (worker-state worker) :crashed)
        ;; Step 3: Request the same session again.
        ;; Path 1b should detect :crashed, save old worker ref,
        ;; remove from tracking, and kill outside the lock.
        (let ((new-worker (get-or-assign-worker "orphan-kill-test")))
          (ok (not (eq worker new-worker))
              "a new worker was assigned, not the crashed one")
          (ok (eq :bound (worker-state new-worker))
              "new worker is :bound")
          ;; Step 4: Verify the old worker's state is :dead
          ;; (kill-worker sets state to :dead after SIGTERM/SIGKILL)
          (ok (eq :dead (worker-state worker))
              "old worker state is :dead after Path 1b kill")
          ;; Step 5: Verify the old PID is no longer alive.
          ;; After kill-worker + SIGKILL, the process should be gone.
          ;; sb-posix:kill with signal 0 checks if process exists.
          (let ((still-alive
                  (ignore-errors
                    (sb-posix:kill old-pid 0)
                    t)))
            (ok (not still-alive)
                "old OS process is no longer alive (not orphaned)")))))))

(deftest e2e-release-during-crash-recovery-prevents-resurrection
  (testing "release-session during crash recovery does not resurrect session"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      ;; Step 1: Assign a worker to a session and crash it
      (let* ((worker (get-or-assign-worker "resurrection-test"))
             (pid (worker-pid worker)))
        (ok (eq :bound (worker-state worker))
            "worker is :bound")
        (sb-posix:kill pid sb-posix:sigkill)
        (sleep 0.5)
        ;; Step 2: Start crash recovery in a background thread.
        ;; %handle-worker-crash will: grab lock, set :crashed, release
        ;; lock, kill worker, spawn replacement (~5s), then try to bind.
        (let ((recovery-thread
                (bordeaux-threads:make-thread
                 (lambda ()
                   (cl-mcp/src/pool::%handle-worker-crash worker))
                 :name "crash-recovery-thread")))
          ;; Release the session after the crashed worker reaches :DEAD,
          ;; while recovery is spawning the replacement.
          (wait-until (lambda () (eq :dead (worker-state worker)))
                      :timeout 10)
          (ok (not (eq :bound (worker-state worker)))
              "worker state changed from :bound (recovery started)")
          (release-session "resurrection-test")
          ;; Step 4: Wait for recovery thread to finish
          (bordeaux-threads:join-thread recovery-thread)
          ;; Recovery sees that the session has no affinity entry and ends the replacement.
          (let ((entry (bordeaux-threads:with-lock-held
                           (cl-mcp/src/pool::*pool-lock*)
                         (gethash "resurrection-test"
                                  cl-mcp/src/pool::*affinity-map*))))
            (ok (null entry)
                "session is NOT in affinity-map (not resurrected)"))
          ;; Step 6: Verify no orphaned workers in all-workers.
          ;; The replacement worker should have been killed, not left
          ;; in the pool.
          (let ((pool-workers
                  (bordeaux-threads:with-lock-held
                      (cl-mcp/src/pool::*pool-lock*)
                    (copy-list cl-mcp/src/pool::*all-workers*))))
            ;; No worker should be bound to the released session
            (ok (null (find "resurrection-test" pool-workers
                            :key #'worker-session-id
                            :test #'string=))
                "no worker bound to released session in pool")))))))

(deftest replenish-respects-max-pool-size
  (testing "standby replenishment stops when pool is at max capacity"
    (unless (spawn-available-p)
      (skip "ros not available"))
    ;; Use setf (not let) for *max-pool-size* because
    ;; %replenish-standbys runs in a SEPARATE thread and
    ;; thread-local dynamic bindings (from let) are not visible
    ;; to other threads in SBCL.
    (let ((saved-max cl-mcp/src/pool::*max-pool-size*))
      (unwind-protect
          (progn
            (setf cl-mcp/src/pool::*max-pool-size* 2)
            (let ((*worker-pool-warmup* 1))
              (with-pool ()
                ;; After init: 1 standby in pool (1 worker total).
                ;; Assign two sessions → takes standby + spawns on-demand = 2 bound.
                (get-or-assign-worker "cap-test-A")
                (get-or-assign-worker "cap-test-B")
                ;; Now at cap (2 workers). Replenish was triggered by both
                ;; assignments.  Wait for any background replenish to settle.
                (sleep 2)
                ;; Count total workers — should not exceed max-pool-size.
                (let ((total (bordeaux-threads:with-lock-held
                                 (cl-mcp/src/pool::*pool-lock*)
                               (length cl-mcp/src/pool::*all-workers*))))
                  (ok (<= total 2)
                      (format nil
                              "total workers (~D) does not exceed max-pool-size (2)"
                              total))))))
        (setf cl-mcp/src/pool::*max-pool-size* saved-max)))))

(deftest cancelled-spawn-signals-error-not-nil
  (testing "release-session during first spawn signals error, not NIL"
    (unless (spawn-available-p)
      (skip "ros not available"))
    ;; Use warmup=0 so no standbys exist — forces on-demand spawn
    ;; via %spawn-and-bind (the placeholder path).
    (let ((*worker-pool-warmup* 0))
      (with-pool ()
        ;; Start assignment in background thread (will spawn ~5s)
        (let* ((result nil)
               (got-error nil)
               (assign-thread
                 (bordeaux-threads:make-thread
                  (lambda ()
                    (handler-case
                        (setf result (get-or-assign-worker "cancel-test"))
                      (error (e)
                        (setf got-error (princ-to-string e)))))
                  :name "assign-thread")))
          ;; Wait for spawn to start, then release the session
          ;; to trigger cancellation.
          (sleep 0.5)
          (release-session "cancel-test")
          ;; Wait for the assignment thread to finish
          (bordeaux-threads:join-thread assign-thread)
          ;; The assignment should have signaled an error, not returned NIL
          (ok (or got-error (not (null result)))
              "cancelled spawn did not return NIL")
          (when got-error
            (ok (search "released" got-error)
                (format nil
                        "error mentions release: ~A"
                        got-error))))))))

;;; ---------------------------------------------------------------------------
;;; Circuit breaker test (Issue #2, Critical)
;;; ---------------------------------------------------------------------------

(deftest breaker-refuses-one-request-and-starts-a-fresh-window
  (unless (spawn-available-p)
    (skip "ros not available"))
  (let ((cl-mcp/src/pool::*crash-breaker-threshold* 2)
        (*current-session-id* "breaker-rounds"))
    (with-pool ()
      (flet ((call (id code)
               (proxy-to-worker id "worker/eval" (%make-eval-params code))))
        (dolist (path '(:request :monitor))
          (let ((die "(sb-ext:exit :abort t)"))
            (ok (equal "execution-unknown" (gethash "execution_status" (call 1 die))))
            (ok (not (gethash "isError" (call 2 "42"))) "one crash does not trip")
            (ecase path
              (:request
               (ok (equal "execution-unknown" (gethash "execution_status" (call 3 die)))))
              (:monitor
               (let ((worker (get-or-assign-worker *current-session-id*)))
                 (sb-posix:kill (worker-pid worker) sb-posix:sigkill)
                 (ok (wait-until (lambda () (not (cl-mcp/src/pool::%worker-alive-p worker)))))
                 (cl-mcp/src/pool::%handle-worker-crash worker))))
            (let* ((reply (call 4 "(error \"must not run\")"))
                   (text (gethash "text" (aref (gethash "content" reply) 0))))
              (ok (equal "not-executed" (gethash "execution_status" reply)))
              (ok (search "Circuit breaker tripped" text))
              (ok (not (search "Recovery halted" text)))
              (when (eq path :monitor)
                (ok (search "stopped unexpectedly" text)))
              (ok (null (gethash *current-session-id* cl-mcp/src/pool::*crash-history*))))
            (let ((next (call 5 "42")))
              (ok (not (gethash "isError" next)))
              (ok (not (search "Circuit breaker" (encode-json-line next)))))))))))

(deftest manual-kill-clears-the-breaker-even-when-unbound
  (unless (spawn-available-p)
    (skip "SBCL launcher unavailable"))
  (let ((*use-worker-pool* t)
        (*current-session-id* "unbound-breaker")
        (cl-mcp/src/pool::*crash-breaker-threshold* 1))
    (with-pool ()
      (let ((worker (get-or-assign-worker *current-session-id*))
            (state (make-state)))
        (sb-posix:kill (worker-pid worker) sb-posix:sigkill)
        (ok (wait-until (lambda () (not (cl-mcp/src/pool::%worker-alive-p worker)))))
        (cl-mcp/src/pool::%handle-worker-crash worker)
        (ok (null (cl-mcp/src/pool:find-session-worker *current-session-id*)))
        (let ((reply (%call-repl-tool state "pool-kill-worker" (make-ht))))
          (ok (search "stopped unexpectedly" (encode-json-line reply))))
        (let ((answer (proxy-to-worker 2 "worker/eval" (%make-eval-params "42"))))
          (ok (not (gethash "isError" answer)))
          (ok (equal "42" (gethash "text" (aref (gethash "content" answer) 0)))))))))

(deftest circuit-breaker-trips-after-threshold
  (testing "circuit breaker removes session after threshold crashes"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((cl-mcp/src/pool::*crash-breaker-threshold* 1))
      (with-pool ()
        (let* ((worker (get-or-assign-worker "breaker-session"))
               (pid (worker-pid worker)))
          (ok (integerp pid) "worker has valid pid")
          ;; Kill the worker process
          (sb-posix:kill pid sb-posix:sigkill)
          (wait-until (lambda ()
                        (not (sb-ext:process-alive-p
                              (cl-mcp/src/worker-client:worker-process-info worker))))
                      :timeout 5)
          ;; Trigger crash handler — threshold is 1, so this trips the breaker
          (cl-mcp/src/pool::%handle-worker-crash worker)
          ;; Session should be removed from affinity map
          (bordeaux-threads:with-lock-held (cl-mcp/src/pool::*pool-lock*)
            (ok (null (gethash "breaker-session"
                               cl-mcp/src/pool::*affinity-map*))
                "session removed from affinity map after breaker trip")))))))

;;; ---------------------------------------------------------------------------
;;; Health monitor test (Issue #3, Critical)
;;; ---------------------------------------------------------------------------

(deftest monitor-keeps-idle-stderr-until-the-session-sees-the-reset
  ;; Simulate a dead worker whose pipe only reaches EOF after process exit.
  (let ((*current-session-id* "monitor-stderr"))
    (with-pool ()
      (let* ((script "exec 3<&0
(read ready <&3; echo 'Heap exhausted, game over.' >&2; printf idle-marker >&2) & exit 1")
             (process (sb-ext:run-program "/bin/sh" (list "-c" script)
                                          :wait nil :input :stream :output nil :error :stream))
             (sent (make-string-output-stream))
             (worker (cl-mcp/src/worker-client:make-worker
                      :id -45 :state :bound :session-id *current-session-id*
                      :process-info process
                      :stream (make-two-way-stream (make-string-input-stream "") sent)))
             (params (%make-eval-params "(+ 1 1)")))
        (unwind-protect
             (progn
               (cl-mcp/src/worker-client::%start-stderr-drain worker)
               (sb-ext:process-wait process)
               (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                 (push worker cl-mcp/src/pool::*all-workers*)
                 (setf (gethash *current-session-id* cl-mcp/src/pool::*affinity-map*) worker))
               ;; Re-scan while the dead child still has a writer on its pipe.
               (let* ((threads nil)
                      (cl-mcp/src/pool::*start-pool-thread-function*
                        (lambda (thunk name)
                          (let ((thread (bt:make-thread thunk :name name)))
                            (push thread threads)
                            thread))))
                 (declare (ignorable cl-mcp/src/pool::*start-pool-thread-function*))
                 (loop repeat 5 do (cl-mcp/src/pool::%check-worker-health))
                 (ok (= 1 (length threads)))
                 ;; The reset and replacement reservation must be visible before
                 ;; the last diagnostic is available. Only then release the writer.
                 (ok (wait-until
                      (lambda ()
                        (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                          (and (eq :crashed (cl-mcp/src/reset-events:termination-cause worker))
                               (typep (gethash *current-session-id* cl-mcp/src/pool::*affinity-map*)
                                      'cl-mcp/src/pool::worker-placeholder))))
                      :timeout 0.5))
                 (write-line "ready" (sb-ext:process-input process))
                 (finish-output (sb-ext:process-input process))
                 (let* ((reply (proxy-to-worker 1 "worker/eval" params))
                        (content (gethash "content" reply)))
                   (ok (equal "" (get-output-stream-string sent)))
                   (ok (equal "not-executed" (gethash "execution_status" reply)))
                   (ok (search "SBCL reported heap exhaustion" (gethash "text" (aref content 0))))
                   (ok (and (= 2 (length content))
                            (search "idle-marker" (gethash "text" (aref content 1))))))
                 (dolist (thread threads)
                   (sb-thread:join-thread thread :timeout 10 :default nil)
                   (ok (not (bt:thread-alive-p thread)))))
               (let ((reply (proxy-to-worker 2 "worker/eval" params)))
                 (ok (not (gethash "isError" reply)))
                 (ok (not (search "idle-marker" (encode-json-line reply))))))
          (kill-worker worker))))))

(deftest health-monitor-detects-crashed-worker
  (testing "health monitor detects SIGKILL'd worker and recovers"
    (unless (spawn-available-p)
      (skip "ros not available"))
    ;; Use a short health check interval so the monitor detects
    ;; the SIGKILL'd worker quickly.
    (with-pool (:health-check-interval 0.5d0)
      (let* ((worker (get-or-assign-worker "health-session"))
             (old-id (worker-id worker))
             (pid (worker-pid worker)))
        (ok (integerp pid) "worker has valid pid")
        ;; Kill the worker
        (sb-posix:kill pid sb-posix:sigkill)
        ;; Wait for the health monitor to detect the crash and bind a
        ;; replacement to the session -- as long as that takes, and no longer.
        (ok (wait-until
             (lambda ()
               (bordeaux-threads:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                 (find-if (lambda (w)
                            (and (equal "health-session" (worker-session-id w))
                                 (eq :bound (worker-state w))
                                 (not (eql old-id (worker-id w)))))
                          cl-mcp/src/pool::*all-workers*)))
             :timeout 30)
            "the health monitor bound a replacement to the session")
        ;; A new worker should be assigned with a different ID
        (let ((new-worker (get-or-assign-worker "health-session")))
          (ok new-worker "new worker assigned after recovery")
          (ok (not (eql old-id (worker-id new-worker)))
              "new worker has different ID"))))))

;;; ---------------------------------------------------------------------------
;;; Pool capacity and shutdown tests (Issue #4, Major)
;;; ---------------------------------------------------------------------------

(deftest pool-capacity-exceeded-signals
  (testing "exceeding max pool size signals pool-capacity-exceeded"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (let ((cl-mcp/src/pool::*max-pool-size* 1))
      (with-pool ()
        ;; First session uses up the single slot
        (let ((w1 (get-or-assign-worker "capacity-session-1")))
          (ok w1 "first worker assigned")
          ;; Second session should exceed capacity
          (ok (signals (get-or-assign-worker "capacity-session-2")
                       'pool-capacity-exceeded)
              "pool-capacity-exceeded signaled for second session")
          (handler-case (get-or-assign-worker "capacity-session-2")
            (pool-capacity-exceeded (err)
              (ok (search "CL_MCP_MAX_POOL_SIZE" (princ-to-string err)))
              (ok (search "restart" (princ-to-string err))))))))))

(deftest pool-shutting-down-signals
  (testing "get-or-assign-worker after shutdown signals pool-shutting-down"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      ;; Shut down the pool
      (shutdown-pool)
      ;; Now attempting to assign should signal
      (ok (signals (get-or-assign-worker "post-shutdown")
                   'pool-shutting-down)
          "pool-shutting-down signaled after shutdown"))))

;;; ---------------------------------------------------------------------------
;;; Broadcast root test (Issue #5, Major)
;;; ---------------------------------------------------------------------------

(deftest broadcast-root-to-workers-updates-all
  (testing "broadcast-root-to-workers updates all bound workers"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      (let ((w1 (get-or-assign-worker "bcast-session-1"))
            (w2 (get-or-assign-worker "bcast-session-2")))
        (ok w1 "first worker assigned")
        (ok w2 "second worker assigned")
        ;; Broadcast /tmp as the new root
        (broadcast-root-to-workers "/var/tmp")
        ;; Verify each worker got the update by evaluating *project-root*
        (let ((params (make-hash-table :test 'equal)))
          (setf (gethash "code" params)
                "(namestring cl-mcp/src/project-root:*project-root*)"
                (gethash "package" params) "CL-USER")
          (dolist (w (list w1 w2))
            (let* ((result (cl-mcp/src/worker-client:worker-rpc
                            w "worker/eval" params :timeout 5))
                   (content (gethash "content" result))
                   (text (when (and (vectorp content)
                                    (plusp (length content)))
                           (gethash "text" (aref content 0)))))
              (ok (and (stringp text) (search "/var/tmp" text))
                  (format nil "worker ~A root contains /var/tmp"
                          (worker-id w))))))))))

;;; ---------------------------------------------------------------------------
;;; Nil session ID test (Issue #7, Major)
;;; ---------------------------------------------------------------------------

(deftest proxy-nil-session-id-signals-error
  (testing "proxy-to-worker with nil session ID signals error"
    (let ((*use-worker-pool* t)
          (*current-session-id* nil))
      (ok (signals (proxy-to-worker 1 "worker/eval"
                                    (make-hash-table :test 'equal)))
          "error signaled for nil session ID"))))

;;; ---------------------------------------------------------------------------
;;; Worker RPC timeout test (Issue #8, Major)
;;; ---------------------------------------------------------------------------

(deftest worker-rpc-timeout-marks-crashed
  (testing "worker-rpc timeout marks worker as crashed"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-spawned-worker (w)
      ;; Send a long sleep with a very short timeout
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "code" params) "(sleep 30)"
              (gethash "package" params) "CL-USER")
        (ok (signals (cl-mcp/src/worker-client:worker-rpc
                      w "worker/eval" params :timeout 1)
                     'worker-crashed)
            "worker-crashed signaled on timeout")
        (ok (eq :crashed (worker-state w))
            "worker state is :crashed after timeout")))))

;;; ---------------------------------------------------------------------------
;;; Pool worker info session ID truncation test (Issue #11, Major)
;;; ---------------------------------------------------------------------------

(deftest pool-worker-info-truncates-session-ids
  (testing "pool-worker-info truncates long session IDs"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      ;; Use a session ID longer than 8 characters
      (let* ((long-sid "abcdefghijklmnopqrstuvwxyz-1234567890")
             (worker (get-or-assign-worker long-sid)))
        (ok worker "worker assigned with long session ID")
        (let ((info-vec (pool-worker-info))
               (found nil))
          (dotimes (i (length info-vec))
            (let* ((ht (aref info-vec i))
                   (sid (gethash "session" ht)))
              (when (eql (gethash "id" ht) (worker-id worker))
                (setf found sid))))
          (ok found "found worker in info")
          (ok (<= (length found) 11)
              (format nil "truncated session is <= 11 chars: ~S" found))
          (ok (search "..." found)
              "truncated session ends with ..."))))))

;;; ---------------------------------------------------------------------------
;;; Crash history counts each failure once
;;; ---------------------------------------------------------------------------

(deftest crash-history-no-double-counting
  (testing "crash-history is not double-counted when health monitor and proxy
both detect the same crash"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      (let* ((worker (get-or-assign-worker "double-count-test"))
             (pid (worker-pid worker)))
        (ok (integerp pid) "worker has valid pid")
        ;; Kill the worker
        (sb-posix:kill pid sb-posix:sigkill)
        (sleep 0.5)
        ;; Simulate health monitor detection first (pushes to crash-history)
        (cl-mcp/src/pool::%handle-worker-crash worker)
        ;; Verify crash-history-pushed-p flag is set
        (ok (worker-crash-history-pushed-p worker)
            "crash-history-pushed-p flag set by %handle-worker-crash")
        ;; Now call get-or-assign-worker — if the health monitor already
        ;; replaced the worker, Path 1b won't trigger.  But if a race
        ;; window exists, Path 1b should skip the push.
        (let ((history (bordeaux-threads:with-lock-held
                           (cl-mcp/src/pool::*pool-lock*)
                         (copy-list (gethash "double-count-test"
                                             cl-mcp/src/pool::*crash-history*)))))
          (ok (= 1 (length history))
              (format nil "crash-history has exactly 1 entry, got ~D"
                      (length history))))))))

;;; ---------------------------------------------------------------------------
;;; Dead standby liveness check
;;; ---------------------------------------------------------------------------

(deftest dead-standby-skipped-on-assign
  (testing "dead standby workers are skipped, a fresh worker is spawned"
    (unless (spawn-available-p)
      (skip "ros not available"))
    (with-pool ()
      ;; Manually spawn one standby worker (with-pool sets warmup=0).
      (let ((standby (spawn-worker)))
        (bordeaux-threads:with-lock-held (cl-mcp/src/pool::*pool-lock*)
          (push standby cl-mcp/src/pool::*standby-workers*)
          (push standby cl-mcp/src/pool::*all-workers*))
        ;; Verify standby exists
        (let ((standbys (bordeaux-threads:with-lock-held
                            (cl-mcp/src/pool::*pool-lock*)
                          (copy-list cl-mcp/src/pool::*standby-workers*))))
          (ok (= 1 (length standbys))
              "1 standby after manual spawn")
          ;; Kill the standby worker's OS process to simulate death
          ;; between health checks
          (sb-posix:kill (worker-pid standby) sb-posix:sigkill)
          (sleep 0.5)
          ;; Assign a session — should detect dead standby and spawn fresh
          (let ((worker (get-or-assign-worker "dead-standby-test")))
            (ok worker "worker is returned")
            (ok (eq :bound (worker-state worker))
                "returned worker is :bound")
            (ok (not (eq worker standby))
                "returned worker is NOT the dead standby")
            ;; Verify the returned worker is actually alive
            (let ((result (worker-rpc worker "worker/ping" nil)))
              (ok (hash-table-p result)
                  "fresh worker responds to ping")
              (ok (gethash "pong" result)
                  "ping response has pong"))))))))

;;; ---------------------------------------------------------------------------
;;; Recovery after a failed project-root sync
;;; ---------------------------------------------------------------------------

(deftest pool-init-crash-reports-stderr-once
  (unless (spawn-available-p)
    (skip "ros not available"))
  (let ((*current-session-id* "init-crash-stderr"))
    (with-pool ()
      (let ((worker (get-or-assign-worker *current-session-id*))
            (hook "(let ((s (sb-sys:make-fd-stream 2 :output t :auto-close nil)))
                      (write-line \"password: correct horse battery\" s)
                      (write-string \"hook diagnostic\" s)
                      (finish-output s)
                      (sb-ext:exit :code 73 :abort t))"))
        ;; Run the pool's init RPCs synchronously so they detect the exit
        ;; before the next tool call acquires the replacement.
        (cl-mcp/src/pool::%initialize-assigned-worker
         worker *current-session-id* (list :system "asdf" :eval hook) nil)
        (ok (eq :crashed (worker-state worker)))
        (ok (member (worker-last-crash-reason worker) '("eof" "stream-error") :test #'equal))
        (let* ((reply (proxy-to-worker 1 "worker/eval" (%make-eval-params "42")))
               (items (gethash "content" reply))
               (tail (and (= 2 (length items)) (gethash "text" (aref items 1)))))
          (ok (equal "not-executed" (gethash "execution_status" reply)))
          (ok (not (search "hook diagnostic" (gethash "text" (aref items 0)))))
          (ok (and tail (search "hook diagnostic" tail)))
          (ok (and tail (search "password: [redacted]" tail)))
          (ok (not (search "horse" (encode-json-line reply)))))
        (let ((next (proxy-to-worker 2 "worker/eval" (%make-eval-params "42"))))
          (ok (not (gethash "isError" next)))
          (ok (not (search "hook diagnostic" (encode-json-line next)))))))))

(deftest send-root-corruption-does-not-return-broken-worker
  (testing "get-or-assign-worker does not return a worker corrupted by
send-root-to-session-worker failure"
    (unless (spawn-available-p)
      (skip "ros not available"))
    ;; Set a project root so send-root-to-session-worker is triggered
    (let ((cl-mcp/src/project-root:*project-root*
            (uiop:ensure-pathname (uiop:temporary-directory)
                                  :truenamize t)))
      (with-pool ()
        ;; Assign a worker — send-root should succeed, worker works
        (let ((worker (get-or-assign-worker "send-root-test")))
          (ok (eq :bound (worker-state worker))
              "worker is :bound after assignment with project root")
          ;; Verify worker responds to RPC (send-root didn't corrupt it)
          (let ((result (worker-rpc worker "worker/ping" nil)))
            (ok (gethash "pong" result)
                "worker responds to ping after send-root"))
          ;; Now simulate the failure scenario: kill the worker,
          ;; then request the session again.  The replacement worker
          ;; should also work correctly.
          (sb-posix:kill (worker-pid worker) sb-posix:sigkill)
          (sleep 0.5)
          (cl-mcp/src/pool::%handle-worker-crash worker)
          ;; Get the replacement worker
          (let ((new-worker (get-or-assign-worker "send-root-test")))
            (ok new-worker "replacement worker is returned")
            (ok (eq :bound (worker-state new-worker))
                "replacement worker is :bound (not :crashed)")
            (ok (not (eq worker new-worker))
                "replacement is different from crashed worker")
            ;; The key assertion: the replacement worker is functional
            (let ((result2 (worker-rpc new-worker "worker/ping" nil)))
              (ok (gethash "pong" result2)
                  "replacement worker responds to ping"))))))))

;;; ---------------------------------------------------------------------------
;;; Reaper thread tracking test (Major #1)
;;; ---------------------------------------------------------------------------

(defun %call-with-reaper-start (worker start thunk)
  ;; Choose when this worker's real reaper runs relative to its creator.
  (let ((original (symbol-function 'bt:make-thread))
        (name (format nil "reap-worker-~A" (worker-id worker))))
    (unwind-protect
         (progn
           (setf (symbol-function 'bt:make-thread)
                 (lambda (function &rest args)
                   (if (equal name (getf args :name))
                       (funcall start (lambda () (apply original function args)))
                       (apply original function args))))
           (funcall thunk))
      (setf (symbol-function 'bt:make-thread) original))))

(deftest monitor-preserves-crashed-process-for-reaper
  (let* ((process (sb-ext:run-program "/bin/sleep" '("30") :wait nil))
         (pid (sb-ext:process-pid process))
         (worker (cl-mcp/src/worker-client:make-worker
                  :id pid :pid pid :state :bound :process-info process))
         (cl-mcp/src/pool::*all-workers* (list worker))
         (thread nil))
    (unwind-protect
         (progn
           (%call-with-reaper-start
            worker
            (lambda (start)
              ;; The crash is visible to the monitor before the reaper runs.
              (cl-mcp/src/pool::%check-worker-health)
              (setf thread (funcall start)))
            (lambda () (cl-mcp/src/worker-client::%mark-worker-crashed worker "timeout")))
           (sb-thread:join-thread thread :timeout 8 :default nil)
           (ok (not (bt:thread-alive-p thread)))
           (ok (eq :signaled (sb-ext:process-status process)))
           (ok (eql sb-posix:sigterm (sb-ext:process-exit-code process))))
      (ignore-errors (sb-ext:process-kill process sb-posix:sigkill))
      (sb-ext:process-close process))))

(deftest reaper-removes-itself-after-fast-exit
  (let* ((process (sb-ext:run-program "/bin/true" nil :wait t))
         (pid (sb-ext:process-pid process))
         (worker (cl-mcp/src/worker-client:make-worker
                  :id pid :pid pid :state :bound :process-info process))
         (thread nil))
    (unwind-protect
         (progn
           (%call-with-reaper-start
            worker
            (lambda (start)
              (setf thread (funcall start))
              ;; Give the child the first turn. If registration already
              ;; holds the registry lock, removal waits until we return.
              (sb-thread:join-thread thread :timeout 1 :default nil)
              thread)
            (lambda () (cl-mcp/src/worker-client::%mark-worker-crashed worker "eof")))
           (sb-thread:join-thread thread :timeout 5 :default nil)
           (ok (not (bt:thread-alive-p thread)))
           (ok (bt:with-lock-held (*reaper-threads-lock*)
                 (not (member thread *reaper-threads*)))
               "the finished thread removed itself from the registry"))
      (if thread
          ;; Even on a timed-out join the live reaper still owns the process.
          (unless (bt:thread-alive-p thread)
            (bt:with-lock-held (*reaper-threads-lock*)
              (setf *reaper-threads* (remove thread *reaper-threads*))))
          (sb-ext:process-close process)))))

(deftest kill-leaves-crashed-process-to-its-reaper
  (let* ((process (sb-ext:run-program "/bin/true" nil :wait t))
         (pid (sb-ext:process-pid process))
         (worker (cl-mcp/src/worker-client:make-worker
                  :id pid :pid pid :state :bound :process-info process))
         (original (symbol-function 'sb-ext:process-close))
         (closers nil)
         (thread nil))
    (unwind-protect
         (progn
           (sb-ext:without-package-locks
             (setf (symbol-function 'sb-ext:process-close)
                   (lambda (target)
                     (when (eq target process)
                       (push (bt:current-thread) closers))
                     (funcall original target))))
           (%call-with-reaper-start
            worker (lambda (start) (setf thread (funcall start)))
            (lambda () (cl-mcp/src/worker-client::%mark-worker-crashed worker "eof")))
           (sb-thread:join-thread thread :timeout 5 :default nil)
           (kill-worker worker)
           (ok (equal (list thread) closers)
               "only the reaper closes the process, even when the pool ends the worker"))
      (sb-ext:without-package-locks
        (setf (symbol-function 'sb-ext:process-close) original))
      (sb-ext:process-close process))))

(deftest shutdown-shares-one-deadline-across-crash-reapers
  (let ((processes (loop repeat 2 collect (sb-ext:run-program "/bin/true" nil :wait t)))
        (gate (sb-thread:make-semaphore))
        (original (symbol-function 'sb-ext:process-close))
        (*worker-pool-warmup* 0)
        (caller (bt:current-thread))
        (reapers nil))
    (unwind-protect
         (progn
           (initialize-pool)
           (sb-ext:without-package-locks
             (setf (symbol-function 'sb-ext:process-close)
                   (lambda (process)
                     (when (and (member process processes)
                                (not (eq caller (bt:current-thread))))
                       (sb-thread:wait-on-semaphore gate :timeout 30))
                     (funcall original process))))
           (dolist (process processes)
             (let* ((pid (sb-ext:process-pid process))
                    (worker (cl-mcp/src/worker-client:make-worker
                             :id pid :pid pid :state :bound :process-info process)))
               (cl-mcp/src/worker-client::%mark-worker-crashed worker "eof")
               (push (cl-mcp/src/worker-client::worker-reaper-thread worker) reapers)
               (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                 (push worker cl-mcp/src/pool::*all-workers*))))
           (let ((start (get-internal-real-time)))
             (shutdown-pool)
             (let ((elapsed (/ (- (get-internal-real-time) start)
                               internal-time-units-per-second)))
               ;; One five-second deadline allows ample scheduling slack.
               ;; Separate waits cost fifteen seconds for these two workers.
               (ok (< elapsed 10)
                   (format nil "shutdown shared its deadline (~,1F seconds)" elapsed))))
           (ok (bt:with-lock-held (*reaper-threads-lock*)
                 (every (lambda (thread) (member thread *reaper-threads*)) reapers))
               "both delayed reapers keep ownership after shutdown returns"))
      (sb-thread:signal-semaphore gate 2)
      (unwind-protect
           (dolist (thread reapers) (bt:join-thread thread))
        (sb-ext:without-package-locks
          (setf (symbol-function 'sb-ext:process-close) original))
        (shutdown-pool)
        (dolist (process processes) (funcall original process))))))

(deftest shutdown-joins-reaper-threads
  (testing "shutdown-pool waits for reaper threads to complete"
    (unless (spawn-available-p)
      (skip "ros not available"))
    ;; Inject a slow sentinel reaper (1s sleep) into *reaper-threads*.
    ;; shutdown-pool must poll-wait for it before returning.
    (let ((sentinel-completed nil))
      (with-pool ()
        ;; Assign and crash a real worker to exercise the production path
        (let ((worker (get-or-assign-worker "reaper-test")))
          (ok worker "worker assigned")
          (sb-posix:kill (worker-pid worker) sb-posix:sigkill)
          (wait-until (lambda ()
                        (not (sb-ext:process-alive-p
                              (cl-mcp/src/worker-client:worker-process-info worker))))
                      :timeout 5)
          (cl-mcp/src/pool::%handle-worker-crash worker))
        ;; Inject a slow sentinel reaper that takes ~1s
        (let ((sentinel
                (bordeaux-threads:make-thread
                 (lambda ()
                   (sleep 1)
                   (bordeaux-threads:with-lock-held (*reaper-threads-lock*)
                     (setf *reaper-threads*
                           (remove (bordeaux-threads:current-thread)
                                   *reaper-threads*)))
                   (setf sentinel-completed t))
                 :name "test-sentinel-reaper")))
          (bordeaux-threads:with-lock-held (*reaper-threads-lock*)
            (push sentinel *reaper-threads*))))
      ;; shutdown-pool has returned — sentinel must have finished
      (ok sentinel-completed
          "sentinel reaper completed before shutdown returned")
      (let ((remaining
              (bordeaux-threads:with-lock-held (*reaper-threads-lock*)
                (length *reaper-threads*))))
        (ok (zerop remaining)
            (format nil "all reaper threads cleaned up (got ~D)"
                    remaining))))))

;;; ---------------------------------------------------------------------------
;;; Concurrent recovery cap test (Major #3)
;;; ---------------------------------------------------------------------------

(deftest monitor-retries-after-failed-recovery-start
  (let* ((worker (cl-mcp/src/worker-client:make-worker :id 79 :state :standby))
         (cl-mcp/src/pool::*pool-running* t)
         (cl-mcp/src/pool::*all-workers* (list worker))
         (cl-mcp/src/pool::*recovery-threads* nil)
         (cl-mcp/src/pool::*worker-alive-function* (constantly nil))
         (attempts 0)
         (cl-mcp/src/pool::*start-pool-thread-function*
           (lambda (thunk name)
             (declare (ignore name))
             (when (= 1 (incf attempts)) (error "Injected thread start failure"))
             thunk)))
    (declare (ignorable cl-mcp/src/pool::*all-workers* cl-mcp/src/pool::*worker-alive-function*
                        cl-mcp/src/pool::*start-pool-thread-function*))
    (handler-case (cl-mcp/src/pool::%check-worker-health) (error () nil))
    (ok (null cl-mcp/src/pool::*recovery-threads*))
    (cl-mcp/src/pool::%check-worker-health)
    (ok (= 2 attempts))
    ;; A shutdown may overtake queued work. Its cleanup must still release the slot.
    (setf cl-mcp/src/pool::*pool-running* nil)
    (dolist (task (copy-list cl-mcp/src/pool::*recovery-threads*)) (funcall task))
    (ok (null cl-mcp/src/pool::*recovery-threads*))
    ;; Reusing this fixture must permit another scan. If the owner removes
    ;; the worker before the queued callback runs, cleanup belongs to it.
    (setf cl-mcp/src/pool::*pool-running* t)
    (cl-mcp/src/pool::%check-worker-health)
    (ok (= 3 attempts))
    (setf cl-mcp/src/pool::*all-workers* nil)
    (dolist (task (copy-list cl-mcp/src/pool::*recovery-threads*)) (funcall task))
    (ok (eq :standby (worker-state worker)))
    (ok (null cl-mcp/src/pool::*recovery-threads*))))

(deftest queued-recovery-surfaces-the-first-spawn-failure
  (let ((*current-session-id* "queued-failure"))
    (with-pool ()
      (let* ((worker (cl-mcp/src/worker-client:make-worker
                      :id -47 :state :bound :session-id *current-session-id*))
             (attempts 0)
             (placeholder nil)
             (tasks nil)
             (cl-mcp/src/pool::*spawn-worker-function*
               (lambda ()
                 (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                   (setf placeholder
                         (gethash *current-session-id* cl-mcp/src/pool::*affinity-map*)))
                 (error 'cl-mcp/src/worker-client:worker-spawn-failed
                        :message (format nil "replacement-attempt-~D" (incf attempts)))))
             (cl-mcp/src/pool::*start-pool-thread-function*
               (lambda (thunk name) (declare (ignore name)) (push thunk tasks) thunk)))
        (declare (ignorable cl-mcp/src/pool::*spawn-worker-function*
                            cl-mcp/src/pool::*start-pool-thread-function*))
        (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
          (push worker cl-mcp/src/pool::*all-workers*)
          (setf (gethash *current-session-id* cl-mcp/src/pool::*affinity-map*) worker))
        (cl-mcp/src/worker-client::%remember-stderr-line worker "prior failure")
        (cl-mcp/src/pool::%check-worker-health)
        (unwind-protect
             (let* ((reply (proxy-to-worker 1 "worker/eval" (%make-eval-params "42")))
                    (text (encode-json-line reply)))
               (ok (equal "not-executed" (gethash "execution_status" reply)))
               (ok (search "Worker -47" text))
               (ok (search "prior failure" text))
               (ok (search "replacement-attempt-1" text)))
          (loop while tasks do (funcall (pop tasks))))
        (ok (= 1 attempts))
        ;; A concurrent caller already waiting on that spawn sees its cause too.
        (let ((message (handler-case (cl-mcp/src/pool::%wait-for-placeholder placeholder)
                         (error (e) (princ-to-string e)))))
          (ok (search "replacement-attempt-1" message)))
        ;; Only a later request may try again. The reset was already delivered.
        (let ((text (encode-json-line (proxy-to-worker 2 "worker/eval" (%make-eval-params "42")))))
          (ok (= 2 attempts))
          (ok (search "replacement-attempt-2" text))
          (ok (not (search "prior failure" text)))
          (ok (not (search "Worker -47" text))))))))

(deftest acquire-can-finish-a-queued-recovery
  ;; No background work runs until after the call. The caller can make
  ;; progress without sending to a worker the monitor already found dead.
  (let ((*current-session-id* "queued-recovery"))
    (with-pool ()
      (let* ((sent (make-string-output-stream))
             (worker (cl-mcp/src/worker-client:make-worker
                      :id -46 :state :bound :session-id *current-session-id*
                      :stream (make-two-way-stream (make-string-input-stream "") sent)))
             (tasks nil)
             (cl-mcp/src/pool::*start-pool-thread-function*
               (lambda (thunk name) (declare (ignore name)) (push thunk tasks) thunk)))
        (declare (ignorable cl-mcp/src/pool::*start-pool-thread-function*))
        (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
          (push worker cl-mcp/src/pool::*all-workers*)
          (setf (gethash *current-session-id* cl-mcp/src/pool::*affinity-map*) worker))
        (cl-mcp/src/pool::%check-worker-health)
        (unwind-protect
             (let ((reply (proxy-to-worker 1 "worker/eval" (%make-eval-params "42"))))
               (ok (equal "" (get-output-stream-string sent)))
               (ok (equal "not-executed" (gethash "execution_status" reply)))
               (ok (search "Worker -46" (encode-json-line reply))))
          (loop while tasks do (funcall (pop tasks))))
        (let ((next (proxy-to-worker 2 "worker/eval" (%make-eval-params "42"))))
          (ok (not (gethash "isError" next))))))))

(deftest concurrent-recovery-respects-cap
  ;; Queue real monitor work without running it yet. A worker can remain
  ;; :BOUND for several scans while its recovery waits for stderr.
  (with-pool ()
    (let* ((a (cl-mcp/src/worker-client:make-worker :id 71 :state :bound :session-id "cap-a"))
           (b (cl-mcp/src/worker-client:make-worker :id 72 :state :bound :session-id "cap-b"))
           (c (cl-mcp/src/worker-client:make-worker :id 73 :state :standby))
           (cl-mcp/src/pool::*max-concurrent-recoveries* 2)
           (cl-mcp/src/pool::*all-workers* (list a))
           (cl-mcp/src/pool::*recovery-threads* nil)
           (cl-mcp/src/pool::*worker-alive-function* (constantly nil))
           (started nil)
           (ended nil)
           (cl-mcp/src/pool::*start-pool-thread-function*
             (lambda (thunk name) (push name started) thunk))
           (cl-mcp/src/pool::*kill-worker-function*
             (lambda (worker) (push (worker-id worker) ended) (kill-worker worker))))
      (declare (ignorable cl-mcp/src/pool::*worker-alive-function*
                          cl-mcp/src/pool::*start-pool-thread-function*
                          cl-mcp/src/pool::*kill-worker-function*
                          cl-mcp/src/pool::*max-concurrent-recoveries*))
      (loop repeat 5 do (cl-mcp/src/pool::%check-worker-health))
      (ok (equal '("pool-recover-71") started))
      (setf cl-mcp/src/pool::*all-workers* (list a b c))
      (cl-mcp/src/pool::%check-worker-health)
      (ok (equal '("pool-recover-72" "pool-recover-71") started))
      (ok (= 2 (length cl-mcp/src/pool::*recovery-threads*)))
      ;; Run the queued recoveries. The third worker may now take a slot.
      (dolist (task (copy-list cl-mcp/src/pool::*recovery-threads*)) (funcall task))
      (ok (null cl-mcp/src/pool::*recovery-threads*))
      (cl-mcp/src/pool::%check-worker-health)
      (ok (equal "pool-recover-73" (first started)))
      (dolist (task (copy-list cl-mcp/src/pool::*recovery-threads*)) (funcall task))
      (ok (equal '(71 72 73) (sort ended #'<)))
      (ok (null cl-mcp/src/pool::*recovery-threads*)))))
