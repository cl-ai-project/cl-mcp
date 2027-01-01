;;;; tests/pool-init-config-test.lisp
;;;;
;;;; Tests for parent-side worker-init-hook config parsing, env denylist,
;;;; ownership election, and crash-breaker isolation.

(defpackage #:cl-mcp/tests/pool-init-config-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/tests/test-helpers
                #:call-with-late-warning-project #:spawn-available-p #:with-pool)
  (:import-from #:cl-mcp/src/project-root)
  (:import-from #:cl-mcp/src/proxy)
  (:import-from #:cl-mcp/src/reset-events)
  (:import-from #:cl-mcp/src/state)
  (:import-from #:cl-mcp/src/protocol
                #:make-state #:initialized-p #:protocol-version #:process-json-message)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht #:text-content)
  (:import-from #:cl-mcp/src/pool
                #:*worker-init-config*)
  (:import-from #:cl-mcp/src/worker-client
                #:make-worker #:spawn-worker #:kill-worker
                #:worker-init-state #:worker-init-error
                #:worker-session-id #:worker-state #:worker-rpc #:worker-id))

(in-package #:cl-mcp/tests/pool-init-config-test)

(defun %with-env (bindings thunk)
  "Set env BINDINGS ((name . value) ...) for the duration of THUNK, then
restore.  A NIL value unsets the variable."
  (let ((saved (loop for (name . nil) in bindings
                     collect (cons name (uiop:getenv name)))))
    (unwind-protect
         (progn
           (loop for (name . value) in bindings
                 do (if value (setf (uiop/os:getenv name) value)
                        (sb-posix:unsetenv name)))
           (funcall thunk))
      (loop for (name . value) in saved
            do (if value (setf (uiop/os:getenv name) value)
                   (sb-posix:unsetenv name))))))

(deftest parse-worker-init-config
  (testing "config is nil when SYSTEM is unset, populated when set"
    (%with-env '(("MCP_WORKER_INIT_SYSTEM" . nil))
      (lambda ()
        (ok (null (cl-mcp/src/pool::%parse-worker-init-config))
            "no SYSTEM => nil config")))
    (%with-env '(("MCP_WORKER_INIT_SYSTEM" . "recurya/dev")
                 ("MCP_WORKER_INIT_ENTRY" . "recurya/dev:start-dev-runtime!")
                 ("MCP_WORKER_INIT_MAX_FAILURES" . "1")
                 ("MCP_WORKER_INIT_DEPENDENCY_WARNINGS" . "warn"))
      (lambda ()
        (let ((cfg (cl-mcp/src/pool::%parse-worker-init-config)))
          (ok cfg "config present")
          (ok (equal "warn" (gethash "dependency_warnings" (cl-mcp/src/pool::%init-params cfg))))
          (ok (string= (getf cfg :system) "recurya/dev") "system parsed")
          (ok (string= (getf cfg :entry) "recurya/dev:start-dev-runtime!")
              "entry parsed")
          (ok (eql (getf cfg :max-failures) 1) "max-failures parsed"))))))

(deftest init-vars-are-denylisted
  (testing "MCP_WORKER_INIT_* are excluded from inherited worker env"
    (let ((denylist cl-mcp/src/worker-client::*worker-env-denylist*))
      (ok (member "MCP_WORKER_INIT_SYSTEM" denylist :test #'string=)
          "SYSTEM denylisted")
      (ok (member "MCP_WORKER_INIT_ENTRY" denylist :test #'string=)
          "ENTRY denylisted")
      (ok (member "MCP_WORKER_INIT_EVAL" denylist :test #'string=)
          "EVAL denylisted")
      (ok (member "MCP_WORKER_INIT_WAIT_SECONDS" denylist :test #'string=)
          "the wait limit is for the parent"))))

(deftest per-worker-init-wait-config
  (dolist (case '((nil 45) ("0" 0) ("2" 2) ("-1" 45) ("bad" 45)))
    (%with-env `(("MCP_WORKER_INIT_SYSTEM" . "asdf")
                 ("MCP_WORKER_INIT_MODE" . "per-worker")
                 ("MCP_WORKER_INIT_WAIT_SECONDS" . ,(first case)))
      (lambda ()
        (let ((config (handler-bind ((warning #'muffle-warning))
                        (cl-mcp/src/pool::%parse-worker-init-config))))
          (ok (eql (second case) (getf config :wait-seconds))))))))

(defun %init-request (action &optional (seconds 5))
  "Call repl-eval through the proxy with a worker in setup. Only its RPC is fake."
  (cl-mcp/src/proxy::%ensure-cached-bindings)
  (let* ((session "waiting-repl")
         (transport "init-transport")
         (state (make-state))
         (map (make-hash-table :test 'equal))
         (worker (make-worker :id 451 :session-id session :state :bound
                              :init-state (if (eq action :warm) :running :initializing)))
         (cl-mcp/src/state:*current-session-id* session)
         (cl-mcp/src/state:*transport-session-id* transport)
         (cl-mcp/src/proxy:*use-worker-pool* t)
         (cl-mcp/src/pool::*pool-running* t)
         (cl-mcp/src/pool::*affinity-map* map)
         (cl-mcp/src/pool::*worker-alive-function* (constantly t))
         (*worker-init-config* (list :mode "per-worker" :wait-seconds seconds))
         (sends nil) (thread nil) (cancelled nil))
    (setf (gethash session map) worker
          (protocol-version state) "2025-06-18"
          (initialized-p state) t)
    (labels ((transition ()
               (sleep 0.1)
               (if (eq action :cancel)
                   (setf cancelled (cl-mcp/src/proxy:cancel-request 451 transport))
                   (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                     (ecase action
                       (:fail
                        (setf (worker-init-state worker) :failed
                              (worker-init-error worker) "hook failed"))
                       ((:crashed :timeout :retired :killed)
                        ;; Another call has the reset. The monitor may already
                        ;; have advanced the worker from :crashed to :dead.
                        (cl-mcp/src/worker-client:record-worker-termination
                         worker action :owed nil)
                        (setf (worker-state worker) :dead))
                       (:replace
                        (setf (gethash session map) (make-worker :id 452 :state :bound)
                              (worker-init-state worker) :running))
                       (:ready (setf (worker-init-state worker) :running))))))
             (poll (ready-p)
               ;; Start the transition only once the wait clock is running.
               (unless (or thread (member action '(:pending :warm)))
                 (setf thread (bt:make-thread #'transition)))
               (funcall ready-p))
             (acquire (key)
               (let* ((wait cl-mcp/src/proxy::*wait-for-worker-init*)
                      (cl-mcp/src/proxy::*wait-for-worker-init*
                        (lambda (ready-p seconds)
                          (funcall wait (lambda () (poll ready-p)) seconds))))
                 (cl-mcp/src/pool:get-or-assign-worker key)))
             (rpc (target method params &key before-encode before-send after-receive
                         lock-timeout &allow-other-keys)
               (funcall before-encode)
               (when (eq :send (funcall before-send))
                 (push (list (worker-id target) method (gethash "timeout_seconds" params)
                             lock-timeout) sends)
                 (funcall after-receive))
               (make-ht "content" (text-content "17")
                        "structuredContent" (make-ht "outcome" "returned"))))
      (let* ((cl-mcp/src/proxy::%cached-worker-rpc% #'rpc)
             (cl-mcp/src/proxy::%cached-get-or-assign% #'acquire)
             (args (make-ht "code" "17" "timeout_seconds" 0.05d0 "queue_timeout_seconds" 0.01d0))
             (params (make-ht "name" "repl-eval" "arguments" args))
             (call (make-ht "jsonrpc" "2.0" "id" 451 "method" "tools/call" "params" params))
             (reply (unwind-protect
                        (nth-value 1 (process-json-message call state))
                      (when thread (bt:join-thread thread)))))
        (declare (ignorable cl-mcp/src/proxy::%cached-worker-rpc%
                            cl-mcp/src/proxy::%cached-get-or-assign%))
        (values (gethash "result" reply) sends cancelled)))))

(deftest a-first-call-waits-outside-the-queue-and-evaluation-budgets
  (multiple-value-bind (result sends) (%init-request :ready)
    (let ((wait (gethash "init_wait_ms" result))
          (data (gethash "structuredContent" result))
          (content (gethash "content" result)))
      (ok (equal '((451 "worker/eval" 0.05d0 0.01d0)) sends))
      (ok (equal "17" (gethash "text" (elt content 0))))
      (ok (and wait (<= 50 wait 4000)))
      (ok (and wait (eql wait (gethash "init_wait_ms" data))))
      (ok (and (= 2 (length content))
               (search "initialization" (gethash "text" (elt content 1)))))
      (ok (integerp (gethash "queue_wait_ms" data)))))
  (multiple-value-bind (result sends) (%init-request :warm)
    (ok (= 1 (length sends)))
    (ok (not (gethash "init_wait_ms" result)))
    (ok (= 1 (length (gethash "content" result))))))

(deftest an-init-timeout-does-not-run-the-call
  (dolist (limit '(0 1))
    (multiple-value-bind (result sends) (%init-request :pending limit)
      (ok (null sends))
      (ok (equal "not-executed" (gethash "execution_status" result)))
      (ok (search "init=ready" (gethash "text" (elt (gethash "content" result) 0))))
      (let ((wait (gethash "init_wait_ms" result)))
        (ok (if (zerop limit) (null wait) (and wait (<= 950 wait 4000))))))))

(deftest an-owed-reset-does-not-wait-for-its-replacement
  (let ((old (make-worker :id 450 :state :bound :session-id "waiting-repl")))
    (unwind-protect
         (progn
           (cl-mcp/src/worker-client:record-worker-termination old :crashed :reason "eof")
           (multiple-value-bind (result sends) (%init-request :pending 1)
             (let ((text (gethash "text" (elt (gethash "content" result) 0))))
               (ok (null sends))
               (ok (equal "not-executed" (gethash "execution_status" result)))
               (ok (search "Worker 450 stopped unexpectedly" text))
               (ok (search "451 is initializing" text))
               (ok (not (gethash "init_wait_ms" result)))))
           (multiple-value-bind (result sends) (%init-request :warm)
             (ok (= 1 (length sends)))
             (ok (equal "17" (gethash "text" (elt (gethash "content" result) 0))))))
      (cl-mcp/src/reset-events:discard-session-resets "waiting-repl"))))

(deftest a-failed-cancelled-or-replaced-worker-ends-the-wait
  (dolist (case '((:fail "hook failed") (:cancel "cancelled") (:replace "no longer assigned")
                  (:crashed "Lost contact with worker 451.")
                  (:timeout "No response from worker 451.")
                  (:retired "The original worker 451 retired.")
                  (:killed "no longer assigned")))
    (multiple-value-bind (result sends cancelled) (%init-request (first case))
      (ok (null sends))
      (ok (equal "not-executed" (gethash "execution_status" result)))
      (let ((text (gethash "text" (elt (gethash "content" result) 0))))
        (ok (search (second case) text))
        (ok (not (search "waiting-repl" text))))
      (let ((wait (gethash "init_wait_ms" result)))
        (ok (and wait (< wait 4000))))
      (when (eq (first case) :cancel) (ok (eq :marked cancelled))))))

(deftest losing-a-ready-worker-does-not-blame-initialization
  ;; It can die after the first lookup but before the assignment check.
  (dolist (cause '(:crashed :timeout :retired))
    (let ((worker (make-worker :id 453 :state :dead :init-state :running)))
      (cl-mcp/src/worker-client:record-worker-termination worker cause :owed nil)
      (let ((message
              (handler-case
                  (cl-mcp/src/pool::%ensure-assigned-worker-init
                   worker "ready-worker" :require-ready t)
                (error (condition) (princ-to-string condition)))))
        (ok (and message (search "453" message)))
        (ok (not (search "initialization" message :test #'char-equal)))))))

(deftest pool-off-guard-warns
  (testing "%warn-if-init-without-pool warns only when INIT set AND pool disabled"
    (%with-env '(("MCP_WORKER_INIT_SYSTEM" . "recurya/dev"))
      (lambda ()
        (ok (handler-case
                (progn (cl-mcp/src/pool::%warn-if-init-without-pool nil) nil)
              (warning () t))
            "warns when INIT set and pool disabled")
        (ok (handler-case
                (progn (cl-mcp/src/pool::%warn-if-init-without-pool t) t)
              (warning () nil))
            "no warning when pool enabled")))
    (%with-env '(("MCP_WORKER_INIT_SYSTEM" . nil))
      (lambda ()
        (ok (handler-case
                (progn (cl-mcp/src/pool::%warn-if-init-without-pool nil) t)
              (warning () nil))
            "no warning when INIT unset (even with pool disabled)")))))

#+sbcl
(deftest per-worker-pending-returns-without-running-application
  (let* ((session "init-pending")
         (worker (make-worker :id 451 :session-id session :state :bound
                              :init-state :initializing))
         (cl-mcp/src/pool::*pool-running* t)
         (cl-mcp/src/pool::*affinity-map* (make-hash-table :test 'equal))
         (*worker-init-config* '(:mode "per-worker")))
    (setf (gethash session cl-mcp/src/pool::*affinity-map*) worker)
    (let ((message
            (handler-case
                (sb-ext:with-timeout 1
                  (cl-mcp/src/pool:get-or-assign-worker session)
                  "application admitted")
              (sb-ext:timeout () "stuck waiting for init")
              (error (c) (princ-to-string c)))))
      (ok (search "initializing" message))
      (ok (search "451" message))
      (ok (search "init=ready" message)))
    ;; Finish between the last deadline poll and the waiter's return.
    ;; A ready worker may admit the next request, never the expired one.
    (let ((cl-mcp/src/proxy::*wait-for-worker-init*
            (lambda (ready-p seconds)
              (declare (ignore seconds))
              (prog1 (funcall ready-p)
                (setf (worker-init-state worker) :running)))))
      (declare (ignorable cl-mcp/src/proxy::*wait-for-worker-init*))
      (ok (handler-case (progn (cl-mcp/src/pool:get-or-assign-worker session) nil)
            (cl-mcp/src/pool:pool-worker-initializing () t)))
      (ok (eq worker (cl-mcp/src/pool:get-or-assign-worker session))))))

(defun %await-ready-worker (session)
  (loop repeat 600
        do (handler-case (return (cl-mcp/src/pool:get-or-assign-worker session))
             (cl-mcp/src/pool:pool-worker-initializing () (sleep 0.05)))
        finally (error "Worker for ~A did not finish initialization." session)))

(deftest per-worker-readiness
  (if (not (%socket-available-p))
      (rove:skip "socket unavailable")
      (%with-env
       '(("MCP_WORKER_INIT_MODE" . "per-worker")
         ("MCP_WORKER_INIT_SYSTEM" . "asdf")
         ("MCP_WORKER_INIT_ENTRY" . nil)
         ("MCP_WORKER_INIT_WAIT_SECONDS" . nil)
         ("MCP_WORKER_INIT_EVAL" .
          "(progn (sleep 0.4) (defvar *init-count* 0) (incf *init-count*))"))
       (lambda ()
         (let ((cl-mcp/src/pool:*worker-pool-warmup* 0)
               (cl-mcp/src/pool:*max-pool-size* 3))
           (cl-mcp/src/pool:initialize-pool)
           (unwind-protect
                (flet ((acquire (session)
                         (let ((w (%await-ready-worker session))
                               (params (make-hash-table :test 'equal)))
                           (setf (gethash "code" params)
                                 "(and (boundp '*init-count*) *init-count*)")
                           (list (worker-id w)
                                 (gethash "text"
                                          (elt (gethash "content"
                                                        (worker-rpc w "worker/eval" params))
                                               0))))))
                  (let* ((first (bt:make-thread (lambda () (acquire "worker-a"))))
                         (joined nil)
                         (raced (unwind-protect (acquire "worker-a")
                                  (setf joined (bt:join-thread first))))
                         (reply
                           (let ((cl-mcp/src/state:*current-session-id* "worker-b"))
                             (cl-mcp/src/proxy:proxy-to-worker
                              452 "worker/eval" (make-ht "code" "*init-count*"))))
                         (second (acquire "worker-b")))
                    (ok (equal joined raced))
                    (ok (equal "1" (second raced)))
                    (ok (equal "1" (gethash "text" (elt (gethash "content" reply) 0))))
                    (ok (plusp (gethash "init_wait_ms" reply 0)))
                    (ok (equal "1" (second second)))
                    (cl-mcp/src/pool:kill-session-worker "worker-a")
                    (let ((replacement (acquire "worker-a")))
                      (ok (/= (first raced) (first replacement)))
                      (ok (equal "1" (second replacement))))
                    ;; Recovery initializes its replacement before the next request.
                    (cl-mcp/src/pool::%handle-worker-crash
                     (cl-mcp/src/pool:find-session-worker "worker-b"))
                    (let ((recovered
                            (loop repeat 600
                                  for rows = (cl-mcp/src/pool:pool-worker-info)
                                  for row = (find "worker-b" rows :test #'equal
                                                  :key (lambda (r) (gethash "session" r)))
                                  when (and row (equal "running" (gethash "init_state" row)))
                                    return row
                                  do (sleep 0.05))))
                      (ok recovered)
                      (when recovered
                        (ok (/= (first second) (gethash "id" recovered)))))))
             (cl-mcp/src/pool:shutdown-pool)))))))

(deftest per-worker-init-accepts-configured-home
  ;; In a container the project may be the entire home directory. The
  ;; parent sends the configured default to the worker before its hook.
  (let ((home (uiop:getenvp "HOME")))
    (if (not (and home (uiop:directory-exists-p home)
                  (%socket-available-p) (spawn-available-p)))
        (rove:skip "worker process, socket or home unavailable")
        (%with-env
         '(("MCP_WORKER_INIT_MODE" . "per-worker")
           ("MCP_WORKER_INIT_SYSTEM" . "uiop")
           ("MCP_WORKER_INIT_ENTRY" . nil)
           ("MCP_WORKER_INIT_EVAL" . "(defparameter cl-user::*hooked* 42)"))
         (lambda ()
           (let ((cl-mcp/src/project-root:*project-root*
                   (uiop:parse-unix-namestring home :ensure-directory t)))
             (with-pool ()
               (let ((worker (%await-ready-worker "init-configured-home"))
                     (params (make-hash-table :test 'equal)))
                 (setf (gethash "code" params) "cl-user::*hooked*")
                 (let ((reply (worker-rpc worker "worker/eval" params)))
                   (ok (equal "42" (gethash "text" (elt (gethash "content" reply) 0)))))))))))))

(deftest per-worker-init-allows-a-late-dependency-warning
  (if (not (and (%socket-available-p) (spawn-available-p)))
      (rove:skip "worker process or socket unavailable")
      (call-with-late-warning-project
       (lambda (root)
         (%with-env
          '(("MCP_WORKER_INIT_MODE" . "per-worker")
            ("MCP_WORKER_INIT_SYSTEM" . "clmcp-late-app")
            ("MCP_WORKER_INIT_DEPENDENCY_WARNINGS" . "warn")
            ("MCP_WORKER_INIT_ENTRY" . nil)
            ("MCP_WORKER_INIT_EVAL" . nil))
          (lambda ()
            (let ((session "init-late-dependency"))
              (cl-mcp/src/project-root:set-project-root root :session-id session)
              (unwind-protect
                   (with-pool ()
                     (multiple-value-bind (worker failure)
                         (handler-case (%await-ready-worker session)
                           (cl-mcp/src/pool:pool-worker-init-failed (c)
                             (values nil (princ-to-string c))))
                       (ok worker failure)
                       (when worker
                         (let ((status (worker-rpc worker "worker/init-status" nil)))
                           (ok (equal "running" (gethash "init_state" status)))
                           (ok (null (gethash "last_init_error" status)))))))
                (cl-mcp/src/project-root:forget-session-project-root session)))))))))

(deftest per-worker-failure-is-local
  (if (not (%socket-available-p))
      (rove:skip "socket unavailable")
      (uiop:with-temporary-file (:pathname gate :stream stream)
        (finish-output stream)
        (let* ((bad "init-bad")
               (good "init-ok")
               (bad-root (asdf:system-relative-pathname "cl-mcp" "tests/"))
               (good-root (asdf:system-relative-pathname "cl-mcp" "docs/"))
               (hook (format nil "(when (equal (truename cl-mcp/src/project-root:*project-root*)
                                               (truename ~S))
                                   (loop repeat 600 while (probe-file ~S) do (sleep 0.05))
                                   (error \"bad session fixture\"))"
                             bad-root gate))
               (cl-mcp/src/pool:*worker-pool-warmup* 1)
               (cl-mcp/src/pool:*max-pool-size* 4))
          (%with-env
           (list (cons "MCP_WORKER_INIT_MODE" "per-worker")
                 (cons "MCP_WORKER_INIT_SYSTEM" "asdf")
                 (cons "MCP_WORKER_INIT_ENTRY" nil)
                 (cons "MCP_WORKER_INIT_EVAL" hook))
           (lambda ()
             (cl-mcp/src/project-root:set-project-root bad-root :session-id bad)
             (cl-mcp/src/project-root:set-project-root good-root :session-id good)
             (cl-mcp/src/pool:initialize-pool)
             (unwind-protect
                  (flet ((status (session)
                           (find session (cl-mcp/src/pool:pool-worker-info)
                                 :key (lambda (row) (gethash "session" row)) :test #'equal)))
                    (let ((standby (loop repeat 600 for row = (status nil)
                                         when row return row do (sleep 0.05))))
                      (ok standby)
                      (when standby (ok (null (gethash "init_state" standby))))
                      (ok (handler-case (progn (cl-mcp/src/pool:get-or-assign-worker bad) nil)
                            (cl-mcp/src/pool:pool-worker-initializing () t)))
                      (let ((initializing (status bad)))
                        (ok (and initializing (equal "initializing"
                                                     (gethash "init_state" initializing))))
                        (when (and initializing standby)
                          (ok (equal (gethash "id" standby) (gethash "id" initializing)))))
                      (ok (%await-ready-worker good))
                      (ok (equal "running" (gethash "init_state" (status good))))
                      (delete-file gate)
                      (let ((message (handler-case (progn (%await-ready-worker bad) nil)
                                       (cl-mcp/src/pool:pool-worker-init-failed (c)
                                         (princ-to-string c))))
                            (failed (status bad)))
                        (ok (and message (search "bad session fixture" message)))
                        (ok (equal "failed" (gethash "init_state" failed)))
                        (ok (search "bad session fixture" (gethash "last_init_error" failed)))
                        (ok (cl-mcp/src/pool:get-or-assign-worker good)))))
               (when (probe-file gate) (delete-file gate))
               (cl-mcp/src/pool:shutdown-pool)
               (cl-mcp/src/project-root:forget-session-project-root bad)
               (cl-mcp/src/project-root:forget-session-project-root good))))))))

(defun %socket-available-p ()
  "Return T if we can bind a TCP socket on localhost."
  (handler-case
      (let ((s (usocket:socket-listen "127.0.0.1" 0 :reuse-address t
                                                     :element-type 'character)))
        (unwind-protect t (ignore-errors (usocket:socket-close s))))
    (error () nil)))

(deftest elect-runtime-owner-rules
  (testing "grant when owner nil; re-grant same session; reclaim when owner dead"
    (cl-mcp/src/pool::%with-owner-reset
      (lambda ()
        ;; Fake workers with NIL process-info are treated as NOT alive by
        ;; %worker-process-alive-p, so they model a dead owner.
        (let ((w-a (make-worker :id 1 :state :bound :session-id "sess-a"))
              (w-b (make-worker :id 2 :state :bound :session-id "sess-b")))
          (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
            (ok (cl-mcp/src/pool::%elect-runtime-owner w-a "sess-a")
                "grants when owner is nil")
            (ok (cl-mcp/src/pool::%elect-runtime-owner w-a "sess-a")
                "re-grants to the same session")
            (ok (cl-mcp/src/pool::%elect-runtime-owner w-b "sess-b")
                "reclaims when the current owner process is dead")))))))

(deftest elect-refuses-live-other-session
  (testing "election refuses to migrate to a different session while the owner process is alive"
    (if (not (%socket-available-p))
        (rove:skip "socket unavailable")
        (cl-mcp/src/pool::%with-owner-reset
          (lambda ()
            (let ((owner (spawn-worker))
                  (other (make-worker :id 999 :state :bound :session-id "s-other")))
              (unwind-protect
                   (progn
                     (setf (worker-session-id owner) "s-owner"
                           (worker-state owner) :bound)
                     (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                       (ok (cl-mcp/src/pool::%elect-runtime-owner owner "s-owner")
                           "owner elected")
                       (ok (not (cl-mcp/src/pool::%elect-runtime-owner other "s-other"))
                           "refuses a different session while the owner is alive")
                       (ok (eq (cdr cl-mcp/src/pool::*runtime-owner*) owner)
                           "owner unchanged after a refused election")))
                (ignore-errors (kill-worker owner)))))))))

(deftest elect-refuses-live-session-with-dead-worker
  (testing "no migration to a different session while the owner session is alive (L4)"
    (cl-mcp/src/pool::%with-owner-reset
      (lambda ()
        (let ((w-owner (make-worker :id 10 :state :crashed :session-id "own"))
              (w-other (make-worker :id 11 :state :bound :session-id "oth")))
          (unwind-protect
               (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                 ;; owner session "own" elected and still present in the affinity map;
                 ;; its worker is dead (nil process-info => not alive)
                 (setf (gethash "own" cl-mcp/src/pool::*affinity-map*) w-owner)
                 (ok (cl-mcp/src/pool::%elect-runtime-owner w-owner "own") "owner elected")
                 (ok (not (cl-mcp/src/pool::%elect-runtime-owner w-other "oth"))
                     "refuses a different session while the owner session is still alive")
                 (ok (string= (car cl-mcp/src/pool::*runtime-owner*) "own")
                     "owner unchanged after refused migration")
                 ;; once the owner session leaves the map, reclaim is allowed
                 (remhash "own" cl-mcp/src/pool::*affinity-map*)
                 (ok (cl-mcp/src/pool::%elect-runtime-owner w-other "oth")
                     "reclaims once the owner session is gone"))
            (remhash "own" cl-mcp/src/pool::*affinity-map*)
            (remhash "oth" cl-mcp/src/pool::*affinity-map*)))))))

(deftest release-runtime-owner
  (testing "release clears ownership only for the owning worker"
    (cl-mcp/src/pool::%with-owner-reset
      (lambda ()
        (let ((w1 (make-worker :id 1 :state :bound :session-id "s1"))
              (w2 (make-worker :id 2 :state :bound :session-id "s2")))
          (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
            (cl-mcp/src/pool::%elect-runtime-owner w1 "s1"))
          ;; releasing a non-owner does nothing
          (cl-mcp/src/pool::%release-runtime-owner-if w2)
          (ok cl-mcp/src/pool::*runtime-owner* "non-owner release is a no-op")
          ;; releasing the owner clears it
          (cl-mcp/src/pool::%release-runtime-owner-if w1)
          (ok (null cl-mcp/src/pool::*runtime-owner*)
              "owner release clears *runtime-owner*"))))))

(deftest ensure-runtime-init-drives-a-real-worker
  (testing "%ensure-runtime-init elects and drives init to a terminal state"
    (if (not (%socket-available-p))
        (rove:skip "socket unavailable")
        (cl-mcp/src/pool::%with-owner-reset
          (lambda ()
            (let ((worker (spawn-worker)))
              (unwind-protect
                   (let ((cl-mcp/src/pool::*worker-init-config*
                           (list :system nil :entry nil
                                 :eval "(+ 1 2)" :package "CL-USER"
                                 :max-failures 1 :mode "singleton")))
                     (setf (worker-session-id worker) "sx"
                           (worker-state worker) :bound)
                     (cl-mcp/src/pool::%ensure-runtime-init worker "sx")
                     ;; Poll worker/init-status directly until terminal.
                     (let ((state nil))
                       (loop repeat 60
                             for r = (ignore-errors
                                       (worker-rpc worker "worker/init-status"
                                                   nil :timeout 5))
                             when r do (setf state (gethash "init_state" r))
                             until (member state '("running" "failed")
                                            :test #'equal)
                             do (sleep 0.05))
                       (ok (equal state "running")
                           "init reached running for a trivial eval")))
                (ignore-errors (kill-worker worker)))))))))

(deftest ensure-runtime-init-failed-accounting
  (testing "a failing init counts toward failures, disables at max, releases ownership"
    (if (not (%socket-available-p))
        (rove:skip "socket unavailable")
        (cl-mcp/src/pool::%with-owner-reset
          (lambda ()
            (let ((worker (spawn-worker)))
              (unwind-protect
                   (let ((cl-mcp/src/pool::*worker-init-config*
                           (list :system nil :entry nil
                                 :eval "(error \"boom\")" :package "CL-USER"
                                 :max-failures 1 :mode "singleton")))
                     (setf (worker-session-id worker) "sf"
                           (worker-state worker) :bound)
                     (cl-mcp/src/pool::%ensure-runtime-init worker "sf")
                     (loop repeat 100
                           until (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                                   cl-mcp/src/pool::*runtime-init-disabled*)
                           do (sleep 0.05))
                     (ok (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                           cl-mcp/src/pool::*runtime-init-disabled*)
                         "init disabled after max soft failures")
                     (ok (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                           (null cl-mcp/src/pool::*runtime-owner*))
                         "ownership released after failure"))
                (ignore-errors (kill-worker worker)))))))))

(deftest kill-session-worker-rearms-quarantined-runtime
  (testing "pool-kill-worker clears the disable latch (reachable quarantine: owner nil, disabled t)"
    (cl-mcp/src/pool::%with-owner-reset
      (lambda ()
        (let ((w (make-worker :id 30 :state :bound :session-id "kso"))
              (cl-mcp/src/pool::*worker-init-config*
                (list :system "x" :entry nil :eval nil :package "CL-USER"
                      :max-failures 1 :mode "singleton")))
          (unwind-protect
               (progn
                 ;; Reachable quarantine: disabled=t => owner=nil; a session still has a worker.
                 (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                   (setf (gethash "kso" cl-mcp/src/pool::*affinity-map*) w
                         cl-mcp/src/pool::*runtime-owner* nil
                         cl-mcp/src/pool::*runtime-init-disabled* t
                         cl-mcp/src/pool::*runtime-init-failures* 5))
                 (cl-mcp/src/pool:kill-session-worker "kso")
                 (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                   (ok (null cl-mcp/src/pool::*runtime-init-disabled*)
                       "init re-armed (disabled cleared) by pool-kill-worker")
                   (ok (zerop cl-mcp/src/pool::*runtime-init-failures*)
                       "failure count reset")))
            (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
              (remhash "kso" cl-mcp/src/pool::*affinity-map*))))))))

(deftest kill-session-worker-releases-owner
  (testing "killing the owner session releases runtime ownership (healthy owner)"
    (cl-mcp/src/pool::%with-owner-reset
      (lambda ()
        (let ((w (make-worker :id 31 :state :bound :session-id "kow"))
              (cl-mcp/src/pool::*worker-init-config*
                (list :system "x" :max-failures 1 :mode "singleton")))
          (unwind-protect
               (progn
                 (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                   (setf (gethash "kow" cl-mcp/src/pool::*affinity-map*) w
                         cl-mcp/src/pool::*runtime-owner* (cons "kow" w)))
                 (cl-mcp/src/pool:kill-session-worker "kow")
                 (ok (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                       (null cl-mcp/src/pool::*runtime-owner*))
                     "ownership released on owner kill"))
            (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
              (remhash "kow" cl-mcp/src/pool::*affinity-map*))))))))

(deftest get-or-assign-fires-runtime-init
  (testing "get-or-assign-worker elects a runtime owner when init config is set"
    (if (not (%socket-available-p))
        (rove:skip "socket unavailable")
        (%with-env '(("MCP_WORKER_INIT_SYSTEM" . "alexandria")
                     ("MCP_WORKER_INIT_EVAL" . "(+ 1 2)")
                     ("CL_MCP_WORKER_POOL_WARMUP" . "0"))
          (lambda ()
            (unwind-protect
                 (progn
                   (cl-mcp/src/pool:initialize-pool)
                   (let ((w (cl-mcp/src/pool:get-or-assign-worker "sess-init")))
                     (ok w "worker assigned on demand")
                     (ok (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                           (and cl-mcp/src/pool::*runtime-owner*
                                (string= (car cl-mcp/src/pool::*runtime-owner*)
                                         "sess-init")))
                         "runtime owner elected for the session")))
              (ignore-errors (cl-mcp/src/pool:shutdown-pool))))))))

(deftest init-crash-excluded-from-breaker
  (testing "%init-attributable-crash-p reflects the marked set"
    (cl-mcp/src/pool::%with-owner-reset
      (lambda ()
        (let ((w (make-worker :id 77 :state :crashed)))
          (ok (not (cl-mcp/src/pool::%init-attributable-crash-p w))
              "unmarked worker is not init-attributable")
          (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
            (setf (gethash 77 cl-mcp/src/pool::*init-attributable-crashes*) t))
          (ok (cl-mcp/src/pool::%init-attributable-crash-p w)
              "marked worker is init-attributable"))))))

(deftest pool-status-includes-init-fields
  (testing "pool-status-info exposes runtime init fields"
    (cl-mcp/src/pool::%with-owner-reset
      (lambda ()
        (let ((info (cl-mcp/src/pool:pool-status-info)))
          (ok (nth-value 1 (gethash "init_owner_session" info))
              "init_owner_session key present")
          (ok (nth-value 1 (gethash "init_disabled" info))
              "init_disabled key present")
          (ok (nth-value 1 (gethash "init_failures" info))
              "init_failures key present"))))))

(deftest pool-status-abbreviates-the-init-owner-like-the-workers
  (dolist (entry '(("fixture-session" "fixture-...") ("12345678" "12345678") ("short" "short")))
    (destructuring-bind (id display) entry
      (let* ((worker (make-worker :id 7 :state :bound :session-id id))
             (cl-mcp/src/pool::*pool-running* t)
             (cl-mcp/src/pool::*all-workers* (list worker))
             (cl-mcp/src/pool::*standby-workers* nil)
             (cl-mcp/src/pool::*runtime-owner* (cons id worker))
             (info (cl-mcp/src/pool:pool-status-info)))
        (ok (equal display (gethash "session" (aref (gethash "workers" info) 0))))
        (ok (equal display (gethash "init_owner_session" info)))
        (ok (eql 7 (gethash "init_owner_worker" info)))))))

(deftest kill-session-worker-rearms-when-no-worker
  (testing "pool-kill-worker re-arms even when the session's worker was already reaped"
    (cl-mcp/src/pool::%with-owner-reset
      (lambda ()
        (let ((cl-mcp/src/pool::*worker-init-config*
                (list :system "x" :max-failures 1 :mode "singleton")))
          ;; Reachable quarantine after an init hard-crash whose worker the
          ;; health monitor already reaped: disabled=t, owner=nil, NO affinity entry.
          (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
            (setf cl-mcp/src/pool::*runtime-init-disabled* t
                  cl-mcp/src/pool::*runtime-init-failures* 3))
          (let ((result (cl-mcp/src/pool:kill-session-worker "gone-session")))
            (ok (eq result :no-worker) "no worker was bound to the session")
            (ok (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                  (null cl-mcp/src/pool::*runtime-init-disabled*))
                "init re-armed even though kill found no worker")
            (ok (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                  (zerop cl-mcp/src/pool::*runtime-init-failures*))
                "failure count reset")))))))

(deftest init-attributable-marked-eagerly-cleared-on-success
  (testing "election marks the worker init-attributable immediately; success clears it"
    (if (not (%socket-available-p))
        (rove:skip "socket unavailable")
        (cl-mcp/src/pool::%with-owner-reset
          (lambda ()
            (let ((worker (spawn-worker)))
              (unwind-protect
                   (let ((cl-mcp/src/pool::*worker-init-config*
                           (list :system nil :entry nil :eval "(+ 1 2)"
                                 :package "CL-USER" :max-failures 1 :mode "singleton")))
                     (setf (worker-session-id worker) "se"
                           (worker-state worker) :bound)
                     (cl-mcp/src/pool::%ensure-runtime-init worker "se")
                     ;; EAGER: the worker-id is marked init-attributable right away
                     ;; (before init could even crash).
                     (ok (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                           (gethash (worker-id worker)
                                    cl-mcp/src/pool::*init-attributable-crashes*))
                         "worker marked init-attributable at election")
                     ;; After init reaches running the eager mark is cleared.
                     (loop repeat 100
                           until (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                                   (null (gethash (worker-id worker)
                                            cl-mcp/src/pool::*init-attributable-crashes*)))
                           do (sleep 0.05))
                     (ok (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                           (null (gethash (worker-id worker)
                                    cl-mcp/src/pool::*init-attributable-crashes*)))
                         "mark cleared once init reaches running"))
                (ignore-errors (kill-worker worker)))))))))

(deftest soft-init-failure-below-max-keeps-ownership
  (testing "a soft init failure below max-failures keeps ownership (no migration)"
    (if (not (%socket-available-p))
        (rove:skip "socket unavailable")
        (cl-mcp/src/pool::%with-owner-reset
          (lambda ()
            (let ((worker (spawn-worker)))
              (unwind-protect
                   (let ((cl-mcp/src/pool::*worker-init-config*
                           (list :system nil :entry nil :eval "(error \"boom\")"
                                 :package "CL-USER" :max-failures 3 :mode "singleton")))
                     (setf (worker-session-id worker) "sk"
                           (worker-state worker) :bound)
                     (cl-mcp/src/pool::%ensure-runtime-init worker "sk")
                     (loop repeat 100
                           until (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                                   (plusp cl-mcp/src/pool::*runtime-init-failures*))
                           do (sleep 0.05))
                     (ok (= 1 (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                                cl-mcp/src/pool::*runtime-init-failures*))
                         "one soft failure recorded")
                     (ok (not (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                                cl-mcp/src/pool::*runtime-init-disabled*))
                         "not disabled (below max)")
                     (ok (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
                           (and cl-mcp/src/pool::*runtime-owner*
                                (string= (car cl-mcp/src/pool::*runtime-owner*) "sk")))
                         "ownership retained on soft failure below max"))
                (ignore-errors (kill-worker worker)))))))))
