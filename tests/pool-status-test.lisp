;;;; tests/pool-status-test.lisp
;;;;
;;;; Tests for pool-status MCP tool.

(defpackage #:cl-mcp/tests/pool-status-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok
                #:skip)
  (:import-from #:cl-mcp/src/proxy
                #:*use-worker-pool*)
  (:import-from #:cl-mcp/src/tools/pool-status)
  (:import-from #:cl-mcp/src/pool)
  (:import-from #:cl-mcp/src/worker-client)
  (:import-from #:cl-mcp/src/utils/sanitize #:encode-json-line)
  (:import-from #:cl-mcp/src/tools/registry
                #:get-tool-handler)
  (:import-from #:cl-mcp/src/state
                #:make-state)
  (:import-from #:cl-mcp/tests/test-helpers
                #:spawn-available-p
                #:with-pool))

(in-package #:cl-mcp/tests/pool-status-test)

(deftest pool-status-tool-registered
  (testing "pool-status tool is registered in the tool registry"
    (ok (functionp (get-tool-handler "pool-status")))))

(deftest pool-status-returns-structure-when-pool-disabled
  (testing "pool-status returns correct structure when pool is disabled"
    (let* ((*use-worker-pool* nil)
           (handler (get-tool-handler "pool-status"))
           (state (make-state))
           (response (funcall handler state 1 nil)))
      (let ((result (gethash "result" response)))
        (ok (hash-table-p result))
        (ok (eq 'yason:false (gethash "pool_running" result)))
        (ok (eq 'yason:false (gethash "init_disabled" result)))
        (ok (equal (gethash "total_workers" result) 0))
        (ok (equal (gethash "standby_count" result) 0))
        (ok (equal (gethash "bound_count" result) 0))
        (ok (arrayp (gethash "workers" result)))
        (ok (zerop (length (gethash "workers" result))))))))

(deftest pool-status-returns-structure-when-pool-running
  (testing "pool-status returns correct structure with running pool"
    (unless (spawn-available-p)
      (skip "Cannot spawn workers"))
    (with-pool ()
      (let* ((handler (get-tool-handler "pool-status"))
             (state (make-state))
             (response (funcall handler state 1 nil)))
        (let ((result (gethash "result" response)))
          (ok (hash-table-p result))
          (ok (equal (gethash "pool_running" result) t))
          (ok (numberp (gethash "total_workers" result)))
          (ok (numberp (gethash "standby_count" result)))
          (ok (numberp (gethash "bound_count" result)))
          (ok (numberp (gethash "max_pool_size" result)))
          (ok (numberp (gethash "warmup_target" result)))
          (ok (arrayp (gethash "workers" result)))
          (ok (gethash "content" result)))))))

(defun %pool-status-text (result)
  "Extract the summary text from a pool-status tool RESULT hash-table."
  (gethash "text" (aref (gethash "content" result) 0)))

(deftest pool-status-distinguishes-ready-from-initializing
  (loop for (state init json text) in
        '((:bound :initializing "initializing" "init=initializing")
          (:bound :running "running" "init=ready")
          (:bound :failed "failed" "init=failed (hook failed)")
          (:crashed :running "running" nil)
          (:crashed :initializing "initializing" nil)
          (:crashed :failed "failed" "init=failed (hook failed)")
          (:standby nil nil nil))
        do (let* ((worker (cl-mcp/src/worker-client:make-worker
                          :id 42 :state state :init-state init
                          :init-error (when (eq init :failed) "hook failed")))
                  (cl-mcp/src/pool::*pool-running* t)
                  (cl-mcp/src/pool::*all-workers* (list worker))
                  (cl-mcp/src/pool::*standby-workers* (when (eq state :standby) (list worker)))
                  (handler (get-tool-handler "pool-status"))
                  (response (funcall handler (make-state) 1 nil))
                  (wire (yason:parse (encode-json-line response) :json-arrays-as-vectors t))
                  (result (gethash "result" wire))
                  (row (aref (gethash "workers" result) 0)))
             (ok (equal (string-downcase state) (gethash "state" row)))
             (ok (equal json (gethash "init_state" row)))
             (ok (equal (when (eq init :failed) "hook failed")
                        (gethash "last_init_error" row)))
             (if text
                 (ok (search text (%pool-status-text result)))
                 (ok (not (search " init=" (%pool-status-text result))))))))

(defun %with-init-state (thunk)
  "Keep the simulated hook state local to this test, including on a repeated run."
  (let ((cl-mcp/src/pool::*runtime-owner* nil)
        (cl-mcp/src/pool::*runtime-init-failures* 0)
        (cl-mcp/src/pool::*runtime-init-disabled* nil))
    (funcall thunk)))

(deftest pool-status-text-omits-init-hook-line-when-inactive
  (testing "pool-status text has no Init hook line when the hook is not engaged"
    (%with-init-state
      (lambda ()
        (let* ((handler (get-tool-handler "pool-status"))
               (state (make-state))
               (response (funcall handler state 1 nil))
               (result (gethash "result" response))
               (text (%pool-status-text result)))
          (ok (not (search "Init hook:" text))
              "no Init hook line when owner is nil, not disabled, zero failures"))))))

(deftest pool-status-text-includes-init-hook-line-when-owner-set
  (testing "pool-status text shows the Init hook line with owner/worker/failures when an owner is elected"
    (%with-init-state
      (lambda ()
        (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
          (setf cl-mcp/src/pool::*runtime-owner*
                  (cons "sess-xyz" (cl-mcp/src/worker-client:make-worker :id 42))
                cl-mcp/src/pool::*runtime-init-failures* 2))
        (let* ((handler (get-tool-handler "pool-status"))
               (state (make-state))
               (response (funcall handler state 1 nil))
               (result (gethash "result" response))
               (text (%pool-status-text result)))
          (ok (search "Init hook: owner=sess-xyz (worker #42) disabled=false failures=2" text)
              "Init hook line renders owner, worker id, disabled, and failures"))))))

(deftest pool-status-text-includes-init-hook-line-when-disabled-only
  (testing "pool-status text shows the Init hook line when disabled with no owner"
    (%with-init-state
      (lambda ()
        (bt:with-lock-held (cl-mcp/src/pool::*pool-lock*)
          (setf cl-mcp/src/pool::*runtime-init-disabled* t))
        (let* ((handler (get-tool-handler "pool-status"))
               (state (make-state))
               (response (funcall handler state 1 nil))
               (result (gethash "result" response))
               (text (%pool-status-text result)))
          (ok (search "Init hook: owner=none disabled=true failures=0" text)
              "Init hook line shows owner=none and no worker suffix when owner is nil")
          (ok (not (search "(worker #" text))
              "no worker suffix when init_owner_worker is nil"))))))
