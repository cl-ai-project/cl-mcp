;;;; Exercise the public inline and pooled debugger paths in disposable servers.

(defpackage #:cl-mcp/tests/debugger-stdio-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok #:skip)
  (:import-from #:cl-mcp/tests/startup-profile-test #:profile-command)
  (:import-from #:cl-mcp/tests/test-helpers #:spawn-available-p)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:import-from #:cl-mcp/specs/spec-response-fixtures
                #:json-at #:json-text #:response-json #:parse-response))

(in-package #:cl-mcp/tests/debugger-stdio-test)

(declaim (optimize (safety 3) (debug 3)))

(defun debugger-command (pool)
  "Give the disposable host a debugger policy with an observable return value."
  (let ((root (asdf:system-source-directory "cl-mcp")))
    (profile-command
     (list
      ;; RUN-TESTS can itself be running inside a worker with the pool disabled.
      "(setf (uiop:getenv \"MCP_NO_WORKER_POOL\") \"\")"
      (format nil "(setf (uiop:getenv \"MCP_PROJECT_ROOT\") ~S)" (namestring root))
      (format nil "(asdf:load-asd ~S)" (merge-pathnames "cl-mcp.asd" root))
      "(asdf:load-system :cl-mcp)"
      "(setf cl-mcp/src/pool:*worker-pool-warmup* 0)"
      ;; No interactive terminal. Only this host, never the test runner, installs the hook.
      "(setf sb-ext:*invoke-debugger-hook*
             (lambda (condition old-hook)
               (declare (ignore old-hook))
               (let ((restart (find-restart :use-default condition)))
                 (if restart
                     (invoke-restart restart 73)
                     (sb-ext:exit :code 77 :abort t)))))"
      (format nil "(cl-mcp:run :transport :stdio :worker-pool ~S)" pool)))))

(defun send-evaluations (input pool)
  "Run both entry paths, check restart lifetime, then recover within one evaluation."
  (write-line "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}" input)
  (write-line "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}" input)
  (flet ((send (id code &optional (limit 50000))
           (let* ((arguments (make-ht "code" code "timeout_seconds" 2
                                     "max_output_length" limit))
                  (params (make-ht "name" "repl-eval" "arguments" arguments)))
             (write-line (response-json (make-ht "jsonrpc" "2.0" "method" "tools/call"
                                                 "id" id "params" params))
                         input))))
    (send 2 "(restart-case (error \"Missing reading\")
               (:use-default (value) :report \"Use a backup reading.\" value))")
    (send 3 "(restart-case
                 (invoke-debugger
                  (make-condition 'simple-error :format-control \"Missing reading\"))
               (:use-default (value) :report \"Use a backup reading.\" value))")
    (send 4 "(if (find-restart :use-default) :leaked (+ 40 2))")
    ;; The recovery example in docs/tools.md.
    (send 5 "(let ((input (make-string-input-stream \"\")))
               (handler-bind
                   ((end-of-file
                      (lambda (condition)
                        (when (eq input (stream-error-stream condition))
                          (let ((restart (find-restart :use-default condition)))
                            (when restart (invoke-restart restart 42)))))))
                 (restart-case (read input)
                   (:use-default (value)
                     :report \"Use a backup reading.\"
                     value))))")
    (when pool
      (send 6 "(progn
                 (define-condition unreadable-diagnostic (condition) ()
                   (:report (lambda (c s)
                              (declare (ignore c s))
                              (error \"secondary\"))))
                 (invoke-debugger (make-condition 'unreadable-diagnostic)))" 0)
      (send 7 "(sb-ext:exit :code 73 :abort t)")))
  (close input))

(defun debugger-replies (pool)
  "Return JSON replies and the exit code separately. Bound even a stuck host debugger."
  (let ((child (uiop:launch-program (debugger-command pool)
                                    :input :stream :output :stream :error-output :interactive)))
    (unwind-protect
         (sb-ext:with-timeout 90
           (send-evaluations (uiop:process-info-input child) pool)
           (values
            (loop for line = (read-line (uiop:process-info-output child) nil)
                  while line for reply = (ignore-errors (parse-response line))
                  when (json-at reply "id") collect reply)
            (uiop:wait-process child)))
      (when (uiop:process-alive-p child)
        (uiop:terminate-process child :urgent t)
        (uiop:wait-process child))
      (uiop:close-streams child))))

(defun check-diagnostic (reply)
  "Require the original condition and a description of the offered restart."
  (let* ((context (json-at reply "result" "error_context"))
         (restart (find ":USE-DEFAULT" (json-at context "restarts")
                        :key (lambda (entry) (json-at entry "name")) :test #'equal)))
    (ok (equal "SIMPLE-ERROR" (json-at context "condition_type")))
    (ok (equal "Missing reading" (json-at context "message")))
    (ok (equal "Use a backup reading." (json-at restart "description")))))

(defun check-debugger-session (pool)
  "Only the inline INVOKE-DEBUGGER call should reach the host's policy."
  (multiple-value-bind (replies status) (debugger-replies pool)
    (ok (eql 0 status))
    (ok (equal (if pool '(1 2 3 4 5 6 7) '(1 2 3 4 5))
               (mapcar (lambda (r) (json-at r "id")) replies)))
    (flet ((outcome (n)
             (json-at (nth (1- n) replies) "result" "structuredContent" "outcome")))
      (ok (equal "condition" (outcome 2)))
      (ok (equal (if pool "condition" "returned") (outcome 3)))
      (ok (equal "returned" (outcome 4)))
      (when pool
        (let ((failed (json-at (sixth replies) "result"))
              (lost (json-at (seventh replies) "result")))
          (ok (equal "diagnostics-unavailable" (outcome 6)))
          (ok (equal "...(truncated)" (json-text failed)))
          (ok (hash-table-p (json-at failed "error_context")))
          (ok (equal "worker-error" (outcome 7)))
          (ok (json-at lost "isError"))
          (ok (equal "execution-unknown"
                     (json-at lost "structuredContent" "execution_status"))))))
    (check-diagnostic (second replies))
    (if pool
        (check-diagnostic (third replies))
        (ok (equal "73" (json-text (json-at (third replies) "result")))))
    (ok (equal "42" (json-text (json-at (fourth replies) "result"))))
    (ok (equal "42" (json-text (json-at (fifth replies) "result"))))))

(deftest inline-keeps-the-host-debugger
  (if (spawn-available-p)
      (check-debugger-session nil)
      (skip "SBCL not available")))

(deftest pooled-captures-debugger-entry
  (if (spawn-available-p)
      (check-debugger-session t)
      (skip "SBCL not available")))
