;;;; src/test-runner/deadline.lisp
;;;;
;;;; Running a test run on its own thread under a deadline.

(defpackage #:cl-mcp/src/test-runner/deadline
  (:use #:cl)
  (:import-from #:cl-mcp/src/log
                #:log-event)
  (:import-from #:cl-mcp/src/utils/deadline
                #:call-with-deadline-thread))

(in-package #:cl-mcp/src/test-runner/deadline)

(defun call-with-test-run-deadline (thunk timeout-seconds)
  "Run THUNK (a test run) on a dedicated thread, answering by TIMEOUT-SECONDS.
Returns three values: a result, a status keyword, and whether the run thread
was left behind.

  :OK       THUNK returned; the result is its value.
  :TIMEOUT  TIMEOUT-SECONDS elapsed first; the result is those seconds.
  :ERROR    THUNK signalled; the result is the condition object.

Running off the caller's thread is what keeps one wedged suite from taking the
session down.  A suite that leaves a blocking call running -- a server accept
loop, say -- cannot be interrupted; run inline it pins the worker's single
connection thread, and every later tool call for that session hangs with it.
Here the caller is answered at the deadline no matter what the suite left
running.

The third value is true when the run thread outlived both the cooperative
unwind and DESTROY-THREAD.  Such a thread is still executing: it may hold
*ASDF-LOAD-LOCK* or a lock of the suite's own, so the caller should tell the
user the worker needs replacing rather than present a plain timeout.

See CALL-WITH-DEADLINE-THREAD for how the deadline is enforced, and for why a
run that completes while the deadline is being enforced still yields its real
result instead of a timeout."
  (multiple-value-bind (result status leaked)
      (call-with-deadline-thread thunk timeout-seconds :name "mcp-run-tests")
    (when leaked
      (ignore-errors
       (log-event :warn "test.runner.deadline.thread-leaked"
                  "timeout" timeout-seconds
                  "thread" "mcp-run-tests")))
    (values (if (eq status :ok) (first result) result) status leaked)))
