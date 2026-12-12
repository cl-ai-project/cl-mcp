;;;; tests/proxy-test.lisp
;;;;
;;;; Direct unit tests for cl-mcp/src/proxy.
;;;; The proxy verifies its late-bound symbol table and tells a session
;;;; each worker it lost (src/reset-events.lisp).  Both are critical to fail loudly
;;;; rather than silently dispatch into the void, so this suite covers
;;;; the success and failure shapes of each.

(defpackage #:cl-mcp/tests/proxy-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/proxy
                #:verify-proxy-bindings)
  (:import-from #:cl-mcp/src/reset-events))

(in-package #:cl-mcp/tests/proxy-test)

(defun first-text (response)
  "Pull the text of the first content part out of RESPONSE, or NIL."
  (let ((content (gethash "content" response)))
    (when (and (vectorp content) (plusp (length content)))
      (gethash "text" (aref content 0)))))

(deftest verify-proxy-bindings-passes-when-symbols-exist
 (testing "verify-proxy-bindings returns T when worker pool packages are loaded"
  ;; The umbrella test system pulls in the worker-client and pool packages,
  ;; so the bindings table should resolve cleanly.
  (ok (eq t (verify-proxy-bindings)))))

(deftest verify-proxy-bindings-detects-missing-symbol
 (testing "verify-proxy-bindings signals an error listing unresolvable symbols"
  ;; Rebinding the proxy's internal bindings table forces it to look up a
  ;; nonexistent symbol while leaving the real table intact for later tests.
  (let ((cl-mcp/src/proxy::%proxy-bindings%
         '(("CL-MCP/SRC/PROXY" . "DEFINITELY-NOT-A-REAL-SYMBOL-XYZQ"))))
    (declare (ignorable cl-mcp/src/proxy::%proxy-bindings%))
    (let ((msg (handler-case
                   (progn (verify-proxy-bindings) nil)
                 (error (c) (princ-to-string c)))))
      (ok msg "an error was raised")
      (ok (search "DEFINITELY-NOT-A-REAL-SYMBOL-XYZQ" msg)
       "error message lists the missing symbol")))))

(deftest verify-proxy-bindings-detects-missing-package
 (testing "verify-proxy-bindings signals when a referenced package is absent"
  (let ((cl-mcp/src/proxy::%proxy-bindings%
         '(("NO-SUCH-PROXY-PKG-XYZQ" . "ANY"))))
    (declare (ignorable cl-mcp/src/proxy::%proxy-bindings%))
    (let ((msg (handler-case
                   (progn (verify-proxy-bindings) nil)
                 (error (c) (princ-to-string c)))))
      (ok msg)
      (ok (search "NO-SUCH-PROXY-PKG-XYZQ" msg))))))

(defun make-event (&rest args &key (cause :crashed) &allow-other-keys)
  "A reset event, as the ledger records one, for the text builders."
  ;; ARGS first: of two occurrences of a keyword, the first is the one used.
  (apply #'cl-mcp/src/reset-events::make-reset-event
         (append (let ((rest (copy-list args)))
                   (remf rest :cause)
                   rest)
                 (list :worker-id 7 :session-id "s" :cause cause))))

(deftest reset-notice-names-each-worker-and-its-cause
 (testing "a crash is told with its reason and how the process ended"
  (let ((text (cl-mcp/src/proxy:reset-notice
               (list (make-event :reason "eof" :exit-status "exited"
                                 :exit-code 137)))))
    (ok (search "Worker 7 stopped unexpectedly (eof, exit code 137)." text))
    (ok (search "was lost with it" text))
    (ok (search "load-system again" text)
        "guidance about reloading is always present")))
 (testing "a process that had not exited reports no exit status"
  ;; "exit_status=running" described a process that was still alive when
  ;; its connection failed: it said nothing about how it ended.
  (let ((text (cl-mcp/src/proxy:reset-notice
               (list (make-event :reason "stream-error" :exit-status "running"
                                 :exit-code "unknown")))))
    (ok (search "stopped unexpectedly (stream-error)." text))
    (ok (not (search "running" text)))
    (ok (not (search "unknown" text)))))
 (testing "with nothing known, no empty parenthetical"
  (let ((text (cl-mcp/src/proxy:reset-notice (list (make-event)))))
    (ok (search "Worker 7 stopped unexpectedly." text))
    (ok (not (search "()" text)))))
 (testing "a decision is told as the decision, not as a crash"
  (dolist (case '((:cancelled "was stopped to cancel the request it was running")
                  (:killed "was stopped by pool-kill-worker")
                  (:timeout "did not answer within its deadline")
                  (:retired "left a thread that could not be stopped")))
    (let ((text (cl-mcp/src/proxy:reset-notice
                 (list (make-event :cause (first case) :reason "eof")))))
      (ok (search (second case) text) (format nil "~(~A~) is told" (first case)))
      (ok (not (search "unexpectedly" text))
          (format nil "~(~A~) is not called a crash" (first case))))))
 (testing "several resets are told together, oldest first, in one notice"
  (let ((text (cl-mcp/src/proxy:reset-notice
               (list (make-event :worker-id 3 :reason "eof")
                     (make-event :worker-id 4 :cause :killed))
               :worker-in-place t)))
    (ok (< (search "Worker 3" text) (search "Worker 4" text)))
    (ok (search "was lost with them" text))
    (ok (search "The session is now using another worker." text))
    (ok (= 1 (count-matches "load-system again" text))
        "the advice is given once")))
 (testing "nothing is said about a worker still to come"
  ;; Whether the next request gets a worker depends on capacity and on a
  ;; spawn that has not happened; a notice that does not know says nothing.
  (let ((text (cl-mcp/src/proxy:reset-notice (list (make-event)))))
    (ok (not (search "now using" text)))
    (ok (not (search "next request" text)))
    (ok (not (search "new worker" text))))))

(deftest reset-notice-quotes-the-last-output-of-a-crashed-worker
 (testing "a crash carries what the worker wrote last, after the sentence naming it"
  (let ((text (cl-mcp/src/proxy:reset-notice
               (list (make-event :reason "eof" :exit-status "exited" :exit-code 1
                                 :output-tail "fatal error | Heap exhausted, game over.")))))
    (ok (search (concatenate 'string
                             "Worker 7 stopped unexpectedly (eof, exit code 1). "
                             "Last output: fatal error | Heap exhausted, game over.")
                text))))
 (testing "no output, no sentence"
  (ok (not (search "Last output"
                   (cl-mcp/src/proxy:reset-notice
                    (list (make-event :reason "eof")))))))
 (testing "a decision is not explained by the output of the worker it stopped"
  (dolist (cause '(:cancelled :killed :timeout :retired))
    (ok (not (search "Last output"
                     (cl-mcp/src/proxy:reset-notice
                      (list (make-event :cause cause :reason "eof"
                                        :output-tail "shutting down")))))
        (format nil "~(~A~)" cause)))))

(defun count-matches (needle haystack)
  "Count the occurrences of NEEDLE in HAYSTACK."
  (loop with start = 0
        for pos = (search needle haystack :start2 start)
        while pos
        count t
        do (setf start (1+ pos))))

(defun effective-timeout-for (&optional timeout-seconds)
  "Run the proxy's RPC budget calculation for a call carrying TIMEOUT-SECONDS."
  (let ((params (make-hash-table :test 'equal)))
    (when timeout-seconds
      (setf (gethash "timeout_seconds" params) timeout-seconds))
    (cl-mcp/src/proxy::%effective-rpc-timeout params)))

(deftest proxy-budget-outlasts-the-deadline-the-worker-enforces
  (testing "with no timeout_seconds the proxy waits past the worker's default"
    ;; The worker defaults run-tests to this same figure and only then builds
    ;; its timeout result.  A proxy budget equal to that default expires
    ;; first, and a proxy timeout is not a timeout report: WORKER-RPC marks
    ;; the worker crashed and kills it, so the graceful answer never lands
    ;; and the session's Lisp state is reset instead.
    (ok (> (effective-timeout-for) cl-mcp/src/proxy:*proxy-rpc-timeout*)
        "the silent-caller budget leaves room for the worker to answer"))
  (testing "the caller's own deadline is honoured, plus the margin"
    (ok (= (+ 60 cl-mcp/src/proxy::*proxy-rpc-buffer*)
           (effective-timeout-for 60))))
  (testing "a numeric string is not dropped back to the default"
    ;; Params reach the proxy unvalidated, so decimal strings need the same
    ;; normalization as numeric values.
    (ok (= (effective-timeout-for 60) (effective-timeout-for "60"))))
  (testing "a caller may ask for more than the default"
    (ok (= (+ 3600 cl-mcp/src/proxy::*proxy-rpc-buffer*)
           (effective-timeout-for 3600))))
  (testing "an unusable value falls back to the default rather than erroring"
    (ok (= (effective-timeout-for) (effective-timeout-for "not-a-number")))
    (ok (= (effective-timeout-for) (effective-timeout-for -5))))
  (testing "an out-of-range request is clamped in the params too, not just here"
    ;; Clamping only the proxy's own wait would invert the ordering this whole
    ;; calculation exists to keep: the worker reads timeout_seconds to set its
    ;; deadline, so it would enforce the larger figure while the proxy gave up
    ;; first and killed it for still working.  1e20 is also what makes
    ;; SB-EXT:WITH-TIMEOUT signal a TYPE-ERROR, since it takes a
    ;; (SIGNED-BYTE 64).
    (let ((params (make-hash-table :test 'equal))
          (cap cl-mcp/src/proxy::+max-proxy-rpc-timeout+))
      (setf (gethash "timeout_seconds" params) 1d20)
      (cl-mcp/src/proxy::%clamp-timeout-param params)
      (ok (= cap (gethash "timeout_seconds" params))
          "the worker is told the clamped deadline")
      (ok (= (+ cap cl-mcp/src/proxy::*proxy-rpc-buffer*)
             (cl-mcp/src/proxy::%effective-rpc-timeout params))
          "and the proxy still waits the margin beyond it")
      (ok (typep (cl-mcp/src/proxy::%effective-rpc-timeout params)
                 '(signed-byte 64))
          "within the range SB-EXT:WITH-TIMEOUT accepts"))))
