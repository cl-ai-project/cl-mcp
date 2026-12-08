;;;; src/test-runner/asdf-fallback.lisp
;;;;
;;;; Running a system's tests through ASDF:TEST-SYSTEM when no framework backend applies.

(defpackage #:cl-mcp/src/test-runner/asdf-fallback
  (:use #:cl)
  (:import-from #:cl-mcp/src/log
                #:log-event)
  (:import-from #:cl-mcp/src/tools/helpers
                #:json-bool
                #:make-ht)
  (:import-from #:cl-mcp/src/utils/bounded-stream
                #:bounded-output-string
                #:bounded-output-tail)
  (:import-from #:cl-mcp/src/test-runner/output
                #:%make-capture-stream
                #:*test-debug-output*)
  (:import-from #:cl-mcp/src/test-runner/protocol
                #:backend-run-system)
  (:import-from #:cl-mcp/src/test-runner/result
                #:make-failure-detail)
  (:export #:run-asdf-fallback))

(in-package #:cl-mcp/src/test-runner/asdf-fallback)

;;; ---------------------------------------------------------------------------
;;; ASDF Fallback (text capture)
;;; ---------------------------------------------------------------------------

(defun run-asdf-fallback (system-name)
  "Run tests using asdf:test-system with text output capture."
  (log-event :info "test.runner" "framework" "asdf-fallback" "system" system-name)
  ;; Stdout keeps its tail as well: the runner's own summary, printed last, is
  ;; the only verdict this path has, and the bounded text is only the head.
  (let ((output (%make-capture-stream :tail 3000))
        (error-output (%make-capture-stream))
        (debug-stream (%make-capture-stream))
        (start-time (get-internal-real-time))
        (success nil)
        (condition-message nil))
    (handler-case
        (progn
          (let ((*standard-output* output)
                (*error-output* error-output)
                (*test-debug-output* debug-stream))
            (asdf:test-system system-name))
          (setf success t))
      (error (c)
        (setf condition-message (princ-to-string c))
        (format error-output "~&Error: ~A~%" c)))
    (let* ((end-time (get-internal-real-time))
           (duration-ms (round (* 1000 (/ (- end-time start-time)
                                          internal-time-units-per-second))))
           (stdout (bounded-output-string output))
           (stderr (bounded-output-string error-output))
           (failure-reason (or condition-message
                               (and (plusp (length stderr)) stderr)
                               "asdf:test-system failed"))
           (failed-tests (if success
                             #()
                             (vector (make-failure-detail
                                      :test-name system-name
                                      :reason failure-reason))))
           (ht (make-ht "passed" 0
                        "failed" (if success 0 1)
                        "pending" 0
                        "framework" "asdf"
                        "duration_ms" duration-ms
                        "failed_tests" failed-tests
                        ;; ASDF:TEST-SYSTEM returns no counts, and a runner that
                        ;; reports failure by return value (prove, rove:run)
                        ;; does not signal: returning normally is not a pass.
                        ;; A signal is a known failure (false); a normal return
                        ;; is unknown (null), never true.
                        "success" (if success nil (json-bool nil))
                        "counts_available" (json-bool nil))))
      (when (plusp (length stdout))
        (setf (gethash "stdout" ht) stdout))
      ;; For the response text only; the builder does not forward it.
      (let ((tail (bounded-output-tail output)))
        (when tail
          (setf (gethash "stdout_tail" ht) tail)))
      (when (plusp (length stderr))
        (setf (gethash "stderr" ht) stderr))
      (let ((debug-output (bounded-output-string debug-stream)))
        (when (plusp (length debug-output))
          (setf (gethash "debug_output" ht) debug-output)))
      ht)))

(defmethod backend-run-system (framework system-name)
  (declare (ignore framework))
  (run-asdf-fallback system-name))
