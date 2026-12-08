;;;; src/test-runner/output.lisp
;;;;
;;;; Output capture shared by the test framework backends.

(defpackage #:cl-mcp/src/test-runner/output
  (:use #:cl)
  (:import-from #:cl-mcp/src/utils/bounded-stream
                #:make-bounded-output-stream)
  (:export #:%make-capture-stream
           #:*test-debug-output*))

(in-package #:cl-mcp/src/test-runner/output)

(defvar *test-debug-output* (make-broadcast-stream)
  "Stream for intentional debug output during test execution.
Test code can write to this stream via (format cl-mcp/src/test-runner-core:*test-debug-output* ...).
Output is captured and included in the run-tests response content text.
Outside of test execution, this is a broadcast-stream (output discarded).")

(defvar *max-test-output-length* 50000
  "Maximum characters for stdout/stderr captured during test execution.
Matches *default-max-output-length* from repl-core.")

(defun %make-capture-stream (&key tail)
  "Return a stream for capturing test output, bounded by
*MAX-TEST-OUTPUT-LENGTH*.

Bounded while writing rather than truncated afterwards: a STRING-OUTPUT-STREAM
holds everything the suite produced, so the limit governed what was reported
while the heap paid for the rest.  Measured, a suite emitting 40 million
characters cost 367 MB to report 50 KB of it, and under a smaller dynamic
space the run died with HEAP-EXHAUSTED-ERROR while materializing the string --
in a fifth of a second, so the run deadline was no protection.

With TAIL, the stream also keeps the last TAIL characters written: the bounded
text is the head of the output, and a runner prints its verdict last."
  (make-bounded-output-stream *max-test-output-length* :tail tail))
