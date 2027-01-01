;;;; src/repl.lisp
;;;;
;;;; MCP tool definition for repl-eval. The pure evaluation logic lives
;;;; in repl-core.lisp; this file provides the tool wrapper that builds
;;;; the JSON response with object registry and preview generation.

(defpackage #:cl-mcp/src/repl
  (:use #:cl)
  (:import-from #:cl-mcp/src/repl-core
                #:repl-eval
                #:*default-eval-package*)
  (:import-from #:cl-mcp/src/state #:protocol-version)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result #:arg-validation-error #:json-bool)
  (:import-from #:cl-mcp/src/tools/define-tool
                #:define-tool)
  (:import-from #:cl-mcp/src/tools/response-builders
                #:build-eval-response)
  (:import-from #:cl-mcp/src/proxy
                #:with-proxy-dispatch)
  (:export #:repl-eval #:*default-eval-package*))

(in-package #:cl-mcp/src/repl)

(defun %publish-eval-outcome (reply version)
  "Expose the evaluator's outcome only to clients that negotiated structured results.
The proxy can also answer without an evaluator result, e.g. after a worker exit."
  (let ((report (gethash "result" reply)))
    (when report
      (if (and version (string>= version "2025-06-18"))
          (let ((data (or (gethash "structuredContent" report)
                          (make-ht "outcome" "worker-error")))
                (content (gethash "content" report)))
            ;; Clients that show only structuredContent still need the displayed
            ;; result, including any separate worker diagnostic. Reuse the bounded
            ;; text here, outside the worker RPC, without copying the object graph.
            (setf (gethash "summary" data)
                  (if (= 1 (length content))
                      (gethash "text" (elt content 0))
                      (format nil "~{~A~^~%~}" (map 'list (lambda (item) (gethash "text" item))
                                                     content))))
            (dolist (key '("execution_status" "result_object_id"
                           "queue_wait_ms" "queue_timed_out" "evaluation_ms"))
              (when (gethash key report)
                (setf (gethash key data) (gethash key report))))
            (setf (gethash "structuredContent" report) data))
          (remhash "structuredContent" report))))
  reply)

(defun %validate-eval-limits (args)
  "Reject out-of-range limits before dispatch or evaluation. DEFINE-TOOL checked the types."
  (dolist (name '("print_level" "print_length" "max_output_length"
                  "preview_max_depth" "preview_max_elements" "locals_preview_frames"
                  "locals_preview_max_depth" "locals_preview_max_elements"))
    (let ((value (gethash name args)))
      (when (and value (minusp value))
        (error 'arg-validation-error :arg-name name
               :message (format nil "~A must be a non-negative integer" name))))))

(defun %eval-worker-params (params retain-result queue-timeout-seconds)
  "Add only explicit overrides to PARAMS so default requests still fit the same line limit."
  (unless retain-result
    (setf (gethash "retain_result" params) (json-bool nil)))
  (when queue-timeout-seconds
    (setf (gethash "queue_timeout_seconds" params) queue-timeout-seconds))
  params)

(define-tool "repl-eval" :description
 "Evaluate Common Lisp forms and return the last value as printed text.
Use this for testing, inspection, debugging, or exploring runtime state.
Provide an existing package (e.g., CL-USER) and set print_level/print_length when needed.
WARNING: Definitions created here are TRANSIENT and lost on server restart.
To modify code permanently, you MUST use 'lisp-edit-form' or 'fs-write-file'
to save changes to files.

IMPORTANT: For loading ASDF systems, prefer the dedicated 'load-system' tool.
It handles staleness (force-reload), output suppression, and timeouts automatically.
Only use repl-eval with (asdf:load-system ...) if you need non-standard load options.
Warnings are reported as they are outside repl-eval.  One signalled while the
compiler runs (compile-file, compile, or the compile behind an evaluated defun) is
the compiler's: it writes it to stderr with its place and counts it, so
(asdf:load-system ...) fails on a full WARNING and compile returns its warnings-p
and failure-p.  Any other is written by WARN to *error-output* ('WARNING: ...', a
style warning too), which is stderr unless the code rebinds it, and evaluation
goes on.  A 'WARNING: redefining ...' notice is shown when the earlier definition
came from a file, as load-system loads it; everything repl-eval compiles, or
loads from source, is recorded as coming from the source 'repl-eval' (#249), and
SBCL keeps quiet about a redefinition from the same source, so redefining it
there again is quiet.  A FASL compiled elsewhere keeps the file it was compiled
from, so loading it through repl-eval shows the notice again.  An error that
unwinds through nested compilation units (a refused compile, say) is counted
once for each in stderr ('caught 1 fatal ERROR condition' for one), even when
the code handled the error itself.  An undefined variable is reported at the
end of repl-eval's compilation unit, after a compile-file it called has
returned, so that compile-file's failure-p does not count it.

By default, a non-primitive result (list, array, CLOS instance, etc.) includes:
- 'result_object_id': ID for use with 'inspect-object' for deeper drill-down
- 'result_preview': A lightweight structural preview (kind, type, elements, etc.)

The preview reduces round-trips by providing immediate insight into the result structure.
Use 'inspect-object' only when you need to drill deeper than the preview shows.
Set retain_result=false for printed output without retaining the result or generating
preview handles. This leaves definitions, prior handles and debugger locals alone.

On MCP 2025-06-18 and later, structuredContent.outcome distinguishes 'returned',
'condition', 'diagnostics-unavailable', 'timeout' and 'worker-error' even at zero
output length. Check execution_status before retrying after a timeout or worker error.
If a per-worker setup hook delays this call, init_wait_ms reports that wait separately.
It consumes neither the queue nor the evaluation timeout.

When an error occurs, check the original backtrace first. SBCL can show locals
at its default optimization settings. 'error_context' includes stack frames
with the available locals. The backtrace in the content text lists them as
NAME = VALUE beneath each displayed frame.
Non-primitive locals can include 'object_id' for drill-down via 'inspect-object',
shown on the same line. A local with stack-allocated data keeps its text with
'object_id_omitted' because the data expires at unwind. The same flag marks
a container too large for the bounded lifetime check. In either case a heap
container can show immediate preview rows without IDs or continuations.
'locals_preview_frames' expands only the locals SBCL can already show. Set it
to N > 0 to see entries, elements or slots below non-primitive values in the
top N frames.
The backtrace holds the frames of the evaluated code, from the one that signalled
down to the form itself; repl-eval's own frames are not on it. SBCL's own frames
are named on one line without their locals, which 'error_context' keeps.
The 'locals_preview_skip_internal' parameter (default: true) skips SBCL's own
frames when counting frames for preview eligibility.
If a needed local is missing and the failure is safe to reproduce, recompiling
the function with (declare (optimize (debug 3))) may reveal it on the next run.

NOTE: When evaluating multiple forms, all forms are read in the specified
package before any evaluation begins. An (in-package ...) form only changes
*package* at eval-time, not at read-time, so subsequent forms may still be
read in the original package. Use separate repl-eval calls or specify the
'package' parameter instead."
 :args
 ((code :type :string :required t :description
   "Code string of one or more forms evaluated sequentially")
  (package :type :string :description
   "Existing package name (e.g., CL-USER); forms are read/evaluated there (default: CL-USER)")
  (print-level :type :integer :nullable t :json-name "print_level" :description
   "Result nesting depth (default and maximum 64). Backtrace locals default to 3.")
  (print-length :type :integer :nullable t :json-name "print_length" :description
   "Integer to limit the result's printed list length (omit to print it fully; backtrace locals
default to 10)")
  (timeout-seconds :type :number :positive t :description
   "Seconds to wait before timing out evaluation; positive (default: 300)")
  (queue-timeout-seconds :type :number :positive t :description
   "Seconds to wait for the assigned REPL, independent of evaluation (positive, capped at
86400). Reports queue_wait_ms and, when evaluated, evaluation_ms. Defaults to the RPC budget.")
  (max-output-length :type :integer :json-name "max_output_length" :description
   "Maximum characters for printed result/stdout/stderr; non-negative, and 0 suppresses output
(default: 50000)")
  (safe-read :type :boolean :nullable t :json-name "safe_read" :description
   "When true, disables #. reader evaluation for safety")
  (retain-result :type :boolean :default t :description
   "Keep the result for inspect-object (default: true). False also disables the result preview.")
  (include-result-preview :type :boolean :json-name "include_result_preview"
   :default t :description
   "Include a preview for retained non-primitive results (default: true)")
  (preview-max-depth :type :integer :json-name "preview_max_depth" :description
   "Max nesting depth for preview (default: 1)")
  (preview-max-elements :type :integer :json-name "preview_max_elements"
   :description "Max elements per collection in preview (default: 8)")
  (locals-preview-frames :type :integer :json-name "locals_preview_frames"
   :description
   "Number of top stack frames to include local variable previews on error (default: 0)")
  (locals-preview-max-depth :type :integer :json-name
   "locals_preview_max_depth" :description
   "Max nesting depth for local variable previews (default: 1)")
  (locals-preview-max-elements :type :integer :json-name
   "locals_preview_max_elements" :description
   "Max elements per collection in local variable previews (default: 5)")
  (locals-preview-skip-internal :type :boolean :json-name
   "locals_preview_skip_internal" :default t :description
   "Skip SBCL's own frames when counting for preview eligibility (default: true)"))
 :body
 (progn
   (%validate-eval-limits args)
   (%publish-eval-outcome
    (with-proxy-dispatch (id "worker/eval"
                            (%eval-worker-params
                             (make-ht "code" code
                                      "package" package
                                      "print_level" print-level
                                      "print_length" print-length
                                      "timeout_seconds" timeout-seconds
                                      "max_output_length" max-output-length
                                      "safe_read" safe-read
                                      "include_result_preview" include-result-preview
                                      "preview_max_depth" preview-max-depth
                                      "preview_max_elements" preview-max-elements
                                      "locals_preview_frames" locals-preview-frames
                                      "locals_preview_max_depth" locals-preview-max-depth
                                      "locals_preview_max_elements" locals-preview-max-elements
                                      "locals_preview_skip_internal" locals-preview-skip-internal)
                             retain-result queue-timeout-seconds))
      (let ((start (when queue-timeout-seconds (get-internal-real-time))))
        (multiple-value-bind (printed raw-value stdout stderr error-context timed-out)
            (repl-eval code :package (or package *package*) :print-level print-level
             :print-length print-length
             :timeout-seconds (or timeout-seconds 300)
             :max-output-length max-output-length :safe-read safe-read
             :locals-preview-frames locals-preview-frames :locals-preview-max-depth
             locals-preview-max-depth :locals-preview-max-elements
             locals-preview-max-elements :locals-preview-skip-internal
             locals-preview-skip-internal)
          (result id
                  (build-eval-response printed raw-value stdout stderr error-context
                                       :evaluation-start start
                                       :retain-result retain-result
                                       :include-result-preview include-result-preview
                                       :preview-max-depth (or preview-max-depth 1)
                                       :preview-max-elements (or preview-max-elements 8)
                                       :max-output-length max-output-length
                                       :timed-out timed-out)))))
    (protocol-version state))))
