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
                #:make-ht #:result #:arg-validation-error)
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
            (dolist (key '("execution_status" "result_object_id"))
              (when (gethash key report)
                (setf (gethash key data) (gethash key report))))
            (setf (gethash "structuredContent" report) data))
          (remhash "structuredContent" report))))
  reply)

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

When the result is a non-primitive object (not a number, string, symbol, or character),
the response includes:
- 'result_object_id': ID for use with 'inspect-object' for deeper drill-down
- 'result_preview': A lightweight structural preview (kind, type, elements, etc.)

The preview reduces round-trips by providing immediate insight into the result structure.
Use 'inspect-object' only when you need to drill deeper than the preview shows.

On MCP 2025-06-18 and later, structuredContent.outcome distinguishes 'returned',
'condition', 'diagnostics-unavailable', 'timeout' and 'worker-error' even at zero
output length. Check execution_status before retrying after a timeout or worker error.

When an error occurs, 'error_context' includes stack frames with local variables,
and the backtrace in the content text lists each displayed frame's locals as
NAME = VALUE beneath it.
Non-primitive locals include 'object_id' for drill-down via 'inspect-object',
shown on the same line.
Set 'locals_preview_frames' > 0 to auto-expand local variable previews in top N frames,
providing immediate insight without extra inspect-object calls during debugging: a
non-primitive local in one of those frames has its entries, elements or slots
written out under it instead of only its printed form.
The backtrace holds the frames of the evaluated code, from the one that signalled
down to the form itself; repl-eval's own frames are not on it. SBCL's own frames
are named on one line without their locals, which 'error_context' keeps.
The 'locals_preview_skip_internal' parameter (default: true) skips SBCL's own
frames when counting frames for preview eligibility.
NOTE: Local variable capture requires (declare (optimize (debug 3))) in the function.
SBCL's default optimization does not preserve locals for inspection.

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
  (timeout-seconds :type :number :json-name "timeout_seconds" :description
   "Seconds to wait before timing out evaluation; positive (default: 300)")
  (max-output-length :type :integer :json-name "max_output_length" :description
   "Maximum characters for printed result/stdout/stderr; non-negative, and 0 suppresses output
(default: 50000)")
  (safe-read :type :boolean :nullable t :json-name "safe_read" :description
   "When true, disables #. reader evaluation for safety")
  (include-result-preview :type :boolean :json-name "include_result_preview"
   :default t :description
   "Include structural preview of non-primitive results (default: true)")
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
 (%publish-eval-outcome
  (with-proxy-dispatch (id "worker/eval"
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
                                   "locals_preview_skip_internal" locals-preview-skip-internal))
    ;; Fallback: inline execution (default when *use-worker-pool* is nil)
    ;;
    ;; Validated and defaulted here to match what the worker handler does, so
    ;; the same input means the same thing with and without the worker pool:
    ;; without this a zero ran unbounded here while the worker rejected it, and
    ;; an omitted value ran unbounded here while the worker enforced 300 s.
    (when (and timeout-seconds (not (plusp timeout-seconds)))
      (error 'arg-validation-error
             :arg-name "timeout_seconds"
             :message "timeout_seconds must be a positive number"))
    ;; Likewise: the worker rejects a negative max_output_length with a message
    ;; naming the argument, while the inline path would hand it to repl-eval
    ;; and get a raw TYPE-ERROR off its declaimed ftype instead.  The JSON
    ;; schema can only say "integer", so the range has to be checked here.
    (when (and max-output-length
               (not (and (integerp max-output-length)
                         (not (minusp max-output-length)))))
      (error 'arg-validation-error
             :arg-name "max_output_length"
             :message "max_output_length must be a non-negative integer"))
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
                                   :include-result-preview include-result-preview
                                   :preview-max-depth (or preview-max-depth 1)
                                   :preview-max-elements (or preview-max-elements 8)
                                   :max-output-length max-output-length
                                   :timed-out timed-out))))
  (protocol-version state)))
