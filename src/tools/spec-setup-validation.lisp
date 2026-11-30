;;;; Validate a spec request whose worker could not load its provider.

(defpackage #:cl-mcp/src/tools/spec-setup-validation
  (:use #:cl)
  (:import-from #:cl-mcp/src/tools/spec-entry #:spec-read-argument-response #:spec-check-response)
  (:import-from #:cl-mcp/src/tools/spec-input #:spec-input-response)
  (:import-from #:cl-mcp/src/tools/spec-batch #:spec-batch-response)
  (:export #:spec-argument-error-response))

(in-package #:cl-mcp/src/tools/spec-setup-validation)

(declaim (optimize (debug 3) (safety 3)))

(defun spec-argument-error-response (method params)
  "Return METHOD's ordinary argument error for PARAMS when it can be known without the worker.
Return NIL when the request would need its registry, a loaded wrapper or a live input."
  (cond
    ((equal method "worker/spec-check") (spec-check-response params :validate-only t))
    ((equal method "worker/spec-check-input") (spec-input-response params :validate-only t))
    ((equal method "worker/spec-check-batch") (spec-batch-response params :validate-only t))
    (t (spec-read-argument-response method params))))
