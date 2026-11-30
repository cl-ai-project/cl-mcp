;;;; Validate a spec request whose worker could not load its provider.

(defpackage #:cl-mcp/src/tools/spec-setup-validation
  (:use #:cl)
  (:import-from #:cl-mcp/src/spec-adapter-report #:%list-argument-error #:%describe-argument-error)
  (:import-from #:cl-mcp/src/tools/spec-entry
                #:%positive-integer-arg #:%string-arg #:%argument-error-response
                #:spec-check-response)
  (:import-from #:cl-mcp/src/tools/spec-response-builders
                #:build-spec-list-response #:build-spec-symbol-response
                #:build-spec-describe-response)
  (:import-from #:cl-mcp/src/tools/spec-input #:spec-input-response)
  (:import-from #:cl-mcp/src/tools/spec-batch #:spec-batch-response)
  (:export #:spec-argument-error-response))

(in-package #:cl-mcp/src/tools/spec-setup-validation)

(declaim (optimize (debug 3) (safety 3)))

(defun %read-error-response (params builder &optional integer-key check-options)
  (let ((message (or (when integer-key (nth-value 1 (%positive-integer-arg params integer-key nil)))
                     (nth-value 1 (%positive-integer-arg params "timeout_seconds" nil))
                     (when check-options (funcall check-options)))))
    (when message (%argument-error-response message builder))))

(defun spec-argument-error-response (method params)
  "Return METHOD's ordinary argument error for PARAMS when it can be known without the worker.
Return NIL when the request would need its registry, a loaded wrapper or a live input."
  (cond
    ((equal method "worker/spec-list")
     (%read-error-response
      params #'build-spec-list-response "limit"
      (lambda ()
        (%list-argument-error (or (%string-arg params "kind") "both") (%string-arg params "package")
                              (or (gethash "package_mode" params) "home")
                              (or (gethash "detail" params) "full")))))
    ((equal method "worker/spec-symbol")
     (%read-error-response params #'build-spec-symbol-response))
    ((equal method "worker/spec-describe")
     (%read-error-response
      params #'build-spec-describe-response "max_chars"
      (lambda ()
        (%describe-argument-error (gethash "kind" params) (or (gethash "detail" params) "full")
                                  (gethash "case" params)))))
    ((equal method "worker/spec-check") (spec-check-response params :validate-only t))
    ((equal method "worker/spec-check-input") (spec-input-response params :validate-only t))
    ((equal method "worker/spec-check-batch") (spec-batch-response params :validate-only t))))
