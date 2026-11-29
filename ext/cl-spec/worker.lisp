;;;; cl-spec answers come from the worker that owns the session's registry.

(defpackage #:cl-mcp/ext/cl-spec/worker
  (:use #:cl)
  (:import-from #:cl-mcp/worker #:register-worker-handler)
  (:import-from #:cl-mcp/src/tools/spec-input #:spec-input-response)
  (:import-from #:cl-mcp/src/tools/spec-batch #:spec-batch-response)
  (:import-from #:cl-mcp/src/tools/spec-entry
                #:spec-list-response #:spec-symbol-response
                #:spec-describe-response #:spec-check-response))

(in-package #:cl-mcp/ext/cl-spec/worker)

(defun %handle-spec-symbol (params)
  (unless (gethash "symbol" params)
    (error "symbol is required"))
  (spec-symbol-response params))

(defun %handle-spec-describe (params)
  (unless (and (gethash "kind" params) (gethash "name" params))
    (error "kind and name are required"))
  (spec-describe-response params))

(register-worker-handler "worker/spec-list" #'spec-list-response)
(register-worker-handler "worker/spec-symbol" #'%handle-spec-symbol)
(register-worker-handler "worker/spec-describe" #'%handle-spec-describe)
(register-worker-handler "worker/spec-check" #'spec-check-response)
(register-worker-handler "worker/spec-check-input" #'spec-input-response)
(register-worker-handler "worker/spec-check-batch" #'spec-batch-response)
