(uiop:define-package #:cl-mcp/worker
  (:use #:cl)
  (:use-reexport #:cl-mcp/src/worker/main)
  (:import-from #:cl-mcp/src/worker/handlers #:register-worker-handler)
  (:export #:register-worker-handler))

(in-package #:cl-mcp/worker)
