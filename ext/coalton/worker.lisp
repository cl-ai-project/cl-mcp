(defpackage #:cl-mcp/ext/coalton/worker
  (:use #:cl)
  (:import-from #:cl-mcp/ext/coalton/runtime #:registered-metadata)
  (:import-from #:cl-mcp/ext/coalton/instances #:list-instances-response)
  (:import-from #:cl-mcp/worker #:register-worker-handler))

(in-package #:cl-mcp/ext/coalton/worker)

(register-worker-handler "worker/coalton-metadata" #'registered-metadata)

(register-worker-handler "worker/coalton-list-instances" #'list-instances-response)
