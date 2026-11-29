(uiop:define-package #:cl-mcp/http
  (:use #:cl)
  (:import-from #:cl-mcp/server)
  (:use-reexport #:cl-mcp/src/http))

(in-package #:cl-mcp/http)
