(uiop:define-package #:cl-mcp/server
  (:use #:cl)
  (:use-reexport #:cl-mcp/src/run #:cl-mcp/src/tcp)
  (:import-from #:cl-mcp/src/protocol #:process-json-line)
  (:import-from #:cl-mcp/src/tools/registry #:register-tool #:register-tool-group-instructions)
  (:import-from #:cl-mcp/src/tools/define-tool #:define-tool)
  (:import-from #:cl-mcp/src/proxy #:with-proxy-dispatch)
  (:export #:process-json-line
           #:define-tool #:register-tool #:register-tool-group-instructions #:with-proxy-dispatch))

(in-package #:cl-mcp/server)
