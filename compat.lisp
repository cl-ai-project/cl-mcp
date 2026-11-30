(uiop:define-package #:cl-mcp/compat
  (:use #:cl)
  (:import-from #:cl-mcp/main #:run)
  (:import-from #:cl-mcp/ext/scaffold)
  (:import-from #:cl-mcp/ext/clhs)
  (:import-from #:cl-mcp/src/tools/registry #:set-default-tool-groups)
  (:export #:run))

(in-package #:cl-mcp/compat)

(set-default-tool-groups '(:scaffold :clhs))
