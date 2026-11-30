(uiop:define-package #:cl-mcp/source
  (:use #:cl)
  (:use-reexport #:cl-mcp/src/source-reader)
  (:import-from #:cl-mcp/src/utils/lenient-read #:call-with-lenient-packages)
  (:export #:call-with-lenient-packages))

(in-package #:cl-mcp/source)
