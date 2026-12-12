(uiop:define-package #:cl-mcp/source
  (:use #:cl)
  (:import-from #:cl-mcp/src/source-document
                #:source-document #:make-source-document #:document-text
                #:document-nodes #:document-read-error #:document-position
                #:document-line-bounds #:document-list-spans #:document-slice
                #:source-span #:span-start #:span-end #:span-start-line
                #:span-end-line #:span-unterminated-p)
  (:import-from #:cl-mcp/src/cst
                #:parse-source-document #:node-span #:source-form-body #:wrapper-definitions)
  (:export #:source-document #:make-source-document #:parse-source-document
           #:document-text #:document-nodes #:document-read-error #:document-position
           #:document-line-bounds #:document-list-spans #:document-slice
           #:source-span #:span-start #:span-end #:span-start-line
           #:span-end-line #:span-unterminated-p
           #:node-span #:source-form-body #:wrapper-definitions)
  (:use-reexport #:cl-mcp/src/source-reader)
  (:import-from #:cl-mcp/src/utils/lenient-read #:call-with-lenient-packages)
  (:export #:call-with-lenient-packages))

(in-package #:cl-mcp/source)
