;;;; src/inspect.lisp

(defpackage #:cl-mcp/src/inspect
  (:use #:cl)
  (:import-from #:cl-mcp/src/inspect-core
                #:inspect-object-by-id #:generate-result-preview #:format-inspect-elements)
  (:import-from #:cl-mcp/src/tools/response-builders
                #:build-inspect-response)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result)
  (:import-from #:cl-mcp/src/tools/define-tool
                #:define-tool)
  (:import-from #:cl-mcp/src/state #:protocol-version)
  (:import-from #:cl-mcp/src/proxy
                #:with-proxy-dispatch)
  (:export #:inspect-object-by-id
           #:generate-result-preview
           #:format-inspect-elements))

(in-package #:cl-mcp/src/inspect)

;;; Type-specific inspection functions

;;; MCP Tool Definition

(defun %publish-inspection-failure (reply version)
  "Expose a coded inspection error to clients that keep only standard MCP fields."
  (let ((result (gethash "result" reply)))
    (when (and version (string>= version "2025-06-18") (hash-table-p result)
               (gethash "isError" result) (gethash "code" result))
      (let ((data (make-ht "code" (gethash "code" result))))
        (when (gethash "reason" result)
          (setf (gethash "reason" data) (gethash "reason" result)))
        (setf (gethash "structuredContent" result) data))))
  reply)

(define-tool "inspect-object"
  :description "Inspect an object's internal structure by ID.
Objects are registered when repl-eval returns non-primitive values (result_object_id field),
and by run-tests for its failures (failures_index and the [object-id: ...] markers
in its text).
Use this to drill down into complex data structures like CLOS instances, structures, lists, arrays, and hash-tables.
An object id is an opaque string such as \"o-4f1c9a0e7b2d58c3a91e06f2d7b48c5e-17\", valid only in the
worker image that issued it. An error's code is OBJECT_STALE for a different session,
REPL or registry generation, INVALID_OBJECT_ID for a malformed string, and OBJECT_NOT_FOUND
for an unavailable id in this generation (reason: evicted or unissued).
The registry holds 1000 ids. Inspecting an id refreshes it. When the id limit cuts a page short,
pass meta.continuation as the arguments of the next inspect-object call."
  :args ((object-id :type :string :json-name "id" :required t
                    :description "Object ID (a string) from repl-eval result_object_id, an [object-id: ...] marker, or a previous inspection")
         (max-depth :type :integer :json-name "max_depth"
                    :description "Levels of nested objects to expand in place (default=1: the
object's own elements, entries or slots are listed and nested objects appear as object-id refs; 0
behaves like 1)")
         (max-elements :type :integer :json-name "max_elements"
                       :description "Maximum elements for lists/arrays/hash-tables (default=50)")
         (offset :type :integer :json-name "offset"
                 :description "Skip this many elements, entries or slots of the root (default=0)"))
  :body
  (%publish-inspection-failure
   (with-proxy-dispatch (id "worker/inspect-object"
                           (make-ht "id" object-id
                                    "max_depth" max-depth
                                    "max_elements" max-elements
                                    "offset" offset))
     (result id (build-inspect-response
                 (inspect-object-by-id object-id
                                       :max-depth (or max-depth 1)
                                       :max-elements (or max-elements 50)
                                       :offset (or offset 0)))))
   (protocol-version state)))
