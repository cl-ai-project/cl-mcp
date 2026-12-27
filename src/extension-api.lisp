;;;; Legacy public symbols shared with independently loadable tool implementations.

(in-package #:cl-user)

;; The implementation packages own these symbols in already-running images. Give new
;; images the same symbols without pulling the handlers into the server's ASDF graph.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (unless (find-package '#:cl-mcp/src/clhs)
    (defpackage #:cl-mcp/src/clhs
      (:use #:cl)
      (:export #:clhs-lookup)))
  (unless (find-package '#:cl-mcp/src/project-scaffold)
    (defpackage #:cl-mcp/src/project-scaffold
      (:use #:cl)
      (:export #:project-scaffold #:write-scaffold)))
  (unless (find-package '#:cl-mcp/src/tools/spec-tools)
    (defpackage #:cl-mcp/src/tools/spec-tools
      (:use #:cl)
      (:export #:spec-list #:spec-symbol #:spec-describe #:spec-check
               #:spec-check-input #:spec-check-batch))))

(defpackage #:cl-mcp/extension-api
  ;; A source read can intern a provider's future import in its home package.
  ;; Each provider uses UIOP:DEFINE-PACKAGE to install the intended symbol on load.
  (:use #:cl)
  (:import-from #:cl-mcp/src/clhs #:clhs-lookup)
  (:import-from #:cl-mcp/src/project-scaffold #:project-scaffold)
  (:import-from #:cl-mcp/src/tools/spec-tools
                #:spec-list #:spec-symbol #:spec-describe #:spec-check
                #:spec-check-input #:spec-check-batch)
  (:export #:clhs-lookup #:project-scaffold
           #:spec-list #:spec-symbol #:spec-describe #:spec-check
           #:spec-check-input #:spec-check-batch))

(in-package #:cl-mcp/src/clhs)

(defun clhs-lookup (query &key (include-content t) brief offset)
  "Look up QUERY in the Common Lisp HyperSpec.
QUERY can be either:
  - A symbol name (e.g., 'loop', 'format', 'handler-case')
  - A section number (e.g., '22.3', '3.1.2')
  - One entry of a name that has several (e.g., 'list (system class)')
  - A FORMAT directive ('~A') or LOOP keyword ('maximize')
OFFSET is the character of the page's text to start from.

Returns a hash table with:
  - symbol or section: The query identifier
  - url: The HyperSpec URL (file:// or http://)
  - source: 'local' or 'remote'
  - content: Extracted text content (when INCLUDE-CONTENT is true and local)
  - next_offset: where to read on, when the content was cut
  - entry, other_entries: which entry this is and the queries for the others,
    for a name that has several"
  (let ((lookup '%lookup-query))
    (unless (fboundp lookup)
      (cl-mcp/src/tools/registry:ensure-tool-group-loaded :clhs))
    (funcall (symbol-function lookup) query :include-content include-content
                                              :brief brief :offset offset)))

(in-package #:cl-mcp/src/project-scaffold)

(defun write-scaffold (&key name description author license destination overwrite framework language)
  "Generate a scaffold and return its target path, generated files, and framework.
LANGUAGE may be \"coalton\" when the scaffold and Coalton tool groups are enabled.
OVERWRITE replaces only a directory whose ownership and unchanged contents
this server can verify. The old tree is renamed aside and verified again
before the new one is published. On failure, restore the original directory.
A successful replacement keeps the old tree under :LEFTOVER-BACKUP so
writes through open files still have a destination. :ARCHIVED-BACKUP-ASD
reports whether its system definition was moved out of ASDF discovery."
  (unless (fboundp '%write-scaffold)
    (cl-mcp/src/tools/registry:ensure-tool-group-loaded :scaffold))
  (funcall (symbol-function '%write-scaffold)
           :name name :description description :author author :license license
           :destination destination :overwrite overwrite :framework framework :language language))
