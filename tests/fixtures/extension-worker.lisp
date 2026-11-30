(defpackage #:cl-mcp/tests/fixtures/extension-worker
  (:use #:cl)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/worker/fasl-cache #:*worker-fasl-cache*)
  (:import-from #:cl-mcp/worker #:register-worker-handler)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht #:text-content))

(in-package #:cl-mcp/tests/fixtures/extension-worker)

(defun greet (params)
  (declare (ignore params))
  (let* ((source (merge-pathnames "example.lisp" *project-root*))
         (fasl (asdf:apply-output-translations (compile-file-pathname source))))
    (make-ht "content" (text-content "hello from worker")
             "isolated" (and *worker-fasl-cache*
                             (not (null (uiop:subpathp fasl *worker-fasl-cache*)))))))

(register-worker-handler "worker/fixture-greet" #'greet)
