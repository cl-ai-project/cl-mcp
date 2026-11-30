(defpackage #:cl-mcp/tests/lisp-macroexpand-worker-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok #:skip)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/protocol #:make-state #:process-json-line)
  (:import-from #:cl-mcp/src/proxy #:*use-worker-pool*)
  (:import-from #:cl-mcp/src/state #:*current-session-id* #:protocol-version)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:import-from #:cl-mcp/src/utils/sanitize #:encode-json-line)
  (:import-from #:cl-mcp/tests/test-helpers #:spawn-available-p #:with-pool))

(in-package #:cl-mcp/tests/lisp-macroexpand-worker-test)

(deftest file-expansion-uses-the-worker-readtable
  (if (not (spawn-available-p))
      (skip "Worker spawning is unavailable")
      (let* ((*project-root* (asdf:system-source-directory "cl-mcp"))
             (*current-session-id* "macroexpand-readtable-test")
             (*use-worker-pool* t)
             (directory (ensure-directories-exist (merge-pathnames "tests/tmp/" *project-root*)))
             (state (make-state))
             (request-id 0))
        (setf (protocol-version state) "2025-11-25")
        (flet ((call-tool (name &rest arguments)
                 (let ((yason:*parse-json-arrays-as-vectors* t))
                   (yason:parse
                    (process-json-line
                     (encode-json-line
                      (make-ht "jsonrpc" "2.0" "id" (incf request-id) "method" "tools/call"
                               "params" (make-ht "name" name "arguments" (apply #'make-ht arguments))))
                     state)))))
          (uiop:with-temporary-file (:pathname path :stream stream :directory directory :type "lisp")
            (write-string "(defpackage #:cl-mcp-macroexpand-worker-fixture (:use #:cl))
(in-package #:cl-mcp-macroexpand-worker-fixture)
(named-readtables:defreadtable worker-syntax
  (:merge :standard)
  (:macro-char #\\! (lambda (stream char)
                    (declare (ignore stream char))
                    :read-in-worker)))
(named-readtables:defreadtable final-syntax
  (:merge :standard)
  (:macro-char #\\! (lambda (stream char)
                    (declare (ignore char))
                    (read-char stream)
                    :read-after-switch)))
(defmacro define-probe (name value)
  (declare (ignore name))
  (list 'quote value))
(defun in-readtable (value)
  value)
(named-readtables:in-readtable worker-syntax)
(in-readtable :ordinary-data)
(define-probe sample !)
(named-readtables:in-readtable final-syntax)
(define-probe later !))
(named-readtables:in-readtable :current)
(define-probe after-current !))
(named-readtables:in-readtable nil)
(define-probe after-reset !)
"
                          stream)
            :close-stream
            (with-pool ()
              (let* ((code (format nil "(assert (notany #'find-package '~S)) (load ~S)"
                                   '("CL-MCP/SRC/TOOLS/REGISTRY" "CL-MCP/SRC/PROXY"
                                     "CL-MCP/SRC/POOL" "CL-MCP/SRC/LISP-MACROEXPAND")
                                   (namestring path)))
                     (loaded (call-tool "repl-eval" "code" code))
                     (payload (gethash "result" loaded)))
                (ok (and payload
                         (not (gethash "isError" payload))
                         (not (gethash "error_context" payload)))
                    (format nil "Fixture load in the worker: ~A" (encode-json-line loaded))))
              (ok (null (find-package "CL-MCP-MACROEXPAND-WORKER-FIXTURE"))
                  "The readtable's package exists exclusively in the worker")
              (let ((worker-rpc cl-mcp/src/proxy::%cached-worker-rpc%)
                    (methods nil))
                (progv '(cl-mcp/src/proxy::%cached-worker-rpc%)
                    (list (lambda (worker method params &rest options)
                            (push method methods)
                            (apply worker-rpc worker method params options)))
                  (dolist (options '(nil
                                     ("readtable" "cl-mcp-macroexpand-worker-fixture:worker-syntax")))
                    (setf methods nil)
                    (let* ((wire (apply #'call-tool "lisp-macroexpand"
                                        "path" (enough-namestring path *project-root*)
                                        "form_type" "define-probe" "form_name" "sample"
                                        options))
                           (result (gethash "result" wire))
                           (content (and result (gethash "content" result))))
                      (ok (and result (eql (gethash "count" result) 1))
                          (format nil "One expansion from ~S: ~A"
                                  options (encode-json-line wire)))
                      (ok (and content
                               (search "':read-in-worker" (gethash "text" (aref content 0))))
                          "The worker's reader macro supplies the expansion value")
                      (ok (equal methods '("worker/macroexpand"))
                          "One worker RPC resolves and expands the form")))))
              (dolist (example '(("later" "':read-after-switch")
                                 ("after-current" "':read-after-switch")
                                 ("after-reset" "'!")))
                (destructuring-bind (name expansion) example
                  (let* ((wire (call-tool "lisp-macroexpand"
                                          "path" (enough-namestring path *project-root*)
                                          "form_type" "define-probe" "form_name" name))
                         (payload (gethash "result" wire))
                         (content (and payload (gethash "content" payload))))
                    (ok (and content (search expansion (gethash "text" (aref content 0))))
                        (format nil "Form ~A expands under its active readtable" name)))))
              (let ((stale-root (uiop:pathname-parent-directory-pathname *project-root*)))
                (uiop:with-temporary-file (:pathname outside :stream source
                                           :directory stale-root :type "lisp")
                  (write-string "(when t :outside)" source)
                  :close-stream
                  (let* ((code (format nil "(setf cl-mcp/src/project-root:*project-root* #P~S)"
                                       (namestring stale-root)))
                         (set-root (gethash "result" (call-tool "repl-eval" "code" code))))
                    (ok (and set-root (not (gethash "error_context" set-root)))
                        "The same worker now has a stale root"))
                  (let* ((wire (call-tool "lisp-macroexpand" "path" (namestring outside)
                                          "form_type" "when" "form_name" "t"))
                         (result (gethash "result" wire))
                         (message (and result (gethash "text" (aref (gethash "content" result) 0)))))
                    (ok (and result (gethash "isError" result)
                             (or (search "outside project root" message)
                                 (search "Read not permitted" message)))
                        "The stale worker root cannot allow a file outside the session root"))))
              (let* ((path (enough-namestring path *project-root*))
                     (current (call-tool "lisp-macroexpand" "path" path
                                         "form_type" "define-probe" "form_name" "missing"))
                     (payload (gethash "result" current)))
                (ok (and payload (gethash "isError" payload))
                    "Current MCP uses a tool error for a missing form")
                (setf (protocol-version state) "2025-06-18")
                (let* ((legacy (call-tool "lisp-macroexpand" "path" path
                                          "form_type" "define-probe" "form_name" "missing"))
                       (error (gethash "error" legacy)))
                  (ok (and error (eql -32603 (gethash "code" error))
                           (search "not found" (gethash "message" error)))
                      "Older MCP receives the same missing-form JSON-RPC error")
                  (let* ((legacy (call-tool "lisp-macroexpand" "path" path
                                            "form_type" "define-probe" "form_name" "sample"
                                            "readtable" "unregistered-macroexpand-readtable"))
                         (error (gethash "error" legacy)))
                    (ok (and error (eql -32602 (gethash "code" error))
                             (search "this worker" (gethash "message" error))
                             (search "load-system" (gethash "message" error)))
                        "A missing readtable tells the client how to load it"))
                  (let* ((legacy (call-tool "lisp-macroexpand" "path" path
                                            "form_type" "define-probe" "form_name" "sample"
                                            "readtable" "cl-mcp-unloaded-test-package:syntax"))
                         (error (gethash "error" legacy)))
                    (ok (and error (eql -32603 (gethash "code" error))
                             (search "load-system" (gethash "message" error)))
                        "A missing readtable package also points to load-system"))
                  (let* ((legacy (call-tool "lisp-macroexpand" "path" path
                                            "form_type" "define-probe" "form_name" "sample"
                                            "readtable" "cl-mcp-macroexpand-worker-fixture:typo"))
                         (error (gethash "error" legacy))
                         (probe (call-tool "repl-eval" "code"
                                           "(nth-value 1 (find-symbol \"TYPO\"
                                              \"CL-MCP-MACROEXPAND-WORKER-FIXTURE\"))"))
                         (result (gethash "result" probe)))
                    (ok (and error (eql -32602 (gethash "code" error)))
                        "An unregistered name keeps the legacy validation code")
                    (ok (and result
                             (string= "nil" (gethash "text" (aref (gethash "content" result) 0))))
                        "A misspelled readtable leaves the worker's package unchanged"))))))))))
