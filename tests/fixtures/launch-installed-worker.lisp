;;;; Run in a clean parent process, from the install-path worker launch test.
(require :asdf)
(asdf:load-system "cl-mcp/src/worker-client")

(let ((install (uiop:getenv "CL_MCP_TEST_INSTALL"))
      (clean (uiop:getenv "CL_MCP_TEST_CLEAN_SBCL")))
  (assert (equal install (uiop:native-namestring (asdf:system-source-directory :cl-mcp))))
  (when clean
    (assert (not (find-package :ql)))
    (setf cl-mcp/src/worker-client::*cached-sbcl-path* clean))
  (let ((worker (cl-mcp/src/worker-client:spawn-worker))
        (params (make-hash-table :test 'equal)))
    (uiop:quit
     (unwind-protect
          (progn
            (setf (gethash "code" params)
                  (write-to-string
                   `(progn
                      (assert (null (find-package :cl-mcp/src/utils/clgrep)))
                      (let ((file (truename (asdf:system-relative-pathname
                                             :cl-mcp "src/worker/main.lisp"))))
                        (assert (equal (list file)
                                       (uiop:symbol-call :cl-mcp/src/utils/file-discovery
                                                         :collect-target-files file))))
                      ,@(when clean '((assert (null (find-package :ql)))))
                      (+ 40 2))
                   :readably t))
            (let* ((reply (cl-mcp/src/worker-client:worker-rpc worker "worker/eval" params))
                   (text (gethash "text" (aref (gethash "content" reply) 0))))
              (when (gethash "error_context" reply)
                (error "Installed worker probe failed: ~A" text))
              (parse-integer text)))
       (cl-mcp/src/worker-client:kill-worker worker)))))
