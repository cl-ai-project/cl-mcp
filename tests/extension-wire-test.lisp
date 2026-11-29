(defpackage #:cl-mcp/tests/extension-wire-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:import-from #:cl-mcp/src/tools/registry #:set-enabled-tool-groups)
  (:import-from #:cl-mcp/tests/spec-wire-test
                #:with-wire-server #:with-session #:%request #:%tool #:%tool-names)
  (:import-from #:cl-mcp/specs/spec-response-fixtures #:json-at #:json-true-p))

(in-package #:cl-mcp/tests/extension-wire-test)

(deftest disabled-parent-tools-explain-how-to-enable-them
  (with-wire-server (port :worker-pool nil :tool-groups nil)
    (with-session (client port)
      (dolist (entry '(("clhs-lookup" "MCP_ENABLE_TOOL_GROUPS=clhs")
                       ("project-scaffold" "MCP_ENABLE_TOOL_GROUPS=scaffold")))
        (let* ((response (%request client "tools/call"
                                   (make-ht "name" (first entry) "arguments" (make-ht))))
               (problem (json-at response "error")))
          (ok (eql -32601 (json-at problem "code")))
          (ok (search (second entry) (or (json-at problem "message") ""))))))))

(defun worker-greeting (client)
  (nth-value 1 (%tool client "fixture-greet")))

(deftest declared-extension-runs-in-the-assigned-worker
  (asdf:load-system "cl-mcp/tests/fixtures/extension-manifest")
  (with-wire-server (port :worker-pool t :tool-groups nil)
    (with-session (client port)
      (let ((root (uiop:native-namestring (asdf:system-source-directory "cl-mcp")))
            (code "(defparameter cl-user::*extension-marker* (list 73 91))")
            (marker nil))
        (%tool client "fs-set-project-root" "path" root)
        (%tool client "repl-eval" "code" code)
        (setf marker (json-at (%tool client "repl-eval" "code" "cl-user::*extension-marker*")
                              "result_object_id"))
        (ok (stringp marker))
        (ok (not (member "fixture-greet" (%tool-names client) :test #'equal)))
        (set-enabled-tool-groups '(:fixture-extension))
        (ok (= 1 (count "fixture-greet" (%tool-names client) :test #'equal)))
        (%tool client "repl-eval" "code" "(asdf:clear-output-translations)")
        (multiple-value-bind (reply greeting) (%tool client "fixture-greet")
          (ok (equal "hello from worker" greeting))
          (ok (json-true-p (json-at reply "isolated"))))
        (ok (search "73" (nth-value 1 (%tool client "inspect-object" "id" marker))))
        (ok (search root (nth-value 1
                           (%tool client "repl-eval" "code"
                                  "(namestring cl-mcp/src/project-root:*project-root*)"))))
        (let ((reset (%tool client "pool-kill-worker" "reset" t)))
          (ok (json-true-p (json-at reset "reset"))))
        (ok (equal "hello from worker" (worker-greeting client))))))
  (with-wire-server (port :worker-pool nil :tool-groups '(:fixture-extension))
    (with-session (client port)
      (ok (equal "hello from attached Lisp" (worker-greeting client))))))
