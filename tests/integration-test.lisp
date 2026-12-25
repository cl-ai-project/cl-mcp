;;;; tests/integration-test.lisp

(defpackage #:cl-mcp/tests/integration-test
  (:use #:cl)
  (:import-from #:cl-mcp/tests/diagnostic-helpers
                #:stable-reader-message #:check-diagnostic-limits)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/protocol #:process-json-line)
  (:import-from #:cl-mcp/src/proxy
                #:*use-worker-pool*)
  (:shadowing-import-from #:cl-mcp/tests/client-json #:parse))

(in-package #:cl-mcp/tests/integration-test)

(defvar *integration-context-ready* nil
  "When true, this test image has loaded cl-mcp/main and initialized
project root for integration tool calls.")

(defun %project-root-string ()
  "Return absolute project root path for integration tests."
  (handler-case
      (namestring
       (uiop/pathname:ensure-directory-pathname
        (asdf:system-source-directory "cl-mcp")))
    (error ()
      (namestring (uiop/pathname:ensure-directory-pathname (uiop:getcwd))))))

(defun %ensure-integration-context ()
  "Load tool definitions and set project root so this file can run in isolation."
  (unless *integration-context-ready*
    (asdf:load-system "cl-mcp/main")
    (let* ((root (%project-root-string))
           (pkg (or (find-package "CL-MCP/SRC/FS")
                    (error "CL-MCP/SRC/FS package not found after load-system")))
           (setter (or (find-symbol "FS-SET-PROJECT-ROOT" pkg)
                       (error "FS-SET-PROJECT-ROOT not found in CL-MCP/SRC/FS"))))
      (funcall setter root)
      (setf *integration-context-ready* t))))

(defun %pjl (line &rest args)
  "Call process-json-line with worker pool disabled for inline testing."
  (%ensure-integration-context)
  (let ((*use-worker-pool* nil))
    (apply #'process-json-line line args)))

(deftest repl-eval-debug-flow
  (testing "agent fixes wrong arity using code-find and fs-read-file"
    ;; 1) Intentionally call version with a wrong argument to get an error.
    (let* ((req1 (concatenate
                  'string
                  "{\"jsonrpc\":\"2.0\",\"id\":100,\"method\":\"tools/call\","
                  "\"params\":{\"name\":\"repl-eval\","
                  "\"arguments\":{\"code\":\"(cl-mcp:version :extra)\"}}}"))
           (resp1 (%pjl req1))
           (obj1 (parse resp1))
           (result1 (gethash "result" obj1))
           (content1 (and result1 (gethash "content" result1)))
           (first1 (and (arrayp content1) (> (length content1) 0) (aref content1 0)))
           (text1 (and first1 (gethash "text" first1))))
      (ok (string= (gethash "jsonrpc" obj1) "2.0"))
      ;; repl-eval returns the error message as text content, not as JSON-RPC error.
      (ok (stringp text1))
      (ok (search "argument" text1)))
    ;; 2) Locate the definition of version.
    (let* ((req2 (concatenate
                  'string
                  "{\"jsonrpc\":\"2.0\",\"id\":101,\"method\":\"tools/call\","
                  "\"params\":{\"name\":\"code-find\","
                  "\"arguments\":{\"symbol\":\"cl-mcp:version\"}}}"))
           (resp2 (%pjl req2))
           (obj2 (parse resp2))
           (result2 (gethash "result" obj2)))
      (ok (string= (gethash "jsonrpc" obj2) "2.0"))
      (ok (string= (gethash "path" result2) "src/core.lisp"))
      (ok (integerp (gethash "line" result2))))
    ;; 3) Read the file and confirm the definition has no arguments.
    (let* ((req3 (concatenate
                  'string
                  "{\"jsonrpc\":\"2.0\",\"id\":102,\"method\":\"tools/call\","
                  "\"params\":{\"name\":\"fs-read-file\","
                  "\"arguments\":{\"path\":\"src/core.lisp\",\"limit\":400}}}"))
           (resp3 (%pjl req3))
           (obj3 (parse resp3))
           (result3 (gethash "result" obj3))
           (content3 (gethash "content" result3))
           (first3 (and (arrayp content3) (> (length content3) 0) (aref content3 0)))
           (text3 (and first3 (gethash "text" first3))))
      (ok (string= (gethash "jsonrpc" obj3) "2.0"))
      (ok (stringp text3))
      (ok (search "(defun version" text3)))
    ;; 4) Call version correctly (no arguments) and succeed.
    (let* ((req4 (concatenate
                  'string
                  "{\"jsonrpc\":\"2.0\",\"id\":103,\"method\":\"tools/call\","
                  "\"params\":{\"name\":\"repl-eval\","
                  "\"arguments\":{\"code\":\"(cl-mcp:version)\"}}}"))
           (resp4 (%pjl req4))
           (obj4 (parse resp4))
           (result4 (gethash "result" obj4))
           (content4 (and result4 (gethash "content" result4)))
           (first4 (and (arrayp content4) (> (length content4) 0) (aref content4 0)))
           (text4 (and first4 (gethash "text" first4))))
      (ok (string= (gethash "jsonrpc" obj4) "2.0"))
      (ok (stringp text4))
      (ok (search "5.0.0" text4)))))

(deftest reader-diagnostics-ignore-only-the-stream-identity
  (flet ((message (id &optional (line 1) (column 0) (position 0))
           (format nil "unmatched close parenthesis~%Line: ~D, Column: ~D, File-Position: ~D~
                        ~%Stream: #<SB-IMPL::STRING-INPUT-STREAM {~A}>"
                   line column position id)))
    (let ((expected (stable-reader-message (message "A01"))))
      (ok (equal expected (stable-reader-message (message "B02"))))
      (dolist (other (list (message "B02" 2)
                           (message "B02" 1 7)
                           (message "B02" 1 0 8)
                           (subseq (message "B02") 0 20)
                           (concatenate 'string (message "B02") "...(truncated)")))
        (ok (not (equal expected (stable-reader-message other)))))))
  (let ((literal "User input {12}: #<OTHER {CAFE}>"))
    (ok (equal literal (stable-reader-message literal)))))

(deftest repl-eval-structured-diagnostics-ignore-display-limit
  (flet ((evaluate (code package limit)
           (let ((request (format nil
                                  (concatenate 'string
                                               "{\"jsonrpc\":\"2.0\",\"id\":105,"
                                               "\"method\":\"tools/call\",\"params\":"
                                               "{\"name\":\"repl-eval\",\"arguments\":"
                                               "{\"code\":~S,\"package\":~S,"
                                               "\"max_output_length\":~D}}}")
                                  code package limit)))
             (gethash "result" (parse (%pjl request))))))
    (check-diagnostic-limits #'evaluate)))

(deftest repl-outcome-follows-negotiation-and-survives-truncation
  (dolist (version '("2024-11-05" "2025-03-26" "2025-06-18" "2025-11-25"))
    (let ((state (cl-mcp/src/protocol:make-state)))
      (setf (cl-mcp/src/protocol:protocol-version state) version)
      (flet ((evaluate (code limit &optional (package "CL-USER") (timeout 2))
               (let ((request
                       (format nil
                               (concatenate 'string
                                            "{\"jsonrpc\":\"2.0\",\"id\":106,"
                                            "\"method\":\"tools/call\",\"params\":"
                                            "{\"name\":\"repl-eval\",\"arguments\":"
                                            "{\"code\":~S,\"package\":~S,"
                                            "\"timeout_seconds\":~A,\"max_output_length\":~D}}}")
                               code package timeout limit)))
                 (gethash "result" (parse (%pjl request state))))))
        (dolist (limit '(0 1 500))
          (dolist (case '(("(+ 20 22)" "returned")
                          (":timeout" "returned")
                          ("(list :item)" "returned")
                          ("(error \"hidden message\")" "condition")
                          (")" "condition")
                          ("42" "condition" "NO-SUCH-OUTCOME-PACKAGE")))
            (destructuring-bind (code expected &optional (package "CL-USER")) case
              (let* ((result (evaluate code limit package))
                     (data (gethash "structuredContent" result))
                     (text (gethash "text" (aref (gethash "content" result) 0))))
                (ok (not (gethash "isError" result)))
                (when (zerop limit) (ok (equal "...(truncated)" text)))
                (when (equal expected "condition")
                  (ok (hash-table-p (gethash "error_context" result))))
                (if (member version '("2025-06-18" "2025-11-25") :test #'equal)
                    (progn
                      (ok (equal expected (and data (gethash "outcome" data))))
                      (when data
                        (ok (equal text (gethash "summary" data)))
                        (ok (not (gethash "error_context" data)))
                        (ok (not (gethash "result_preview" data)))))
                    (ok (not (nth-value 1 (gethash "structuredContent" result)))))))))
        (when (equal version "2025-11-25")
          (let* ((result (evaluate "(sleep 2)" 0 "CL-USER" 0.05))
                 (data (gethash "structuredContent" result)))
            (ok (gethash "isError" result))
            (ok (equal "timeout" (and data (gethash "outcome" data))))
            (ok (equal "execution-unknown" (and data (gethash "execution_status" data))))))))))

(deftest fs-write-then-readback
  (testing "write file then read it back via tools/call"
    (let* ((path "tests/tmp/integration-write.txt")
           (req-write
             (format nil
                     (concatenate
                      'string
                      "{\"jsonrpc\":\"2.0\",\"id\":110,\"method\":\"tools/call\","
                      "\"params\":{\"name\":\"fs-write-file\","
                      "\"arguments\":{\"path\":\"~A\",\"content\":\"hello\"}}}")
                     path))
           (req-read
             (format nil
                     (concatenate
                      'string
                      "{\"jsonrpc\":\"2.0\",\"id\":111,\"method\":\"tools/call\","
                      "\"params\":{\"name\":\"fs-read-file\","
                      "\"arguments\":{\"path\":\"~A\"}}}")
                     path)))
      (unwind-protect
           (progn
             (let* ((resp-w (%pjl req-write))
                    (obj-w (parse resp-w))
                    (res-w (gethash "result" obj-w)))
               (ok (gethash "success" res-w)))
             (let* ((resp-r (%pjl req-read))
                    (obj-r (parse resp-r))
                    (res-r (gethash "result" obj-r))
                    (content (gethash "content" res-r))
                    (first (and (arrayp content) (> (length content) 0)
                                (aref content 0))))
               (ok (string= (gethash "jsonrpc" obj-r) "2.0"))
               (ok (string= (gethash "type" first) "text"))
               (ok (string= (gethash "text" first) "hello"))))
        (ignore-errors (delete-file path))))))

(deftest list-then-read
  (testing "list directory then read discovered source file"
    (let* ((req-list (concatenate
                      'string
                      "{\"jsonrpc\":\"2.0\",\"id\":120,\"method\":\"tools/call\","
                      "\"params\":{\"name\":\"fs-list-directory\","
                      "\"arguments\":{\"path\":\".\"}}}"))
           (resp-list (%pjl req-list))
           (obj-list (parse resp-list))
           (entries (gethash "entries" (gethash "result" obj-list)))
           (src-dir (find-if (lambda (e) (string= (gethash "name" e) "src"))
                             entries))
           ;; read a known file after confirming directory listing works
           (req-read (concatenate
                      'string
                      "{\"jsonrpc\":\"2.0\",\"id\":121,\"method\":\"tools/call\","
                      "\"params\":{\"name\":\"fs-read-file\","
                      "\"arguments\":{\"path\":\"src/core.lisp\",\"limit\":120}}}")))
      (ok (arrayp entries))
      (ok src-dir)
      (let* ((resp (%pjl req-read))
             (obj (parse resp))
             (res (gethash "result" obj))
             (content (gethash "content" res))
             (first (and (arrayp content) (> (length content) 0)
                         (aref content 0))))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (ok (string= (gethash "type" first) "text"))
        (ok (> (length (gethash "text" first)) 0))))))

(deftest namespaced-code-describe
  (testing "namespaced tool name with package parameter"
    (let ((req (concatenate
                'string
                "{\"jsonrpc\":\"2.0\",\"id\":130,\"method\":\"tools/call\","
                "\"params\":{\"name\":\"lisp_mcp.code-describe\","
                "\"arguments\":{\"symbol\":\"cl-mcp:version\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (res (gethash "result" obj)))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (ok res)
        (ok (string= (gethash "type" res) "function"))
        (ok (stringp (gethash "arglist" res)))
        (ok (search "(" (gethash "arglist" res)))))))

(deftest repl-eval-printlength
  (testing "repl-eval honors print_length for long lists"
    (let ((req (concatenate
                'string
                "{\"jsonrpc\":\"2.0\",\"id\":140,\"method\":\"tools/call\","
                "\"params\":{\"name\":\"repl-eval\","
                "\"arguments\":{\"code\":\"(list 1 2 3 4)\",\"print_length\":2}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (res (gethash "result" obj))
             (content (gethash "content" res))
             (first (and (arrayp content) (> (length content) 0)
                         (aref content 0)))
             (text (and first (gethash "text" first))))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (ok (stringp text))
        (ok (search "..." text))))))

(deftest repl-eval-prefers-exact-package-names
  (flet ((evaluate-in-package (name)
           (let ((request (format nil
                                  (concatenate 'string
                                               "{\"jsonrpc\":\"2.0\",\"id\":141,"
                                               "\"method\":\"tools/call\",\"params\":"
                                               "{\"name\":\"repl-eval\",\"arguments\":"
                                               "{\"code\":\"(package-name *package*)\","
                                               "\"package\":~S}}}")
                                  name)))
             (gethash "result" (parse (%pjl request)))))
         (result-text (result)
           (gethash "text" (aref (gethash "content" result) 0))))
    (let ((mixed-name "Cl-Mcp-Repl-Package-Test")
          (mixed-case nil)
          (uppercase nil))
      (unwind-protect
           (progn
             (setf mixed-case (make-package mixed-name :use '("COMMON-LISP")))
             (testing "a mixed-case package is selected by its exact name"
               (ok (equal "\"Cl-Mcp-Repl-Package-Test\""
                          (result-text (evaluate-in-package mixed-name)))))
             (setf uppercase (make-package (string-upcase mixed-name) :use '("COMMON-LISP")))
             (testing "an exact match wins when an uppercase package also exists"
               (ok (equal "\"Cl-Mcp-Repl-Package-Test\""
                          (result-text (evaluate-in-package mixed-name))))))
        (when uppercase (delete-package uppercase))
        (when mixed-case (delete-package mixed-case))))
    (testing "a lowercase spelling falls back to the uppercase package"
      (ok (equal "\"COMMON-LISP-USER\"" (result-text (evaluate-in-package "cl-user")))))
    (testing "an unknown package still produces a package error"
      (let ((context (gethash "error_context"
                              (evaluate-in-package "CL-MCP-NO-SUCH-REPL-PACKAGE"))))
        (ok (and (hash-table-p context)
                 (search "CL-MCP-NO-SUCH-REPL-PACKAGE" (gethash "message" context))))))))

(deftest fs-read-disallowed-path
  (testing "fs-read-file rejects paths outside allow-list"
    (let ((req (concatenate
                'string
                "{\"jsonrpc\":\"2.0\",\"id\":150,\"method\":\"tools/call\","
                "\"params\":{\"name\":\"fs-read-file\","
                "\"arguments\":{\"path\":\"/etc/hosts\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (err (gethash "error" obj)))
        (ok err)
        (ok (stringp (gethash "message" err)))))))
