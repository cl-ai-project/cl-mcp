;;;; tests/protocol-test.lisp

(defpackage #:cl-mcp/tests/protocol-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/protocol
                #:process-json-line
                #:protocol-version
                #:make-state)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht)
  (:import-from #:cl-mcp/src/proxy
                #:*use-worker-pool*)
  (:import-from #:cl-mcp/src/project-root
                #:*project-root*)
  ;; A bare :import-from declares the dependency; its reader is internal and
  ;; found by name where it is used.
  (:import-from #:cl-mcp/src/worker-client)
  (:shadowing-import-from #:cl-mcp/tests/client-json #:parse))

(in-package #:cl-mcp/tests/protocol-test)

(defparameter *init-req*
  (concatenate 'string
               "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\","
               "\"params\":{\"clientInfo\":{\"name\":\"test-client\","
               "\"version\":\"0.1\"}}}"))

(deftest initialize-handshake
  (testing "process-json-line responds with serverInfo and capabilities"
    (let ((resp (process-json-line *init-req*)))
      (ok (stringp resp))
      (let ((obj (parse resp)))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (ok (eql (gethash "id" obj) 1))
        (ok (gethash "result" obj))
        (let* ((result (gethash "result" obj))
               (server (gethash "serverInfo" result))
               (caps (gethash "capabilities" result)))
          (ok (stringp (gethash "name" server)))
          (ok (stringp (gethash "version" server)))
          (ok (gethash "tools" caps)))))))

(defun %surrogate-free-p (string)
  (not (find-if (lambda (c) (<= #xD800 (char-code c) #xDFFF)) string)))

(deftest a-deeply-nested-line-answers-a-parse-error
  (testing "a line nested past the parser's stack is a -32700, not a stopped thread"
    (let* ((depth 200000)
           (line (concatenate 'string
                              "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\",\"params\":"
                              (make-string depth :initial-element #\[)
                              (make-string depth :initial-element #\])
                              "}"))
           (resp (process-json-line line)))
      (ok (stringp resp) "a response came back")
      (ok (eql -32700 (gethash "code" (gethash "error" (parse resp))))
          "it is a parse error")
      (ok (stringp (process-json-line *init-req*)) "the next line is still served"))))

(deftest a-lone-surrogate-echoed-by-a-parent-tool-is-replaced
  (testing "a parent tool echoing \\uDFFF from its arguments writes U+FFFD in its place"
    (let* ((*use-worker-pool* nil)
           (*project-root* (uiop:getcwd))
           (line (concatenate 'string
                              "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/call\","
                              "\"params\":{\"name\":\"clgrep-search\",\"arguments\":"
                              "{\"pattern\":\"zzqq\\uDFFFxx\",\"path\":\"src/utils\"}}}"))
           (resp (process-json-line line)))
      (ok (%surrogate-free-p resp) "no surrogate reaches the transport")
      (ok (search (string (code-char #xFFFD)) resp) "the replacement is visible")
      (ok (gethash "result" (parse resp)) "the call itself still succeeded"))))

(deftest encode-json-replaces-a-lone-surrogate-on-every-path
  (testing "the normal path and the hardcoded fallback both come out surrogate-free"
    (let ((h (make-hash-table :test 'equal)))
      (setf (gethash "x" h) (string (code-char #xD800)))
      (ok (%surrogate-free-p (cl-mcp/src/protocol::%encode-json h))))
    (let ((h (make-hash-table :test 'equal)))
      ;; A value yason cannot encode forces the fallback, which writes the id itself.
      (setf (gethash "id" h) (string (code-char #xDFFF))
            (gethash "bad" h) (make-condition 'simple-error))
      (ok (%surrogate-free-p (cl-mcp/src/protocol::%encode-json h))))))

(deftest encode-json-sends-no-raw-control-character
  (testing "a value holding every character below U+0020 is sent escaped, key and value"
    (let ((controls (coerce (loop for code below #x20 collect (code-char code)) 'string))
          (h (make-hash-table :test 'equal)))
      (setf (gethash controls h) controls)
      (let ((json (cl-mcp/src/protocol::%encode-json h)))
        (ok (notany (lambda (c) (< (char-code c) #x20)) json))
        (ok (string= controls (gethash controls (parse json))))))))

(deftest initialized-notification
  (testing "notifications/initialized returns no response"
    (let ((line (concatenate
                 'string
                 "{\"jsonrpc\":\"2.0\","
                 "\"method\":\"notifications/initialized\","
                 "\"params\":{\"protocolVersion\":\"2025-06-18\"}}")))
      (ok (null (process-json-line line))))))

(deftest initialize-echo-version
  (testing "initialize echoes client protocolVersion when supported"
    (let* ((line (concatenate
                  'string
                  "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"initialize\","
                  "\"params\":{\"protocolVersion\":\"2024-11-05\"}}"))
           (resp (process-json-line line))
           (obj (parse resp))
           (result (gethash "result" obj)))
      (ok (string= (gethash "protocolVersion" result) "2024-11-05")))))

(deftest initialize-unsupported-version
  (let* ((state (make-state))
         (line (concatenate 'string "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"initialize\","
                            "\"params\":{\"protocolVersion\":\"1999-01-01\"}}"))
         (result (gethash "result" (parse (process-json-line line state))))
         (preferred cl-mcp/src/protocol:+protocol-version+))
    (ok (equal preferred (and result (gethash "protocolVersion" result))))
    (ok (equal preferred (protocol-version state)))
    (ok (and result (not (gethash "listChanged" (gethash "tools"
                                                        (gethash "capabilities" result))))))))

(deftest client-responses-are-one-way
  (dolist (member '("\"result\":{}" "\"error\":{\"code\":1,\"message\":\"test\"}"))
    (ok (null (process-json-line (format nil "{\"jsonrpc\":\"2.0\",\"id\":1,~A}" member))))))

(deftest client-error-without-id-follows-negotiation
  (let ((state (make-state))
        (failure "{\"jsonrpc\":\"2.0\",\"error\":{\"code\":-32700,\"message\":\"Parse error\"}}"))
    (dolist (version '("2024-11-05" "2025-03-26" "2025-06-18"))
      (setf (protocol-version state) version)
      (ok (= -32600 (gethash "code" (gethash "error" (parse (process-json-line failure state)))))))
    (setf (protocol-version state) "2025-11-25")
    (ok (null (process-json-line failure state)))
    (dolist (line '("{\"jsonrpc\":\"2.0\",\"result\":{}}"
                    "{\"jsonrpc\":\"2.0\",\"id\":null,\"error\":{\"code\":1,\"message\":\"x\"}}"))
      (ok (= -32600 (gethash "code" (gethash "error" (parse (process-json-line line state)))))))))

(deftest failing-notification-is-contained
  (let* ((handler 'cl-mcp/src/protocol:handle-notification)
         (original (symbol-function handler))
         (line "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}"))
    (unwind-protect
         (dolist (condition '(simple-error storage-condition))
           (setf (symbol-function handler)
                 (lambda (&rest arguments)
                   (declare (ignore arguments))
                   (error condition)))
           (ok (null (handler-case (process-json-line line)
                       (error () :escaped)
                       (storage-condition () :escaped)))))
      (setf (symbol-function handler) original))))

(deftest batch-dispatch-follows-negotiation
  (let* ((state (make-state))
         (ping "{\"jsonrpc\":\"2.0\",\"id\":\"a\",\"method\":\"ping\"}")
         (notice "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")
         (response "{\"jsonrpc\":\"2.0\",\"id\":5,\"result\":{}}")
         (init "{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"initialize\"}")
         (mixed (format nil "[~A,~A,~A,42,~A,~A]" ping notice response init ping)))
    (dolist (version '(nil "2024-11-05" "2025-06-18" "2025-11-25"))
      (setf (protocol-version state) version)
      (let ((error (gethash "error" (parse (process-json-line mixed state)))))
        (ok (= -32600 (gethash "code" error)))))
    (setf (protocol-version state) "2025-03-26")
    (let ((reply (parse (process-json-line mixed state))))
      (ok (and (vectorp reply) (equal '("a" nil 6 "a")
                                     (map 'list (lambda (item) (gethash "id" item)) reply))))
      (when (vectorp reply)
        (ok (gethash "result" (aref reply 0)))
        (ok (= -32600 (gethash "code" (gethash "error" (aref reply 1)))))
        (ok (= -32600 (gethash "code" (gethash "error" (aref reply 2)))))))
    (ok (equal "2025-03-26" (protocol-version state)))
    (ok (null (process-json-line (format nil "[~A,~A]" notice response) state)))
    (ok (= -32600 (gethash "code" (gethash "error" (parse (process-json-line "[]" state))))))))

(deftest batch-encoding-ignores-string-pprint-dispatch
  (let ((state (make-state))
        (batch (concatenate 'string
                            "[{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"ping\"},"
                            "{\"jsonrpc\":\"2.0\",\"id\":11,\"method\":\"ping\"}]")))
    (setf (protocol-version state) "2025-03-26")
    (let* ((reply
             (let ((*print-pretty* t)
                   (*print-pprint-dispatch* (copy-pprint-dispatch nil)))
               (set-pprint-dispatch 'string
                                    (lambda (stream string)
                                      (write-char #\< stream)
                                      (write-string string stream)
                                      (write-char #\> stream)))
               (process-json-line batch state)))
           (parsed (ignore-errors (parse reply)))
           (two-replies-p (and (vectorp parsed) (= 2 (length parsed)))))
      (ok two-replies-p reply)
      (when two-replies-p
        (ok (equal '(10 11) (map 'list (lambda (item) (gethash "id" item)) parsed)))))))

(deftest wire-json-requires-one-complete-value
  (let ((ping "{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"ping\"}"))
    (testing "a malformed frame gives a parse error with no request ID"
      (dolist (suffix '(" extra" " {}"))
        (let ((reply (parse (process-json-line (concatenate 'string ping suffix)))))
          (ok (equal "2.0" (gethash "jsonrpc" reply)))
          (ok (and (nth-value 1 (gethash "id" reply)) (null (gethash "id" reply))))
          (ok (eql -32700 (and (gethash "error" reply)
                              (gethash "code" (gethash "error" reply))))))))
    (testing "JSON whitespace at the end is allowed"
      (let ((reply (parse (process-json-line (format nil "~A ~C~C~%" ping #\Tab #\Return)))))
        (ok (eql 10 (gethash "id" reply)))
        (ok (hash-table-p (gethash "result" reply)))))))

(deftest unknown-tool-is-an-invalid-parameter
  (let* ((line (concatenate 'string "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\","
                            "\"params\":{\"name\":\"unknown-fixture-tool\"}}"))
         (error (gethash "error" (parse (process-json-line line)))))
    (ok (= -32602 (gethash "code" error)))))

(deftest initialize-broad-root-returns-valid-response
  (testing "initialize with overly broad rootPath skips root but returns valid JSON-RPC"
    (let* ((line (concatenate
                  'string
                  "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"initialize\","
                  "\"params\":{\"protocolVersion\":\"2025-06-18\","
                  "\"rootPath\":\"/tmp\"}}"))
           (resp (process-json-line line)))
      (ok (stringp resp) "response must be a string, not nil")
      (let ((obj (parse resp)))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (ok (eql (gethash "id" obj) 5))
        ;; Must be a valid result, not an error
        (ok (gethash "result" obj) "must have result key")
        (ok (null (gethash "error" obj)) "must not be an error response")
        (let ((result (gethash "result" obj)))
          (ok (gethash "serverInfo" result) "must have serverInfo")
          (ok (gethash "protocolVersion" result)
              "must have negotiated protocolVersion"))))))

(deftest ping-returns-empty
  (testing "ping returns empty result object"
    (let* ((resp (process-json-line "{\"jsonrpc\":\"2.0\",\"id\":42,\"method\":\"ping\"}"))
           (obj (parse resp))
           (result (gethash "result" obj)))
      (ok (hash-table-p result))
      (ok (= (hash-table-count result) 0)))))

(deftest blank-lines-are-ignored
  (testing "empty or whitespace-only lines are skipped without error"
    (ok (null (process-json-line "")))
    (ok (null (process-json-line "   ")))))

(deftest invalid-json-returns-parse-error
  (testing "malformed JSON returns -32700 Parse error"
    (let* ((resp (process-json-line "{bad json"))
           (obj (parse resp))
           (err (gethash "error" obj)))
      (ok (= (gethash "code" err) -32700)))))

(deftest unknown-method-returns-not-found
  (testing "unknown method returns -32601"
    (let* ((resp (process-json-line "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"nope\"}"))
           (obj (parse resp))
           (err (gethash "error" obj)))
      (ok (= (gethash "code" err) -32601)))))

;;; Protocol version 2025-11-25 tests

(deftest initialize-supports-2025-11-25
  (testing "initialize accepts and echoes protocol version 2025-11-25"
    (let* ((line (concatenate
                  'string
                  "{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"initialize\","
                  "\"params\":{\"protocolVersion\":\"2025-11-25\"}}"))
           (resp (process-json-line line))
           (obj (parse resp))
           (result (gethash "result" obj)))
      (ok (string= (gethash "protocolVersion" result) "2025-11-25")))))

(deftest protocol-version-stored-in-state
  (testing "initialize stores negotiated protocol version in server state"
    (let* ((state (make-state))
           (line (concatenate
                  'string
                  "{\"jsonrpc\":\"2.0\",\"id\":11,\"method\":\"initialize\","
                  "\"params\":{\"protocolVersion\":\"2025-11-25\"}}"))
           (_ (process-json-line line state)))
      (declare (ignore _))
      (ok (string= (protocol-version state) "2025-11-25")))))

(deftest protocol-version-stored-for-older-version
  (testing "initialize stores older protocol version in server state"
    (let* ((state (make-state))
           (line (concatenate
                  'string
                  "{\"jsonrpc\":\"2.0\",\"id\":12,\"method\":\"initialize\","
                  "\"params\":{\"protocolVersion\":\"2024-11-05\"}}"))
           (_ (process-json-line line state)))
      (declare (ignore _))
      (ok (string= (protocol-version state) "2024-11-05")))))

(deftest tool-error-old-protocol-returns-json-rpc-error
  (testing "tool input validation error returns JSON-RPC error for old protocol"
    (let* ((state (make-state))
           ;; Initialize with old protocol
           (init-line (concatenate
                       'string
                       "{\"jsonrpc\":\"2.0\",\"id\":20,\"method\":\"initialize\","
                       "\"params\":{\"protocolVersion\":\"2024-11-05\"}}"))
           (_ (process-json-line init-line state))
           ;; Call tool with invalid input (missing path)
           (tool-line (concatenate
                       'string
                       "{\"jsonrpc\":\"2.0\",\"id\":21,\"method\":\"tools/call\","
                       "\"params\":{\"name\":\"fs-read-file\",\"arguments\":{}}}"))
           (resp (process-json-line tool-line state))
           (obj (parse resp))
           (err (gethash "error" obj)))
      (declare (ignore _))
      ;; Should return JSON-RPC Protocol Error (-32602)
      (ok err "Should have error object")
      (ok (= (gethash "code" err) -32602))
      (ok (search "path" (gethash "message" err))))))

(deftest tool-error-new-protocol-returns-tool-execution-error
  (testing "tool input validation error returns Tool Execution Error for 2025-11-25"
    (let* ((state (make-state))
           ;; Initialize with new protocol
           (init-line (concatenate
                       'string
                       "{\"jsonrpc\":\"2.0\",\"id\":30,\"method\":\"initialize\","
                       "\"params\":{\"protocolVersion\":\"2025-11-25\"}}"))
           (_ (process-json-line init-line state))
           ;; Call tool with invalid input (missing path)
           (tool-line (concatenate
                       'string
                       "{\"jsonrpc\":\"2.0\",\"id\":31,\"method\":\"tools/call\","
                       "\"params\":{\"name\":\"fs-read-file\",\"arguments\":{}}}"))
           (resp (process-json-line tool-line state))
           (obj (parse resp))
           (result (gethash "result" obj)))
      (declare (ignore _))
      ;; Should return Tool Execution Error (result with isError: true)
      (ok result "Should have result, not error")
      (ok (gethash "isError" result) "Should have isError flag")
      (ok (eq (gethash "isError" result) t) "isError should be true")
      (ok (gethash "content" result) "Should have content"))))

(deftest tool-error-2025-06-18-returns-json-rpc-error
  (testing "tool input validation error returns JSON-RPC error for 2025-06-18"
    (let* ((state (make-state))
           ;; Initialize with 2025-06-18 protocol (before breaking change)
           (init-line (concatenate
                       'string
                       "{\"jsonrpc\":\"2.0\",\"id\":40,\"method\":\"initialize\","
                       "\"params\":{\"protocolVersion\":\"2025-06-18\"}}"))
           (_ (process-json-line init-line state))
           ;; Call tool with invalid input
           (tool-line (concatenate
                       'string
                       "{\"jsonrpc\":\"2.0\",\"id\":41,\"method\":\"tools/call\","
                       "\"params\":{\"name\":\"fs-list-directory\",\"arguments\":{}}}"))
           (resp (process-json-line tool-line state))
           (obj (parse resp))
           (err (gethash "error" obj)))
      (declare (ignore _))
      ;; 2025-06-18 is before 2025-11-25, should use old format
      (ok err "Should have error object")
      (ok (= (gethash "code" err) -32602)))))

;;; JSON encoding resilience tests

(deftest process-json-line-valid-json-with-control-chars
  (testing "process-json-line produces valid JSON when tool response contains control chars"
    (let* ((code (format nil "(format nil \"result~~C~~Cend\" (code-char 7) (code-char 127))"))
           (req (format nil
                        (concatenate
                         'string
                         "{\"jsonrpc\":\"2.0\",\"id\":90,\"method\":\"tools/call\","
                         "\"params\":{\"name\":\"repl-eval\","
                         "\"arguments\":{\"code\":~S}}}")
                        code))
           (resp (let ((*use-worker-pool* nil))
                   (process-json-line req)))
           (obj (parse resp)))
      (ok obj "response should parse as valid JSON")
      (ok (null (gethash "error" obj)) "should not be an error response")
      (let* ((result (gethash "result" obj))
             (content (gethash "content" result))
             (text (and (vectorp content) (> (length content) 0)
                        (gethash "text" (aref content 0)))))
        (ok (stringp text) "should have text content")
        ;; Verify no control chars in the JSON text
        (ok (not (find-if (lambda (c)
                            (or (and (< (char-code c) 32)
                                     (not (member c '(#\Tab #\Newline #\Return))))
                                (= (char-code c) 127)))
                          text))
            "text should not contain control chars or DEL")))))

(deftest encode-json-fallback-produces-valid-json
  (testing "%encode-json level-2 produces valid JSON for unencodable objects"
    (let* ((encode-fn (find-symbol "%ENCODE-JSON" :cl-mcp/src/protocol))
           ;; Pass an object yason cannot encode: a hash-table with a condition value
           (ht (make-hash-table :test 'equal))
           (_ (setf (gethash "data" ht) (make-condition 'simple-error)))
           (result (funcall encode-fn ht)))
      (declare (ignore _))
      (ok (stringp result) "should return a string")
      ;; Should be valid JSON (level-2 sanitization succeeds now)
      (let ((obj (parse result)))
        (ok obj "result should parse as valid JSON")
        ;; Level-2 succeeded: the condition was converted to a string
        (ok (stringp (gethash "data" obj))
            "condition value should be converted to string by sanitizer")))))

(deftest encode-json-fallback-preserves-request-id
  (testing "%encode-json level-2 preserves structure with integer id"
    (let* ((encode-fn (find-symbol "%ENCODE-JSON" :cl-mcp/src/protocol))
           (ht (make-hash-table :test 'equal))
           (_ (progn
                (setf (gethash "jsonrpc" ht) "2.0")
                (setf (gethash "id" ht) 42)
                (setf (gethash "result" ht) (make-condition 'simple-error))))
           (result (funcall encode-fn ht)))
      (declare (ignore _))
      (ok (stringp result) "should return a string")
      (let ((obj (parse result)))
        (ok obj "result should parse as valid JSON")
        (ok (= (gethash "id" obj) 42)
            "should preserve the integer request id")
        (ok (gethash "result" obj)
            "should have result key (level-2 succeeded)")
        (ok (stringp (gethash "result" obj))
            "condition in result should be converted to string")))))

(deftest encode-json-fallback-preserves-fractional-id
  (testing "%encode-json level-2 preserves non-integer numeric id"
    (let* ((encode-fn (find-symbol "%ENCODE-JSON" :cl-mcp/src/protocol))
           (ht (make-hash-table :test 'equal))
           (_ (progn
                (setf (gethash "jsonrpc" ht) "2.0")
                (setf (gethash "id" ht) 1.5)
                (setf (gethash "result" ht) (make-condition 'simple-error))))
           (result (funcall encode-fn ht)))
      (declare (ignore _))
      (ok (stringp result) "should return a string")
      (let ((obj (parse result)))
        (ok obj "result should parse as valid JSON")
        (ok (= (gethash "id" obj) 1.5)
            "should preserve the fractional numeric id")
        (ok (gethash "result" obj)
            "should have result key (level-2 succeeded)")
        (ok (stringp (gethash "result" obj))
            "condition in result should be converted to string")))))

(deftest encode-json-fallback-preserves-string-id
  (testing "%encode-json level-2 preserves string id from the response object"
    (let* ((encode-fn (find-symbol "%ENCODE-JSON" :cl-mcp/src/protocol))
           (ht (make-hash-table :test 'equal))
           (_ (progn
                (setf (gethash "jsonrpc" ht) "2.0")
                (setf (gethash "id" ht) "req-7")
                (setf (gethash "result" ht) (make-condition 'simple-error))))
           (result (funcall encode-fn ht)))
      (declare (ignore _))
      (ok (stringp result) "should return a string")
      (let ((obj (parse result)))
        (ok obj "result should parse as valid JSON")
        (ok (string= (gethash "id" obj) "req-7")
            "should preserve the string request id")
        (ok (gethash "result" obj)
            "should have result key (level-2 succeeded)"))))
  (testing "string id with special characters is preserved at level-2"
    (let* ((encode-fn (find-symbol "%ENCODE-JSON" :cl-mcp/src/protocol))
           (ht (make-hash-table :test 'equal))
           (_ (progn
                (setf (gethash "jsonrpc" ht) "2.0")
                (setf (gethash "id" ht) "req\"special\\id")
                (setf (gethash "result" ht) (make-condition 'simple-error))))
           (result (funcall encode-fn ht)))
      (declare (ignore _))
      (ok (stringp result) "should return a string")
      (let ((obj (parse result)))
        (ok obj "result with special chars should parse as valid JSON")
        (ok (string= (gethash "id" obj) "req\"special\\id")
            "should preserve string id with special chars"))))
  (testing "string id with whitespace control characters is preserved at level-2"
    (let* ((encode-fn (find-symbol "%ENCODE-JSON" :cl-mcp/src/protocol))
           (ht (make-hash-table :test 'equal))
           (id-with-ws (format nil "req~Ctab~Cnl~Ccr" #\Tab #\Newline #\Return))
           (_ (progn
                (setf (gethash "jsonrpc" ht) "2.0")
                (setf (gethash "id" ht) id-with-ws)
                (setf (gethash "result" ht) (make-condition 'simple-error))))
           (result (funcall encode-fn ht)))
      (declare (ignore _))
      (ok (stringp result) "should return a string")
      (let ((obj (parse result)))
        (ok obj "result with whitespace control chars should parse as valid JSON")
        (ok (string= (gethash "id" obj) id-with-ws)
            "should round-trip string id with whitespace chars")))))

(deftest sanitize-for-encoding-handles-cyclic-list
  (testing "%sanitize-for-encoding terminates on cyclic cons list"
    (let ((sanitize-fn (find-symbol "%SANITIZE-FOR-ENCODING"
                                     :cl-mcp/src/protocol))
           (cell (list "a" "b" "c")))
      ;; Make it cyclic: (nconc cell cell) → infinite loop for mapcar
      (setf (cdr (last cell)) cell)
      ;; Must terminate and return a list (capped at +sanitize-max-elements+)
      (let ((result (funcall sanitize-fn cell)))
        (ok (listp result) "should return a list")
        (ok (<= (length result) 10000)
            "result should be bounded in length")))))

(deftest sanitize-for-encoding-converts-non-serializable-to-string
  (testing "%sanitize-for-encoding converts conditions to their string representation"
    (let* ((sanitize-fn (find-symbol "%SANITIZE-FOR-ENCODING"
                                     :cl-mcp/src/protocol))
           (cond-obj (make-condition 'simple-error
                                     :format-control "test error"))
           (result (funcall sanitize-fn cond-obj)))
      (ok (stringp result) "condition should be converted to string")))
  (testing "numbers, t, and nil pass through unchanged"
    (let ((sanitize-fn (find-symbol "%SANITIZE-FOR-ENCODING"
                                    :cl-mcp/src/protocol)))
      (ok (= 42 (funcall sanitize-fn 42)) "integer passes through")
      (ok (eq t (funcall sanitize-fn t)) "t passes through")
      (ok (null (funcall sanitize-fn nil)) "nil passes through"))))

(deftest json-literals-survive-the-encoding-retry-and-the-worker-rpc
  (testing "the retry keeps true, false and null as literals, not their names"
    (let* ((sanitize (find-symbol "%SANITIZE-FOR-ENCODING" :cl-mcp/src/protocol))
           (clean (funcall sanitize (make-ht "t" 'yason:true "f" 'yason:false
                                             "n" :null))))
      (ok (equal "{\"t\":true,\"f\":false,\"n\":null}"
                 (with-output-to-string (s) (yason:encode clean s))))))
  (testing "a relayed worker result encodes back to the JSON the worker wrote"
    (let* ((read (find-symbol "%READ-JSON-RPC-RESPONSE" :cl-mcp/src/worker-client))
           (result "{\"verified\":false,\"digest\":null,\"gaps\":[],\"text\":\"\",\"ok\":true}")
           (line (format nil "{\"jsonrpc\":\"2.0\",\"id\":7,\"result\":~A}~%" result)))
      (flet ((relay (&rest options)
               (with-input-from-string (stream line)
                 (with-output-to-string (s)
                   (yason:encode (apply read stream 7 nil options) s)))))
        (ok (equal result (relay :preserve-json-types t))
            "false, null, [] and \"\" are four answers and stay four")
        ;; What the parent's own callers get, and read with truth tests.
        (ok (equal "{\"verified\":null,\"digest\":null,\"gaps\":[],\"text\":\"\",\"ok\":true}"
                   (relay))
            "without the option false and null are the same NIL")))))

(deftest encode-json-level2-succeeds-for-non-serializable
  (testing "%encode-json level-2 succeeds when sanitizer converts objects to strings"
    (let ((encode-fn (find-symbol "%ENCODE-JSON" :cl-mcp/src/protocol))
           (ht (make-hash-table :test 'equal)))
      (setf (gethash "jsonrpc" ht) "2.0")
      (setf (gethash "id" ht) 99)
      (setf (gethash "result" ht)
            (make-ht "data" (make-condition 'simple-error
                                            :format-control "oops")))
      (let* ((json (funcall encode-fn ht))
             (obj (parse json)))
        (ok (stringp json) "should return a string")
        (ok obj "should be valid JSON")
        ;; Level-2 succeeded: result key present, not the hardcoded error fallback
        (ok (gethash "result" obj)
            "should have result key (level-2 succeeded, not level-3 fallback)")
        (ok (null (gethash "error" obj))
            "should NOT be the hardcoded error fallback")))))

(deftest encode-json-preserves-string-id-with-control-chars
  (testing "level-2 fallback preserves string ID containing \\b and \\f"
    (let ((encode-fn (find-symbol "%ENCODE-JSON" :cl-mcp/src/protocol))
           (ht (make-hash-table :test 'equal))
           (id-with-ctrl (format nil "req~Cbs~Cff" #\Backspace #\Page)))
      (setf (gethash "jsonrpc" ht) "2.0")
      (setf (gethash "id" ht) id-with-ctrl)
      ;; Non-serializable in result forces level-1 to fail, level-2 sanitizes
      (setf (gethash "result" ht)
            (make-ht "data" (make-condition 'simple-error
                                            :format-control "oops")))
      (let ((json (funcall encode-fn ht)))
        (ok (stringp json) "should return a string")
        (let ((obj (parse json)))
          (ok obj "should be valid JSON")
          ;; ID must round-trip: yason encodes \b and \f as JSON escapes
          (ok (string= id-with-ctrl (gethash "id" obj))
              "ID must match original including \\b and \\f"))))))

(deftest encode-json-level3-fallback-produces-valid-error
  (testing "level-3 hardcoded error response when both level-1 and level-2 fail"
    (let* ((encode-fn (find-symbol "%ENCODE-JSON" :cl-mcp/src/protocol))
           (sanitize-fn-sym (find-symbol "%SANITIZE-FOR-ENCODING"
                                         :cl-mcp/src/protocol))
           (orig-fn (fdefinition sanitize-fn-sym))
           (ht (make-hash-table :test 'equal)))
      (setf (gethash "jsonrpc" ht) "2.0")
      (setf (gethash "id" ht) 99)
      ;; Symbol value fails yason:encode at level-1 (not a JSON type).
      ;; %sanitize-for-encoding is replaced below, so level-2 also fails.
      (setf (gethash "result" ht) :not-json-encodable)
      ;; Temporarily replace %sanitize-for-encoding to force level-2 failure,
      ;; causing %encode-json to fall through to level-3 hardcoded response.
      (unwind-protect
          (progn
            (setf (fdefinition sanitize-fn-sym)
                  (lambda (obj &optional depth)
                    (declare (ignore obj depth))
                    (error "forced sanitize failure for testing")))
            (let ((json (funcall encode-fn ht)))
              (ok (stringp json) "should return a string")
              (let ((obj (parse json)))
                (ok obj "should parse as valid JSON")
                (ok (eql 99 (gethash "id" obj))
                    "should preserve the integer request id")
                (ok (gethash "error" obj) "should have error object")
                (ok (= -32603 (gethash "code" (gethash "error" obj)))
                    "should have internal error code -32603")
                (ok (search "encoding failed"
                            (gethash "message" (gethash "error" obj)))
                    "should have encoding failure message"))))
        (setf (fdefinition sanitize-fn-sym) orig-fn)))))

(deftest encode-json-level3-preserves-string-id
  (testing "level-3 hardcoded response preserves string ID with control chars"
    (let* ((encode-fn (find-symbol "%ENCODE-JSON" :cl-mcp/src/protocol))
           (sanitize-fn-sym (find-symbol "%SANITIZE-FOR-ENCODING"
                                         :cl-mcp/src/protocol))
           (orig-fn (fdefinition sanitize-fn-sym))
           (ht (make-hash-table :test 'equal))
           (id-with-ctrl (format nil "req~Cbs~Cff" #\Backspace #\Page)))
      (setf (gethash "jsonrpc" ht) "2.0")
      (setf (gethash "id" ht) id-with-ctrl)
      (setf (gethash "result" ht) :not-json-encodable)
      (unwind-protect
          (progn
            (setf (fdefinition sanitize-fn-sym)
                  (lambda (obj &optional depth)
                    (declare (ignore obj depth))
                    (error "forced sanitize failure for testing")))
            (let ((json (funcall encode-fn ht)))
              (ok (stringp json) "should return a string")
              (let ((obj (parse json)))
                (ok obj "should parse as valid JSON")
                ;; ID with \b and \f must survive level-3 escaper
                (ok (string= id-with-ctrl (gethash "id" obj))
                    "should preserve string ID including \\b and \\f")
                (ok (gethash "error" obj) "should have error object"))))
        (setf (fdefinition sanitize-fn-sym) orig-fn)))))

(deftest initialize-syncs-a-root-whose-name-holds-brackets
  (testing "a rootPath with [ ] is applied, not silently dropped"
    ;; handle-initialize resolved rootPath with ENSURE-DIRECTORY-PATHNAME, which
    ;; reads [ and ] as wildcard syntax and then signals.  Its handler-case
    ;; turned that into one log line and let initialize succeed, so a client
    ;; rooted at project[old]/ was answered normally while cl-mcp quietly kept
    ;; its own root -- the failure mode was invisible from the wire.
    (let* ((original-root *project-root*)
           (original-cwd (ignore-errors (uiop:getcwd)))
           ;; handle-initialize moves this too, and the cleanup below deletes
           ;; the directory it would be left pointing at.
           (original-defaults *default-pathname-defaults*)
           (base (uiop:ensure-directory-pathname
                  (asdf:system-source-directory :cl-mcp)))
           ;; Built natively on purpose: MERGE-PATHNAMES on a bracketed string
           ;; parses them as wild, which is the confusion under test.
           (dir (uiop:parse-native-namestring
                 (format nil "~Atests/tmp/initroot[br]/" (uiop:native-namestring base))
                 :ensure-directory t)))
      (ensure-directories-exist dir)
      (unwind-protect
           (let* ((req (concatenate 'string
                                    "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\","
                                    "\"params\":{\"clientInfo\":{\"name\":\"t\",\"version\":\"1\"},"
                                    "\"rootPath\":\"" (uiop:native-namestring dir) "\"}}"))
                  (resp (process-json-line req))
                  (obj (parse resp)))
             (ok (gethash "result" obj) "initialize still succeeds")
             (ok (equal (uiop:native-namestring *project-root*)
                        (uiop:native-namestring dir))
                 (format nil "the root must actually be applied; it is ~S"
                         (and *project-root* (uiop:native-namestring *project-root*)))))
        (setf *project-root* original-root
              *default-pathname-defaults* original-defaults)
        (when original-cwd (ignore-errors (uiop:chdir original-cwd)))
        (ignore-errors (uiop:delete-empty-directory dir))))))

(deftest initialize-decodes-local-file-uris
  (let* ((parent (uiop:merge-pathnames*
                  (format nil "cl-mcp-root-uri-~D-~D/" (get-universal-time) (random 100000))
                  (uiop:temporary-directory)))
         (dir (uiop:merge-pathnames* "space 東京+%20/" parent))
         (prefix (uiop:native-namestring parent))
         (encoded (concatenate 'string prefix "space%20%E6%9D%B1%E4%BA%AC+%2520/"))
         (original-cwd (uiop:getcwd))
         (*default-pathname-defaults* *default-pathname-defaults*)
         (*project-root* nil))
    (labels ((initialize-root (params)
               (setf *project-root* nil)
               (let* ((request (make-ht "jsonrpc" "2.0" "id" 1 "method" "initialize"
                                        "params" params))
                      (line (with-output-to-string (s) (yason:encode request s)))
                      (reply (parse (process-json-line line))))
                 (ok (hash-table-p (gethash "result" reply)))
                 *project-root*)))
      (unwind-protect
           (progn
             (ensure-directories-exist dir)
             (dolist (scheme '("file://" "file://LOCALHOST" "file:"))
               (let ((uri (concatenate 'string scheme encoded)))
                 (ok (equal (truename dir) (initialize-root (make-ht "rootUri" uri))) uri)))
             (ok (equal (truename dir)
                        (initialize-root (make-ht "rootPath" (uiop:native-namestring dir)
                                                  "rootUri" "file:///"))))
             ;; A decoder that preserves malformed escapes or substitutes U+FFFD
             ;; would select an existing directory, making that mistake observable.
             (dolist (name '("%" "%Z9" "%C3" "%00" "�"))
               (ensure-directories-exist
                (uiop:parse-native-namestring (concatenate 'string prefix name "/")
                                              :ensure-directory t)))
             (dolist (suffix '("%" "%Z9" "%C3" "%00" "?" "#"))
               (let ((uri (concatenate 'string "file://" prefix suffix)))
                 (ok (null (initialize-root (make-ht "rootUri" uri))) uri)))
             (dolist (uri (list (concatenate 'string "file://elsewhere.invalid" prefix)
                                (concatenate 'string "https://localhost" prefix)
                                "file:///%74mp/" 23))
               (ok (null (initialize-root (make-ht "rootUri" uri))) (princ-to-string uri))))
        (uiop:chdir original-cwd)
        (when (probe-file parent) (uiop:delete-directory-tree parent :validate t))))))
