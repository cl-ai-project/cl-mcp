;;;; tests/define-tool-test.lisp

(defpackage #:cl-mcp/tests/define-tool-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/tools/define-tool
                #:define-tool)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result #:text-content)
  (:import-from #:cl-mcp/src/tools/registry
                #:get-tool-handler
                #:get-all-tool-descriptors
                #:disabled-tool-group
                #:parse-tool-groups
                #:normalize-tool-group
                #:tool-group-enabled-p
                #:*enabled-tool-groups*)
  (:import-from #:cl-mcp/src/protocol #:process-json-line)
  (:import-from #:cl-mcp/src/state
                #:make-state))

(in-package #:cl-mcp/tests/define-tool-test)

;;; Test tool definition using the macro

(define-tool "test-echo"
  :description "A simple test tool that echoes its input."
  :args ((message :type :string :required t :description "Message to echo"))
  :body
  (result id
          (make-ht "content" (text-content message)
                   "echoed" message)))

(define-tool "test-add"
  :description "Add two numbers."
  :args ((a :type :integer :required t :description "First number")
         (b :type :integer :required t :description "Second number"))
  :body
  (let ((sum (+ a b)))
    (result id
            (make-ht "content" (text-content (format nil "~D" sum))
                     "sum" sum))))

(define-tool "test-options"
  :description "Test optional and boolean args."
  :args ((value :type :string :required t)
         (uppercase :type :boolean :default nil :description "Convert to uppercase")
         (prefix :type :string :description "Optional prefix"))
  :body
  (let* ((processed (if uppercase (string-upcase value) value))
         (output (if prefix (concatenate 'string prefix processed) processed)))
    (result id
            (make-ht "content" (text-content output)
                     "output" output))))

(define-tool "test-array"
  :description "Test array args."
  :args ((tags :type :array :description "Tags"))
  :body
  (result id
          (make-ht "content" (text-content "ok")
                   "tags" tags)))

(define-tool "test-nullable"
  :description "Accept a required value with no type restriction."
  :args ((value :type :any :required t))
  :body
  (result id (make-ht "value" value)))

(deftest define-tool-unconstrained-argument-accepts-wire-null
  (flet ((call (arguments)
           (yason:parse
            (process-json-line
             (format nil "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",~
                          \"params\":{\"name\":\"test-nullable\",\"arguments\":~A}}"
                     arguments))
            :json-nulls-as-keyword t)))
    (let ((result (gethash "result" (call "{\"value\":null}"))))
      (ok (and result (eq :null (gethash "value" result)))))
    (let ((error (gethash "error" (call "{}"))))
      (ok (and error (eql -32602 (gethash "code" error)))))))

;;; Tests

(define-tool "test-internal-error"
  :description "Signal a programming error inside a handler."
  :args ()
  :body (error "unexpected failure in test handler"))

(deftest define-tool-retains-internal-errors
  (dolist (version '("2025-06-18" "2025-11-25"))
    (let ((state (make-state)))
      (setf (cl-mcp/src/state:protocol-version state) version)
      (let* ((reply (test-internal-error-handler state 42 (make-ht)))
             (error (gethash "error" reply)))
        (ok (null (gethash "result" reply)))
        (ok (and error (eql -32603 (gethash "code" error))))
        (ok (and error (search "unexpected failure" (gethash "message" error))))))))

(deftest define-tool-creates-handler
  (testing "define-tool creates a handler function"
    (ok (fboundp 'test-echo-handler))
    (ok (fboundp 'test-add-handler))
    (ok (fboundp 'test-options-handler))))

(deftest define-tool-creates-descriptor
  (testing "define-tool creates a descriptor function"
    (ok (fboundp 'test-echo-descriptor))
    (let ((desc (test-echo-descriptor)))
      (ok (hash-table-p desc))
      (ok (string= "test-echo" (gethash "name" desc)))
      (ok (string= "A simple test tool that echoes its input."
                   (gethash "description" desc)))
      (let* ((schema (gethash "inputSchema" desc))
             (props (gethash "properties" schema))
             (required (gethash "required" schema)))
        (ok (hash-table-p props))
        (ok (gethash "message" props))
        (ok (vectorp required))
        (ok (find "message" required :test #'string=))))))

(deftest define-tool-array-schema
  (testing "array args include items schema"
    (let* ((desc (test-array-descriptor))
           (schema (gethash "inputSchema" desc))
           (props (gethash "properties" schema))
           (array-prop (gethash "tags" props))
           (items (gethash "items" array-prop)))
      (ok (hash-table-p array-prop))
      (ok (string= "array" (gethash "type" array-prop)))
      (ok (hash-table-p items))
      (ok (string= "string" (gethash "type" items))))))

(deftest define-tool-registers-tool
  (testing "define-tool registers the tool in the registry"
    (ok (get-tool-handler "test-echo"))
    (ok (get-tool-handler "test-add"))
    (ok (get-tool-handler "test-options"))))

(deftest define-tool-handler-works
  (testing "generated handler works correctly"
    (let* ((state (make-state))
           (args (make-ht "message" "hello world"))
           (result (test-echo-handler state 1 args))
           (res-result (gethash "result" result)))
      (ok (hash-table-p result))
      (ok (string= "2.0" (gethash "jsonrpc" result)))
      (ok (eql 1 (gethash "id" result)))
      (ok (string= "hello world" (gethash "echoed" res-result))))))

(deftest define-tool-integer-args
  (testing "integer arguments are extracted correctly"
    (let* ((state (make-state))
           (args (make-ht "a" 3 "b" 5))
           (result (test-add-handler state 2 args))
           (res-result (gethash "result" result)))
      (ok (eql 8 (gethash "sum" res-result))))))

(deftest define-tool-boolean-default
  (testing "boolean args use default values correctly"
    (let ((state (make-state))
           (args (make-ht "value" "test")))
      ;; Without uppercase flag (default nil)
      (let* ((result (test-options-handler state 3 args))
             (res-result (gethash "result" result)))
        (ok (string= "test" (gethash "output" res-result))))
      ;; With uppercase flag true
      (setf (gethash "uppercase" args) t)
      (let* ((result (test-options-handler state 4 args))
             (res-result (gethash "result" result)))
        (ok (string= "TEST" (gethash "output" res-result)))))))

(deftest define-tool-optional-args
  (testing "optional string args work correctly"
    (let ((state (make-state))
           (args (make-ht "value" "world")))
      ;; Without prefix
      (let* ((result (test-options-handler state 5 args))
             (res-result (gethash "result" result)))
        (ok (string= "world" (gethash "output" res-result))))
      ;; With prefix
      (setf (gethash "prefix" args) "hello ")
      (let* ((result (test-options-handler state 6 args))
             (res-result (gethash "result" result)))
        (ok (string= "hello world" (gethash "output" res-result)))))))

(deftest define-tool-missing-required-arg
  (testing "missing required arg returns error"
    (let* ((state (make-state))
           (args (make-ht))  ; missing "message"
           (result (test-echo-handler state 7 args)))
      ;; Should return an error response
      (ok (or (gethash "error" result)
              (let ((res (gethash "result" result)))
                (and res (gethash "isError" res))))))))

(deftest define-tool-kebab-to-camel
  (testing "kebab-case names convert to camelCase JSON keys"
    (let ((desc (test-options-descriptor)))
      (let* ((schema (gethash "inputSchema" desc))
             (props (gethash "properties" schema)))
        ;; "uppercase" should be "uppercase" (single word)
        (ok (gethash "uppercase" props))
        ;; "prefix" should be "prefix" (single word)
        (ok (gethash "prefix" props))))))

(deftest define-tool-parse-arg-spec-symbol
  (testing "%parse-arg-spec normalizes symbol arg specs"
    (let ((spec (cl-mcp/src/tools/define-tool::%parse-arg-spec 'foo-bar)))
      (ok (eq (getf spec :name) 'foo-bar))
      (ok (string= (getf spec :json-name) "foo_bar"))
      (ok (eq (getf spec :type) :string))
      (ok (null (getf spec :required)))
      (ok (null (getf spec :default)))
      (ok (null (getf spec :enum)))
      (ok (null (getf spec :description))))))

(deftest define-tool-parse-arg-spec-list
  (testing "%parse-arg-spec normalizes full list arg specs"
    (let ((spec (cl-mcp/src/tools/define-tool::%parse-arg-spec
                 '(path :json-name "file_path"
                   :type :string
                   :required t
                   :default nil
                   :enum ("a" "b")
                   :description "Path arg"))))
      (ok (eq (getf spec :name) 'path))
      (ok (string= (getf spec :json-name) "file_path"))
      (ok (eq (getf spec :type) :string))
      (ok (eql (getf spec :required) t))
      (ok (equal (getf spec :enum) '("a" "b")))
      (ok (string= (getf spec :description) "Path arg")))))

(deftest define-tool-type-to-json-type
  (testing "%type-to-json-type maps known types correctly"
    (ok (string= "string" (cl-mcp/src/tools/define-tool::%type-to-json-type :string)))
    (ok (string= "integer" (cl-mcp/src/tools/define-tool::%type-to-json-type :integer)))
    (ok (string= "number" (cl-mcp/src/tools/define-tool::%type-to-json-type :number)))
    (ok (string= "boolean" (cl-mcp/src/tools/define-tool::%type-to-json-type :boolean)))
    (ok (string= "array" (cl-mcp/src/tools/define-tool::%type-to-json-type :array)))
    (ok (string= "object" (cl-mcp/src/tools/define-tool::%type-to-json-type :object)))))

(deftest define-tool-collect-required-args
  (testing "%collect-required-args returns JSON names only for required args"
    (let* ((specs (list (cl-mcp/src/tools/define-tool::%parse-arg-spec
                         '(path :required t :json-name "path"))
                        (cl-mcp/src/tools/define-tool::%parse-arg-spec
                         '(limit :required nil :json-name "limit"))
                        (cl-mcp/src/tools/define-tool::%parse-arg-spec
                         '(content :required t :json-name "content"))))
           (required (cl-mcp/src/tools/define-tool::%collect-required-args specs)))
      (ok (equal required '("path" "content"))))))

;;; Optional tool groups

(define-tool "test-optional-tool"
  :group :test-only-group
  :description "A tool in an optional group, for the group mechanism's tests."
  :args ()
  :body
  (result id (make-ht "content" (text-content "optional"))))

(deftest optional-group-is-off-by-default
  (testing "a grouped tool is registered but hidden"
    (ok (null (get-tool-handler "test-optional-tool")))
    (ok (eq :test-only-group (disabled-tool-group "test-optional-tool")))
    (testing "and it stays out of the descriptor list"
      (ok (not (find "test-optional-tool" (get-all-tool-descriptors)
                     :key (lambda (d) (gethash "name" d)) :test #'string=)))))
  (testing "an ungrouped tool is unaffected"
    (ok (get-tool-handler "test-echo"))
    (ok (null (disabled-tool-group "test-echo")))))

(deftest optional-group-appears-once-enabled
  (testing "switching the group on reaches the handler and the listing"
    (let ((*enabled-tool-groups* (list "TEST-ONLY-GROUP")))
      (ok (get-tool-handler "test-optional-tool"))
      (ok (null (disabled-tool-group "test-optional-tool")))
      (ok (find "test-optional-tool" (get-all-tool-descriptors)
                :key (lambda (d) (gethash "name" d)) :test #'string=)))))

(deftest tool-group-names-meet-as-strings
  (testing "a keyword and the text of an environment variable agree"
    (ok (string= "CL-SPEC" (normalize-tool-group :cl-spec)))
    (ok (string= "CL-SPEC" (normalize-tool-group "cl-spec")))
    (ok (null (normalize-tool-group nil))))
  (testing "the environment value parses on commas and spaces"
    (ok (equal '("CL-SPEC") (parse-tool-groups "cl-spec")))
    (ok (equal '("CL-SPEC" "OTHER") (parse-tool-groups "cl-spec, other")))
    (ok (equal '("CL-SPEC" "OTHER") (parse-tool-groups " cl-spec  other ")))
    (ok (null (parse-tool-groups "")))
    (ok (null (parse-tool-groups nil))))
  (testing "an unregistered group name matches nothing rather than interning"
    (let ((*enabled-tool-groups* (list "NO-SUCH-GROUP-XYZ")))
      (ok (not (tool-group-enabled-p :test-only-group))))
    ;; The point: naming a group in configuration must not put a symbol in
    ;; the image on that value's say-so.
    (ok (null (find-symbol "NO-SUCH-GROUP-XYZ" "KEYWORD")))))
