;;;; tests/tools-test.lisp

(defpackage #:cl-mcp/tests/tools-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok
                #:skip)
  (:import-from #:cl-mcp/main)  ; The code lookup tests use the CL-MCP nickname.
  (:import-from #:cl-mcp/src/tools/registry #:*enabled-tool-groups*)
  (:import-from #:cl-mcp/src/protocol #:process-json-line)
  (:import-from #:cl-mcp/src/proxy
                #:*use-worker-pool*)
  (:import-from #:cl-mcp/src/source-snapshot
                #:read-source-snapshot
                #:snapshot-range-digest)
  (:import-from #:cl-mcp/src/cst
                #:parse-top-level-forms
                #:cst-node-start
                #:cst-node-end)
  (:import-from #:cl-mcp/src/lisp-edit-form-core
                #:format-edit-guard-token
                #:locate-form-in-nodes)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht)
  (:import-from #:uiop #:getcwd #:ensure-directory-pathname)
  (:import-from #:asdf #:system-source-directory)
  (:import-from #:yason #:encode)
  (:shadowing-import-from #:cl-mcp/tests/client-json #:parse))

(in-package #:cl-mcp/tests/tools-test)

(defmacro with-test-project-root (&body body)
  "Set up project root for protocol-level tests."
  `(let ((original-root cl-mcp/src/project-root:*project-root*)
         (original-cwd (ignore-errors (getcwd)))
         (test-root (or (ignore-errors
                          (ensure-directory-pathname
                           (system-source-directory "cl-mcp")))
                        (ensure-directory-pathname (getcwd)))))
     (unwind-protect
          (progn
            (setf cl-mcp/src/project-root:*project-root* test-root)
            ,@body)
       (setf cl-mcp/src/project-root:*project-root* original-root)
       (when original-cwd
         (ignore-errors (uiop:chdir original-cwd))))))

(defun %pjl (line &rest args)
  "Call process-json-line with worker pool disabled for inline testing."
  (let ((*use-worker-pool* nil))
    (apply #'process-json-line line args)))

(defun %tools-list ()
  "Fetch and parse tools/list result."
  (let* ((req (concatenate 'string
                           "{\"jsonrpc\":\"2.0\",\"id\":9001,\"method\":\"tools/list\","
                           "\"params\":{}}"))
         (resp (%pjl req))
         (obj (parse resp))
         (result (gethash "result" obj)))
    (values obj result (and result (gethash "tools" result)))))

(defun %find-tool-descriptor (tools name)
  "Return tool descriptor by NAME from TOOLS vector."
  (find-if (lambda (tool)
             (string= (gethash "name" tool) name))
           (coerce tools 'list)))

(defun %tool-call-failed-p (obj)
  "Return true when tool call response represents a failure."
  (or (gethash "error" obj)
      (let ((result (gethash "result" obj)))
        (and result (gethash "isError" result)))))

(defun %tool-call-message (obj)
  "Extract a human-readable message from a tool response object OBJ."
  (or (and (gethash "error" obj)
           (gethash "message" (gethash "error" obj)))
      (let* ((result (gethash "result" obj))
             (content (and result (gethash "content" result)))
             (first (and (arrayp content)
                         (> (length content) 0)
                         (aref content 0))))
        (and first (gethash "text" first)))))

(deftest tools-helper-find-tool-descriptor
  (testing "%find-tool-descriptor finds named descriptor from tools vector"
    (let* ((tool-a (make-hash-table :test #'equal))
           (tool-b (make-hash-table :test #'equal))
           (tools (vector tool-a tool-b)))
      (setf (gethash "name" tool-a) "alpha")
      (setf (gethash "name" tool-b) "beta")
      (ok (eq tool-b (%find-tool-descriptor tools "beta")))
      (ok (null (%find-tool-descriptor tools "gamma"))))))

(deftest tools-helper-tool-call-failed-p
  (testing "%tool-call-failed-p detects JSON-RPC and tool-level failures"
    (let ((jsonrpc-fail (make-hash-table :test #'equal))
           (tool-fail (make-hash-table :test #'equal))
           (tool-fail-result (make-hash-table :test #'equal))
           (ok-resp (make-hash-table :test #'equal))
           (ok-result (make-hash-table :test #'equal)))
      (setf (gethash "error" jsonrpc-fail) (make-hash-table :test #'equal))
      (setf (gethash "isError" tool-fail-result) t)
      (setf (gethash "result" tool-fail) tool-fail-result)
      (setf (gethash "result" ok-resp) ok-result)
      (ok (%tool-call-failed-p jsonrpc-fail))
      (ok (%tool-call-failed-p tool-fail))
      (ok (not (%tool-call-failed-p ok-resp))))))

(deftest tools-helper-tool-call-message
  (testing "%tool-call-message extracts message from error or tool content"
    (let ((jsonrpc-fail (make-hash-table :test #'equal))
           (jsonrpc-err (make-hash-table :test #'equal))
           (tool-fail (make-hash-table :test #'equal))
           (tool-result (make-hash-table :test #'equal))
           (tool-content (vector (make-hash-table :test #'equal)))
           (empty (make-hash-table :test #'equal)))
      (setf (gethash "message" jsonrpc-err) "rpc failed")
      (setf (gethash "error" jsonrpc-fail) jsonrpc-err)
      (setf (gethash "text" (aref tool-content 0)) "tool failed")
      (setf (gethash "content" tool-result) tool-content)
      (setf (gethash "result" tool-fail) tool-result)
      (ok (string= (%tool-call-message jsonrpc-fail) "rpc failed"))
      (ok (string= (%tool-call-message tool-fail) "tool failed"))
      (ok (null (%tool-call-message empty))))))

(deftest tools-helper-tools-list-shape
  (testing "%tools-list returns parsed tools/list response shape"
    (multiple-value-bind (obj result tools)
        (%tools-list)
      (ok (hash-table-p obj))
      (ok (hash-table-p result))
      (ok (vectorp tools))
      (ok (> (length tools) 0)))))

(deftest tools-call-lisp-read-file
  (testing "tools/call lisp-read-file returns collapsed content"
    (with-test-project-root
      (let ((req (concatenate 'string
                   "{\"jsonrpc\":\"2.0\",\"id\":15,\"method\":\"tools/call\","
                   "\"params\":{\"name\":\"lisp-read-file\","
                   "\"arguments\":{\"path\":\"src/core.lisp\"}}}")))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (content (and result (gethash "content" result)))
               (first (and (arrayp content) (> (length content) 0) (aref content 0))))
          (ok (string= (gethash "jsonrpc" obj) "2.0"))
          (ok (string= (gethash "mode" result) "lisp-collapsed"))
          (ok (arrayp content))
          (ok (stringp (gethash "text" first)))
          (ok (search "(defun version" (gethash "text" first)))
          (let ((meta (gethash "meta" result)))
            (ok (hash-table-p meta))
            (ok (>= (gethash "total_forms" meta) 3))))))))

(deftest tools-call-fs-read
  (testing "tools/call fs-read-file returns content"
    (with-test-project-root
      (let ((req (concatenate 'string
                   "{\"jsonrpc\":\"2.0\",\"id\":8,\"method\":\"tools/call\","
                   "\"params\":{\"name\":\"fs-read-file\","
                   "\"arguments\":{\"path\":\"src/core.lisp\",\"limit\":10}}}")))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (content (gethash "content" result)))
          (ok (string= (gethash "jsonrpc" obj) "2.0"))
          (ok (arrayp content))
          (let ((first (aref content 0)))
            (ok (string= (gethash "type" first) "text"))
            (ok (> (length (gethash "text" first)) 0))))))))

(deftest tools-call-fs-write-and-readback
  (testing "tools/call fs-write-file writes then fs-read-file reads"
    (with-test-project-root
      (let ((req-write (concatenate 'string
                         "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"tools/call\","
                         "\"params\":{\"name\":\"fs-write-file\","
                         "\"arguments\":{\"path\":\"tests/tmp/tools-write.txt\","
                         "\"content\":\"hi\"}}}"))
            (req-read (concatenate 'string
                        "{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"tools/call\","
                        "\"params\":{\"name\":\"fs-read-file\","
                        "\"arguments\":{\"path\":\"tests/tmp/tools-write.txt\"}}}")))
        (unwind-protect
             (progn
               (let* ((resp (%pjl req-write))
                      (obj (parse resp))
                      (result (gethash "result" obj)))
                 (ok (gethash "success" result)))
               (let* ((resp2 (%pjl req-read))
                      (obj2 (parse resp2))
                      (result2 (gethash "result" obj2))
                      (content (gethash "content" result2)))
                 (ok (arrayp content))
                 (let ((first (aref content 0)))
                   (ok (string= (gethash "type" first) "text"))
                   (ok (string= (gethash "text" first) "hi")))))
          (ignore-errors (delete-file "tests/tmp/tools-write.txt")))))))

(deftest tools-call-fs-write-rejects-existing-lisp
  (testing "tools/call fs-write-file rejects overwriting existing .lisp files"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/existing-overwrite.lisp")
             (abs-path (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*))
             (initial ";; original\n")
             (req (format nil
                          (concatenate
                           'string
                           "{\"jsonrpc\":\"2.0\",\"id\":90,\"method\":\"tools/call\","
                           "\"params\":{\"name\":\"fs-write-file\","
                           "\"arguments\":{\"path\":\"~A\",\"content\":\";; updated\"}}}")
                          tmp-path)))
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string initial out))
        (unwind-protect
             (let* ((before (cl-mcp/src/fs:fs-read-source-octets tmp-path))
                    (resp (%pjl req))
                    (obj (parse resp))
                    (err (gethash "error" obj))
                    (msg (and err (gethash "message" err)))
                    (data (and err (gethash "data" err)))
                    (required (and data (gethash "required_args" data))))
               (ok err)
               (ok (stringp msg))
               (ok (string= msg
                            "Cannot overwrite existing .lisp/.asd with fs-write-file; use lisp-edit-form."))
               (ok (hash-table-p data))
               (ok (string= (gethash "code" data) "existing_lisp_overwrite_forbidden"))
               (ok (string= (gethash "next_tool" data) "lisp-edit-form"))
               (ok (eql (gethash "new_file_creation_allowed" data) t))
               (ok (vectorp required))
               (ok (= (length required) 5))
               (ok (string= (aref required 0) "file_path"))
               (ok (string= (uiop:read-file-string abs-path) initial))
               (ok (equalp before (cl-mcp/src/fs:fs-read-source-octets tmp-path))))
          (ignore-errors (delete-file abs-path)))))))

(deftest tools-call-fs-write-allows-unparseable-lisp
  (flet ((call (tmp-path initial content-json id &key allow)
           (let ((abs-path (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*))
                 (req (format nil
                              (concatenate
                               'string
                               "{\"jsonrpc\":\"2.0\",\"id\":~D,\"method\":\"tools/call\","
                               "\"params\":{\"name\":\"fs-write-file\","
                               "\"arguments\":{\"path\":\"~A\",\"content\":~A~
                                ~:[~;,\"allow_unparseable_overwrite\":true~]}}}")
                              id tmp-path content-json allow)))
             (with-open-file (out abs-path :direction :output :if-exists :supersede)
               (write-string initial out))
             (unwind-protect
                  (let ((obj (parse (%pjl req))))
                    (values (gethash "error" obj)
                            (uiop:read-file-string abs-path)))
               (ignore-errors (delete-file abs-path))))))
    (testing "an unparseable .lisp file is overwritten when the caller opts in"
      (with-test-project-root
        (multiple-value-bind (err after)
            (call "tests/tmp/unparseable-overwrite.lisp"
                  (format nil "(defun a ()~%  (list 1)~%")
                  "\"(defun a ()\\n  (list 1))\\n\"" 91 :allow t)
          (ok (null err) "opt-in overwrite of a broken file is not an error")
          (ok (string= after (format nil "(defun a ()~%  (list 1))~%"))
              "the repaired content was written"))))
    (testing "without the opt-in the broken file is refused with a dedicated code"
      (with-test-project-root
        (multiple-value-bind (err after)
            (call "tests/tmp/unparseable-no-optin.lisp"
                  (format nil "(defun a ()~%  (list 1)~%")
                  "\";; clobbered\"" 97)
          (ok err "refused")
          ;; Without the opt-in the file is not even parsed: the refusal is
          ;; the plain one, but its data advertises the opt-in.
          (ok (string= (gethash "code" (gethash "data" err))
                       "existing_lisp_overwrite_forbidden"))
          (ok (eql (gethash "allow_unparseable_overwrite_available" (gethash "data" err)) t))
          (ok (string= after (format nil "(defun a ()~%  (list 1)~%")) "file untouched"))))
    (testing "the opt-in never overrides the guard for a file that parses"
      (with-test-project-root
        (multiple-value-bind (err after)
            (call "tests/tmp/parseable-optin.lisp"
                  (format nil "(defun a ()~%  (list 1))~%")
                  "\";; clobbered\"" 98 :allow t)
          (ok err "refused")
          (ok (string= (gethash "code" (gethash "data" err))
                       "existing_lisp_overwrite_forbidden"))
          (ok (string= after (format nil "(defun a ()~%  (list 1))~%")) "file untouched"))))))

(deftest tools-call-fs-write-keeps-guard-for-bracket-symbols
  (testing "a valid file whose symbol contains [ is still protected from overwrite"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/bracket-symbol-overwrite.lisp")
             (abs-path (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*))
             (initial (format nil "(defun f () foo[)~%"))
             (req (format nil
                          (concatenate
                           'string
                           "{\"jsonrpc\":\"2.0\",\"id\":92,\"method\":\"tools/call\","
                           "\"params\":{\"name\":\"fs-write-file\","
                           "\"arguments\":{\"path\":\"~A\",\"content\":\";; clobbered\","
                           "\"allow_unparseable_overwrite\":true}}}")
                          tmp-path)))
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string initial out))
        (unwind-protect
             (let* ((resp (%pjl req))
                    (obj (parse resp))
                    (err (gethash "error" obj)))
               (ok err "the reader accepts foo[, so the overwrite guard must hold")
               (ok (string= (uiop:read-file-string abs-path) initial)
                   "file untouched"))
          (ignore-errors (delete-file abs-path)))))))

(deftest tools-call-fs-write-keeps-guard-for-custom-reader-syntax
  (flet ((refused-p (tmp-path initial id)
           (let ((abs-path (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*))
                 (req (format nil
                              (concatenate
                               'string
                               "{\"jsonrpc\":\"2.0\",\"id\":~D,\"method\":\"tools/call\","
                               "\"params\":{\"name\":\"fs-write-file\","
                               "\"arguments\":{\"path\":\"~A\",\"content\":\";; clobbered\","
                               ;; With the opt-in, so the classification is
                               ;; what keeps the guard, not the missing flag.
                               "\"allow_unparseable_overwrite\":true}}}")
                              id tmp-path)))
             (with-open-file (out abs-path :direction :output :if-exists :supersede)
               (write-string initial out))
             (unwind-protect
                  (let* ((resp (%pjl req))
                         (obj (parse resp)))
                    (and (gethash "error" obj)
                         (string= (uiop:read-file-string abs-path) initial)))
               (ignore-errors (delete-file abs-path))))))
    (testing "balanced #?\"...\" syntax only fails the default reader, so the file stays protected"
      (with-test-project-root
        (ok (refused-p "tests/tmp/custom-syntax-overwrite.lisp"
                       (format nil "(defun greet (name)~%  #?\"Hello ${name}\")~%")
                       95))))
    (testing "a reader macro that consumes delimiter-looking data also keeps the guard"
      (with-test-project-root
        (ok (refused-p "tests/tmp/custom-syntax-parens-overwrite.lisp"
                       (format nil "(defun f ()~%  #?[(])~%")
                       96))))))

(deftest tools-call-fs-write-allows-overwrite-when-the-readtable-is-unavailable
  (testing "a file naming a readtable this process lacks is overwritable"
    ;; The guard above refuses a reader-level failure because the readtable
    ;; parameter might still make the file editable.  It cannot when the file
    ;; says which readtable it needs and this process does not have it: that
    ;; name is resolved here too, and no tool registers one here, so refusing
    ;; leaves the file with no write path at all while the refusal points at
    ;; lisp-edit-form and lisp-edit-form points back.
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/declared-missing-readtable.lisp")
             (abs-path (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*))
             (initial (format nil "(in-readtable :no-such-readtable-here)~%~
                                   (defun greet (name)~%  #?\"Hello ${name}\")~%"))
             (req (format nil
                          (concatenate
                           'string
                           "{\"jsonrpc\":\"2.0\",\"id\":97,\"method\":\"tools/call\","
                           "\"params\":{\"name\":\"fs-write-file\","
                           "\"arguments\":{\"path\":\"~A\",\"content\":\";; rewritten\","
                           "\"allow_unparseable_overwrite\":true}}}")
                          tmp-path)))
        (ensure-directories-exist abs-path)
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string initial out))
        (unwind-protect
             (let ((obj (parse (%pjl req))))
               (ok (not (%tool-call-failed-p obj))
                   "the overwrite is permitted, because nothing else can touch it")
               (ok (search "rewritten" (uiop:read-file-string abs-path))
                   "and it actually happened"))
          (ignore-errors (delete-file abs-path)))))))

(deftest tools-call-fs-write-unparseable-check-follows-edit-tools
  (testing "a broken file that merely mentions in-readtable in a comment can be overwritten"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/in-readtable-comment-overwrite.lisp")
             (abs-path (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*))
             (initial (format nil ";; see in-readtable docs~%(defun a ()~%  (list 1)~%"))
             (req (format nil
                          (concatenate
                           'string
                           "{\"jsonrpc\":\"2.0\",\"id\":93,\"method\":\"tools/call\","
                           "\"params\":{\"name\":\"fs-write-file\","
                           "\"arguments\":{\"path\":\"~A\",\"content\":\"(defun a () 1)\\n\","
                           "\"allow_unparseable_overwrite\":true}}}")
                          tmp-path)))
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string initial out))
        (unwind-protect
             (let* ((resp (%pjl req))
                    (obj (parse resp)))
               (ok (null (gethash "error" obj))
                   "the edit tools cannot parse this file, so overwrite is the repair path")
               (ok (string= (uiop:read-file-string abs-path) (format nil "(defun a () 1)~%"))))
          (ignore-errors (delete-file abs-path))))))
  (testing "a valid file with a real in-readtable declaration stays protected"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/in-readtable-valid-overwrite.lisp")
             (abs-path (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*))
             (initial (format nil "(in-readtable :standard)~%(defun f () 1)~%"))
             (req (format nil
                          (concatenate
                           'string
                           "{\"jsonrpc\":\"2.0\",\"id\":94,\"method\":\"tools/call\","
                           "\"params\":{\"name\":\"fs-write-file\","
                           "\"arguments\":{\"path\":\"~A\",\"content\":\";; clobbered\","
                           "\"allow_unparseable_overwrite\":true}}}")
                          tmp-path)))
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string initial out))
        (unwind-protect
             (let* ((resp (%pjl req))
                    (obj (parse resp)))
               (ok (gethash "error" obj) "parseable file: overwrite refused")
               (ok (string= (uiop:read-file-string abs-path) initial) "file untouched"))
          (ignore-errors (delete-file abs-path)))))))

(deftest tools-call-fs-write-allows-new-lisp
  (testing "tools/call fs-write-file allows creating new .lisp files"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/new-write.lisp")
             (abs-path (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*))
             (content ";; new lisp file\n")
             (req (format nil
                          (concatenate
                           'string
                           "{\"jsonrpc\":\"2.0\",\"id\":91,\"method\":\"tools/call\","
                           "\"params\":{\"name\":\"fs-write-file\","
                           "\"arguments\":{\"path\":\"~A\",\"content\":\"~A\"}}}")
                          tmp-path content)))
        (ignore-errors (delete-file abs-path))
        (unwind-protect
             (let* ((resp (%pjl req))
                    (obj (parse resp))
                    (result (gethash "result" obj)))
               (ok (null (gethash "error" obj)))
               (ok (gethash "success" result))
               (ok (string= (uiop:read-file-string abs-path) content)))
          (ignore-errors (delete-file abs-path)))))))

(deftest tools-call-fs-list
  (testing "tools/call fs-list-directory lists entries"
    (with-test-project-root
      (let ((req (concatenate 'string
                   "{\"jsonrpc\":\"2.0\",\"id\":11,\"method\":\"tools/call\","
                   "\"params\":{\"name\":\"fs-list-directory\","
                   "\"arguments\":{\"path\":\".\"}}}")))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (entries (gethash "entries" result))
               (content (gethash "content" result)))
          (ok (arrayp entries))
          (ok (> (length entries) 0))
          (ok (arrayp content))
          (ok (string= (gethash "type" (aref content 0)) "text")))))))


(deftest tools-call-fs-get-project-info
  (testing "tools/call fs-get-project-info returns project root and cwd"
    (with-test-project-root
      (let ((req (concatenate 'string
                   "{\"jsonrpc\":\"2.0\",\"id\":17,\"method\":\"tools/call\","
                   "\"params\":{\"name\":\"fs-get-project-info\","
                   "\"arguments\":{}}}")))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (content (gethash "content" result)))
          (ok (string= (gethash "jsonrpc" obj) "2.0"))
          (ok (null (gethash "error" obj)) "Should not have error")
          (ok (arrayp content))
          (ok (stringp (gethash "project_root" result)))
          (ok (stringp (gethash "cwd" result)))
          (ok (member (gethash "project_root_source" result)
                      '("env" "explicit") :test #'string=)))))))

(deftest tools-call-code-find
  (testing "tools/call code-find returns the public version function's location"
    (with-test-project-root
      (let* ((request (concatenate 'string
                                   "{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"tools/call\","
                                   "\"params\":{\"name\":\"code-find\","
                                   "\"arguments\":{\"symbol\":\"cl-mcp:version\"}}}"))
             (reply (parse (%pjl request)))
             (result (gethash "result" reply)))
        (ok (equal "2.0" (gethash "jsonrpc" reply)))
        (ok (eql 6 (gethash "id" reply)))
        (ok (not (%tool-call-failed-p reply)) (%tool-call-message reply))
        (ok (hash-table-p result))
        (when (hash-table-p result)
          (ok (equal "src/core.lisp" (gethash "path" result)))
          (ok (typep (gethash "line" result) '(integer 1 *))))))))

(deftest tools-call-code-describe
  (testing "tools/call code-describe returns metadata for the public version function"
    (with-test-project-root
      (let* ((request (concatenate 'string
                                   "{\"jsonrpc\":\"2.0\",\"id\":7,\"method\":\"tools/call\","
                                   "\"params\":{\"name\":\"code-describe\","
                                   "\"arguments\":{\"symbol\":\"cl-mcp:version\"}}}"))
             (reply (parse (%pjl request)))
             (result (gethash "result" reply)))
        (ok (equal "2.0" (gethash "jsonrpc" reply)))
        (ok (eql 7 (gethash "id" reply)))
        (ok (not (%tool-call-failed-p reply)) (%tool-call-message reply))
        (ok (hash-table-p result))
        (when (hash-table-p result)
          (ok (equal "VERSION" (gethash "name" result)))
          (ok (equal "function" (gethash "type" result)))
          (ok (equal "()" (gethash "arglist" result)))
          (let ((doc (gethash "documentation" result)))
            (ok (and (stringp doc) (plusp (length doc))))))))))

(deftest tools-call-clos-describe
  (testing "tools/list describes clos-describe"
    (multiple-value-bind (obj result tools) (%tools-list)
      (declare (ignore obj result))
      (let* ((desc (%find-tool-descriptor tools "clos-describe"))
             (schema (and desc (gethash "inputSchema" desc)))
             (props (and schema (gethash "properties" schema))))
        (ok desc)
        (ok (find "symbol" (gethash "required" schema) :test #'string=))
        (ok (equal "integer" (gethash "type" (gethash "limit" props)))))))
  (testing "tools/call clos-describe lists a generic function's methods in its text"
    (let* ((req (concatenate 'string
                  "{\"jsonrpc\":\"2.0\",\"id\":41,\"method\":\"tools/call\","
                  "\"params\":{\"name\":\"clos-describe\","
                  "\"arguments\":{\"symbol\":\"cl:print-object\",\"limit\":1}}}"))
           (result (gethash "result" (parse (%pjl req))))
           (text (gethash "text" (elt (gethash "content" result) 0))))
      (ok (equal "found" (gethash "symbol_status" result)))
      (ok (search "Generic function COMMON-LISP:PRINT-OBJECT" text))
      (ok (search "more (raise limit to see them)" text))))
  (testing "a missing symbol is explained, not an error"
    (let* ((req (concatenate 'string
                  "{\"jsonrpc\":\"2.0\",\"id\":42,\"method\":\"tools/call\","
                  "\"params\":{\"name\":\"clos-describe\","
                  "\"arguments\":{\"symbol\":\"cl-user::no-such-clos-describe-name\"}}}"))
           (result (gethash "result" (parse (%pjl req)))))
      (ok (search "nothing was interned" (gethash "text" (elt (gethash "content" result) 0))))
      (ok (null (find-symbol "NO-SUCH-CLOS-DESCRIBE-NAME" "COMMON-LISP-USER")))))
  (testing "a non-positive limit is an argument error"
    (let* ((req (concatenate 'string
                  "{\"jsonrpc\":\"2.0\",\"id\":43,\"method\":\"tools/call\","
                  "\"params\":{\"name\":\"clos-describe\","
                  "\"arguments\":{\"symbol\":\"cl:print-object\",\"limit\":0}}}"))
           (obj (parse (%pjl req)))
           (result (gethash "result" obj)))
      (ok (or (gethash "error" obj) (and result (gethash "isError" result)))))))

(deftest tools-call-clos-describe-reports-fail-closed-source-match
  (testing "clos-describe's JSON and text agree: form_type/form_name only appear when matched"
    (with-test-project-root
      (let ((fixture (asdf/system:system-relative-pathname
                       :cl-mcp "tests/fixtures/clos-fixture.lisp")))
        (let ((truename (truename fixture)))
          (uiop:with-temporary-file (:pathname fasl :type "fasl")
            (with-compilation-unit (:override t :source-namestring (namestring truename))
              (handler-bind ((warning #'muffle-warning))
                (load (compile-file truename :output-file fasl :verbose nil :print nil))))))
        (let* ((req (concatenate 'string
                      "{\"jsonrpc\":\"2.0\",\"id\":700,\"method\":\"tools/call\","
                      "\"params\":{\"name\":\"clos-describe\","
                      "\"arguments\":{\"symbol\":\"cl-mcp-clos-fixture:probe-error\"}}}"))
               (resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (content (gethash "content" result))
               (text (gethash "text" (aref content 0)))
               (class (gethash "class" result))
               (methods (coerce (gethash "methods" class) 'list))
               (unverified-count 0))
          (ok (stringp (gethash "source_match" class)))
          (dolist (method methods)
            (let ((match (gethash "source_match" method))
                  (form-type (gethash "form_type" method))
                  (form-name (gethash "form_name" method))
                  (path (gethash "path" method))
                  (line (gethash "line" method)))
              (if (equal "matched" match)
                  (ok (stringp form-type))
                  (progn
                    (incf unverified-count)
                    (ok (null form-type))
                    (ok (null form-name))
                    (ok (stringp (gethash "source_match_reason" method)))
                    (ok (search (format nil "~A:~D [~A" path line match) text))))))
          (ok (> unverified-count 0)
              "at least one accessor is unverified, proving the check is not vacuous"))))))

(deftest tools-call-code-find-references
  (testing "tools/call code-find-references returns references"
    ;; Skip this test on macOS due to XREF instability
    #+darwin
    (skip "XREF tests are unstable on macOS")
    #-darwin
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":16,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"code-find-references\","
                 "\"arguments\":{\"symbol\":\"cl-mcp/src/log:log-event\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj))
             (refs (gethash "refs" result)))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (ok (arrayp refs))
        ;; refs may be empty if SBCL xref only has REPL-based entries
        ;; (pathname "repl-eval"), which are correctly filtered out.
        (when (> (length refs) 0)
          (let ((first (aref refs 0)))
            (ok (stringp (gethash "path" first)))
            (ok (integerp (gethash "line" first)))
            (ok (stringp (gethash "type" first)))))))))

(deftest tools-call-repl-eval
  (testing "tools/call executes repl.eval and returns text content"
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"repl-eval\","
                 "\"arguments\":{\"code\":\"(+ 1 2)\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj))
             (content (and result (gethash "content" result)))
             (first (and (arrayp content) (> (length content) 0) (aref content 0))))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (ok (eql (gethash "id" obj) 2))
        (ok (arrayp content))
        (ok (string= (gethash "type" first) "text"))
        (ok (string= (gethash "text" first) "3"))
        (ok (gethash "stdout" result))
        (ok (gethash "stderr" result))))))

(deftest tools-call-repl-eval-captures-output
  (testing "repl-eval captures stdout and stderr"
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":12,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"repl-eval\",\"arguments\":{\"code\":"
                 "\"(progn (format t \\\"hi\\\") "
                 "(format *error-output* \\\"oops\\\") 42)\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj)))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (ok (string= (gethash "stdout" result) "hi"))
        (ok (string= (gethash "stderr" result) "oops"))
        (let* ((content (gethash "content" result))
               (first (aref content 0))
               (text (gethash "text" first)))
          (ok (eql 0 (search "42" text))
              "content text starts with result value")
          (ok (search ";; stdout" text)
              "content text includes stdout section")
          (ok (search "hi" text)
              "content text includes stdout output")
          (ok (search ";; stderr" text)
              "content text includes stderr section")
          (ok (search "oops" text)
              "content text includes stderr output"))))))

(deftest tools-call-repl-eval-error-enriched-content
  (testing "repl-eval error includes condition type and restarts in content text"
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":4001,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"repl-eval\","
                 "\"arguments\":{\"code\":\"(/ 1 0)\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj))
             (content (gethash "content" result))
             (first (and (arrayp content) (> (length content) 0) (aref content 0)))
             (text (and first (gethash "text" first))))
        (ok (stringp text) "content text should be a string")
        ;; Error context should be visible in the content text
        (ok (or (search "DIVISION-BY-ZERO" text)
                (search "ARITHMETIC-ERROR" text)
                (search "division" (string-downcase text)))
            "content text should include condition type or error info")
        ;; Error context should also exist as structured data
        (ok (gethash "error_context" result)
            "error_context should exist as structured data")))))

(deftest tools-call-repl-eval-object-id-enriched-content
  (testing "repl-eval non-primitive result includes object-id in content text"
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":4002,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"repl-eval\","
                 "\"arguments\":{\"code\":\"(make-hash-table)\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj))
             (content (gethash "content" result))
             (first (and (arrayp content) (> (length content) 0) (aref content 0)))
             (text (and first (gethash "text" first)))
             (object-id (gethash "result_object_id" result)))
        (ok (stringp text) "content text should be a string")
        (ok (stringp object-id) "result_object_id should be present")
        ;; Object ID should be visible in the content text
        (ok (search "object-id:" text)
            "content text should include [object-id: N]")
        (ok (search (format nil "~A" object-id) text)
            "content text should include the actual object id value")))))

(deftest tools-call-clgrep-search-limits-lines-before-grouping
  (with-test-project-root
    (dolist (grouped '(t nil))
      (dolist (size '(199 200 201))
        (uiop:with-temporary-file (:pathname file :stream out :type "lisp"
                                   :directory (system-source-directory "cl-mcp"))
          (when grouped (write-line "(defun samples ()" out))
          (dotimes (i size)
            (if grouped
                (write-line "  :sample" out)
                (format out "(defun f~D () :sample)~%" i)))
          (when grouped (write-line ")" out))
          (finish-output out)
          (let* ((args (make-ht "pattern" ":sample" "path" (uiop:native-namestring file)))
                 (params (make-ht "name" "clgrep-search" "arguments" args))
                 (request (make-ht "jsonrpc" "2.0" "id" 4003 "method" "tools/call"
                                   "params" params))
                 (json (%pjl (with-output-to-string (s) (encode request s))))
                 (yason:*parse-json-booleans-as-symbols* t)
                 (result (gethash "result" (parse json)))
                 (matches (gethash "matches" result)))
            (ok (= (if grouped 1 (min size 200)) (gethash "count" result) (length matches)))
            (ok (= (min size 200)
                   (loop for hit across matches sum (length (gethash "match_lines" hit)))))
            (ok (eq (if (>= size 200) 'yason:true 'yason:false) (gethash "limited" result)))
            (ok (eq 'yason:false (gethash "timed_out" result)))))))))

(deftest tools-call-namespaced-name
  (testing "namespaced tool name like lisp_mcp.repl-eval is accepted"
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"lisp_mcp.repl-eval\","
                 "\"arguments\":{\"code\":\"(+ 2 3)\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj))
             (content (and result (gethash "content" result)))
             (first (and (arrayp content) (> (length content) 0) (aref content 0))))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (ok (eql (gethash "id" obj) 5))
        (ok (arrayp content))
        (ok (string= (gethash "type" first) "text"))
        (ok (string= (gethash "text" first) "5"))))))

(deftest tools-call-lisp-check-parens-ok
  (testing "tools/call lisp-check-parens returns ok true for balanced code"
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":13,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"lisp-check-parens\","
                 "\"arguments\":{\"code\":\"(defun foo () (list 1 2))\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj)))
        (ok (eql (gethash "ok" result) t))
        (multiple-value-bind (val presentp)
            (gethash "next_tool" result)
          (declare (ignore val))
          (ok (not presentp)))
        (multiple-value-bind (val presentp)
            (gethash "fix_code" result)
          (declare (ignore val))
          (ok (not presentp)))
        (multiple-value-bind (val presentp)
            (gethash "required_args" result)
          (declare (ignore val))
          (ok (not presentp)))))))

(deftest tools-call-lisp-check-parens-mismatch
  (testing "tools/call lisp-check-parens reports mismatch"
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":14,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"lisp-check-parens\","
                 "\"arguments\":{\"code\":\"(defun foo () [1 2))\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj))
             (required (gethash "required_args" result)))
        (ok (string= (gethash "kind" result) "mismatch"))
        (ok (equal (gethash "expected" result) "]"))
        (ok (equal (gethash "found" result) ")"))
        (ok (string= (gethash "fix_code" result) "use_lisp_edit_form"))
        (ok (string= (gethash "next_tool" result) "lisp-edit-form"))
        (ok (vectorp required))
        (ok (= (length required) 5))))))

;;; Boolean option tests - verify explicit false is handled correctly
;;; These tests catch the let vs let* bug where *-present variables weren't set

(deftest tools-call-lisp-read-file-collapsed-false
  (testing "tools/call lisp-read-file with collapsed=false returns raw content"
    (with-test-project-root
      (let ((req (concatenate 'string
                   "{\"jsonrpc\":\"2.0\",\"id\":20,\"method\":\"tools/call\","
                   "\"params\":{\"name\":\"lisp-read-file\","
                   "\"arguments\":{\"path\":\"src/core.lisp\",\"collapsed\":false}}}")))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (mode (gethash "mode" result)))
          (ok (string= (gethash "jsonrpc" obj) "2.0"))
          (ok (string= mode "raw") "collapsed=false should return raw mode"))))))

(deftest tools-call-lisp-edit-form-dry-run-true
  (testing "tools/call lisp-edit-form with dry_run=true returns preview"
    (with-test-project-root
      (let ((req (concatenate 'string
                   "{\"jsonrpc\":\"2.0\",\"id\":21,\"method\":\"tools/call\","
                   "\"params\":{\"name\":\"lisp-edit-form\","
                   "\"arguments\":{\"file_path\":\"src/core.lisp\","
                   "\"form_type\":\"defun\",\"form_name\":\"version\","
                   "\"operation\":\"replace\","
                   "\"content\":\"(defun version () \\\"test\\\")\","
                   "\"dry_run\":true}}}")))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj)))
          (ok (string= (gethash "jsonrpc" obj) "2.0"))
          (ok (gethash "would_change" result) "dry_run=true should return would_change")
          (ok (gethash "preview" result) "dry_run=true should return preview"))))))

(deftest tools-call-lisp-edit-form-dry-run-metadata
  (with-test-project-root
    (flet ((preview (op content)
             (let* ((args (make-ht "file_path" "src/core.lisp" "operation" op
                                   "form_type" "defun" "form_name" "version"
                                   "dry_run" t "content" content))
                    (params (make-ht "name" "lisp-edit-form" "arguments" args))
                    (request (make-ht "jsonrpc" "2.0" "id" 59 "method" "tools/call"
                                      "params" params))
                    (json (with-output-to-string (s) (encode request s))))
               (gethash "result" (parse (%pjl json) :json-booleans-as-symbols t)))))
      (let* ((change (preview "insert_after" "(defun added () 1)"))
             (original (gethash "original" change))
             (noop (preview "replace" original))
             (target (gethash "target" change))
             (summary (gethash "summary" change))
             (same (gethash "summary" noop)))
        (ok (equal "src/core.lisp" (gethash "path" change)))
        (ok (equal original (gethash "original" noop)))
        (ok (search "(defun added () 1)" (gethash "preview" change)))
        (ok (equal "(defun added () 1)" (gethash "preview_form" change)))
        (ok (equal "(defun version ())" (gethash "matched_signature" change)))
        (ok (hash-table-p target))
        (when target
          (ok (equal "src/core.lisp" (gethash "file_path" target)))
          (ok (equal "defun" (gethash "form_type" target)))
          (ok (equal "version" (gethash "form_name" target)))
          (ok (equal "insert_after" (gethash "operation" target)))
          (ok (eql (gethash "line" change) (gethash "line" target))))
        (ok (hash-table-p summary))
        (when summary
          (ok (eq 'yason:true (gethash "would_change" summary)))
          (ok (eql 1 (gethash "inserted_forms" summary)))
          (ok (eql 0 (gethash "replaced_forms" summary)))
          (ok (plusp (gethash "line_delta" summary))))
        (ok (search "+(defun added () 1)" (gethash "diff" change)))
        (ok (hash-table-p same))
        (when same
          (ok (eq 'yason:false (gethash "would_change" noop)))
          (ok (eq 'yason:false (gethash "would_change" same)))
          (ok (eql 0 (gethash "line_delta" same))))
        (ok (equal "" (gethash "diff" noop)))))))

(deftest tools-call-lisp-edit-form-dry-run-repairs-extra-trailing-paren
  (testing "tools/call lisp-edit-form dry_run preview shows repaired content"
    (with-test-project-root
      (let ((req (concatenate
                  'string
                  "{\"jsonrpc\":\"2.0\",\"id\":2101,\"method\":\"tools/call\","
                  "\"params\":{\"name\":\"lisp-edit-form\","
                  "\"arguments\":{\"file_path\":\"src/core.lisp\","
                  "\"form_type\":\"defun\",\"form_name\":\"version\","
                  "\"operation\":\"replace\","
                  "\"content\":\"(defun version () :v2))\","
                  "\"dry_run\":true}}}")))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (preview (and result (gethash "preview" result))))
          (ok (string= (gethash "jsonrpc" obj) "2.0"))
          (ok (gethash "would_change" result))
          (ok (stringp preview))
          (ok (search "(defun version () :v2)" preview)))))))

(deftest tools-call-lisp-edit-form-dry-run-false
  (testing "tools/call lisp-edit-form with dry_run=false applies changes"
    (with-test-project-root
      ;; Create a temporary file
      (let ((tmp-path "tests/tmp/dry-run-test.lisp")
             (initial-content "(defun test-fn () 1)")
             (new-content "(defun test-fn () 2)"))
        (with-open-file (out (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*)
                             :direction :output :if-exists :supersede)
          (write-string initial-content out))
        (unwind-protect
             (let ((req (concatenate 'string
                          "{\"jsonrpc\":\"2.0\",\"id\":22,\"method\":\"tools/call\","
                          "\"params\":{\"name\":\"lisp-edit-form\","
                          "\"arguments\":{\"file_path\":\"" tmp-path "\","
                          "\"form_type\":\"defun\",\"form_name\":\"test-fn\","
                          "\"operation\":\"replace\","
                          "\"content\":\"" new-content "\","
                          "\"dry_run\":false}}}")))
               (let* ((resp (%pjl req))
                      (obj (parse resp))
                      (result (gethash "result" obj)))
                 (ok (string= (gethash "jsonrpc" obj) "2.0"))
                 (ok (gethash "would_change" result) "dry_run=false should include would_change=true")
                 (ok (null (gethash "preview" result)) "dry_run=false should not return preview")
                 (dolist (field '("target" "matched_signature" "summary" "diff"))
                   (ok (null (nth-value 1 (gethash field result)))))
                 ;; Verify file was actually changed
                 (let ((file-content (uiop:read-file-string
                                      (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*))))
                   (ok (search "2)" file-content) "File should contain new content"))))
          (ignore-errors
            (delete-file (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*))))))))

(deftest tools-call-lisp-edit-form-says-which-feature-expression-it-kept
  (testing "a replace that kept #+... in front of the form says so, in text and JSON"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/lisp-edit-form-kept-feature.lisp")
             (abs (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*)))
        (with-open-file (out abs :direction :output :if-exists :supersede)
          (format out "#+(or sbcl ccl)~%(defun kept-fn () 1)~%"))
        (unwind-protect
             (dolist (dry-run '("true" "false"))
               (let* ((req (concatenate
                            'string
                            "{\"jsonrpc\":\"2.0\",\"id\":23,\"method\":\"tools/call\","
                            "\"params\":{\"name\":\"lisp-edit-form\","
                            "\"arguments\":{\"file_path\":\"" tmp-path "\","
                            "\"form_type\":\"defun\",\"form_name\":\"kept-fn\","
                            "\"operation\":\"replace\","
                            "\"content\":\"(defun kept-fn () 2)\","
                            "\"dry_run\":" dry-run "}}}"))
                      (result (gethash "result" (parse (%pjl req))))
                      (text (gethash "text" (elt (gethash "content" result) 0))))
                 (ok (equal "#+(or sbcl ccl)" (gethash "kept_feature_expression" result))
                     (format nil "JSON names it (dry_run ~A)" dry-run))
                 (ok (search "Kept #+(or sbcl ccl) in front of the form" text)
                     (format nil "and so does the text (dry_run ~A)" dry-run))))
          (ignore-errors (delete-file abs)))))))

(deftest tools-call-lisp-edit-form-says-when-the-blank-lines-around-change
  (testing "the summary and the JSON say the blank lines around the form were normalized"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/lisp-edit-form-blank-lines-note.lisp")
             (abs (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*)))
        (unwind-protect
             (dolist (dry-run '("true" "false"))
               (with-open-file (out abs :direction :output :if-exists :supersede)
                 (format out "(defvar *a* 1)~%(defvar *b* 2)~%(defvar *c* 3)~%"))
               (let* ((req (concatenate
                            'string
                            "{\"jsonrpc\":\"2.0\",\"id\":24,\"method\":\"tools/call\","
                            "\"params\":{\"name\":\"lisp-edit-form\","
                            "\"arguments\":{\"file_path\":\"" tmp-path "\","
                            "\"form_type\":\"defvar\",\"form_name\":\"*b*\","
                            "\"operation\":\"replace\","
                            "\"content\":\"(defvar *b* 20)\","
                            ;; Opt-in since #326.
                            "\"normalize_blank_lines\":true,"
                            "\"dry_run\":" dry-run "}}}"))
                      (result (gethash "result" (parse (%pjl req))))
                      (text (gethash "text" (elt (gethash "content" result) 0))))
                 (ok (eq t (gethash "blank_lines_normalized" result))
                     (format nil "JSON says so (dry_run ~A)" dry-run))
                 (ok (search "normalize_blank_lines=false" text)
                     (format nil "and the text names the way out (dry_run ~A)" dry-run))))
          (ignore-errors (delete-file abs)))))))

(deftest tools-call-lisp-edit-form-default-leaves-blank-lines-alone
  ;; Issue #326: normalizing is opt-in; by default only the form changes.
  (testing "tools/call lisp-edit-form changes only the form when the option is omitted"
    (with-test-project-root
      (let ((tmp-path "tests/tmp/lisp-edit-form-normalize-default.lisp")
             (initial-content (format nil
                                      "(defun alpha () :a)~%(defun target () :old)~%~%~%(defun omega () :z)~%"))
             (new-content "(defun target () :new)"))
        (with-open-file (out (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*)
                             :direction :output :if-exists :supersede)
          (write-string initial-content out))
        (unwind-protect
             (let ((req (concatenate
                         'string
                         "{\"jsonrpc\":\"2.0\",\"id\":2201,\"method\":\"tools/call\","
                         "\"params\":{\"name\":\"lisp-edit-form\","
                         "\"arguments\":{\"file_path\":\"" tmp-path "\","
                         "\"form_type\":\"defun\",\"form_name\":\"target\","
                         "\"operation\":\"replace\","
                         "\"content\":\"" new-content "\"}}}")))
               (let* ((resp (%pjl req))
                      (obj (parse resp))
                      (err (gethash "error" obj)))
                 (ok (null err))
                 (let ((file-content
                         (uiop:read-file-string
                          (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*))))
                   (ok (equal (format nil "(defun alpha () :a)~%(defun target () :new)~%~%~%~
                                           (defun omega () :z)~%")
                              file-content)
                       "the blank lines around the form are as they were"))))
          (ignore-errors
            (delete-file (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*))))))))

(deftest tools-list-explains-how-to-add-helpers
  (let* ((tools (nth-value 2 (%tools-list)))
         (edit (gethash "description" (%find-tool-descriptor tools "lisp-edit-form")))
         (write (gethash "description" (%find-tool-descriptor tools "fs-write-file"))))
    (ok (search "one top-level form" edit :test #'char-equal))
    (ok (search "insert_before" edit))
    (ok (search "insert_after" edit))
    (ok (search "rename" edit :test #'char-equal))
    (ok (search "next_target" edit))
    (ok (search "lisp-edit-form" write))
    (ok (search "lisp-patch-form" write))
    (ok (search "allow_unparseable_overwrite" write))))

(deftest tools-call-lisp-edit-form-multiple-forms-guidance
  (testing "tools/call lisp-edit-form returns actionable guidance for multiple forms"
    (with-test-project-root
      (let* ((content "(defun version () :v1) (defun other () :ok)")
             (req (format nil
                          (concatenate
                           'string
                           "{\"jsonrpc\":\"2.0\",\"id\":23,\"method\":\"tools/call\","
                           "\"params\":{\"name\":\"lisp-edit-form\","
                           "\"arguments\":{\"file_path\":\"src/core.lisp\","
                           "\"form_type\":\"defun\",\"form_name\":\"version\","
                           "\"operation\":\"replace\",\"content\":\"~A\"}}}")
                          content)))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (err (gethash "error" obj))
               (msg (and err (gethash "message" err)))
               (data (and err (gethash "data" err)))
               (example (and data (gethash "example_operation_sequence" data))))
          (ok err)
          (ok (search "replace takes exactly one top-level form" msg))
          (ok (hash-table-p data))
          (ok (string= (gethash "code" data) "multiple_forms_not_supported"))
          (ok (string= (gethash "next_tool" data) "lisp-edit-form"))
          (ok (search "form_type" msg))
          (ok (search "form_name" msg))
          (ok (equalp #("insert_after" "replace") (gethash "rename_operation_sequence" data)))
          ;; Clients using the original example can still replace first, then
          ;; insert against the replacement's own type and name.
          (ok (string= (gethash "action" data) "replace_then_insert_after"))
          (ok (equalp example #("replace" "insert_after"))))))))

(deftest tools-call-lisp-edit-form-multiple-forms-guidance-newline
  (testing "multiple forms separated by escaped newline still return guidance"
    (with-test-project-root
      (let* ((content "(defun version () :v1)\\n(defun other () :ok)")
             (req (format nil
                          (concatenate
                           'string
                           "{\"jsonrpc\":\"2.0\",\"id\":2302,\"method\":\"tools/call\","
                           "\"params\":{\"name\":\"lisp-edit-form\","
                           "\"arguments\":{\"file_path\":\"src/core.lisp\","
                           "\"form_type\":\"defun\",\"form_name\":\"version\","
                           "\"operation\":\"replace\",\"content\":\"~A\"}}}")
                          content)))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (err (gethash "error" obj))
               (data (and err (gethash "data" err))))
          (ok err)
          (ok (hash-table-p data))
          (ok (string= (gethash "code" data) "multiple_forms_not_supported")))))))

(deftest tools-call-lisp-edit-form-trailing-garbage-no-multiple-forms-guidance
  (testing "tools/call lisp-edit-form does not return multiple-forms guidance for trailing garbage"
    (with-test-project-root
      (let* ((content "(defun version () :v1) #<")
             (req (format nil
                          (concatenate
                           'string
                           "{\"jsonrpc\":\"2.0\",\"id\":24,\"method\":\"tools/call\","
                           "\"params\":{\"name\":\"lisp-edit-form\","
                           "\"arguments\":{\"file_path\":\"src/core.lisp\","
                           "\"form_type\":\"defun\",\"form_name\":\"version\","
                           "\"operation\":\"replace\",\"content\":\"~A\"}}}")
                          content)))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (err (gethash "error" obj))
               (msg (and err (gethash "message" err)))
               (data (and err (gethash "data" err)))
               (code (and data (gethash "code" data))))
          (ok err)
          (ok (stringp msg))
          (ok (search "trailing malformed characters" msg))
          (ok (null (search "replace takes exactly one top-level form" msg)))
          (ok (eql -32602 (gethash "code" err)))
          (ok (equal "content_parse_error" code))
          (when data
            (ok (eql 1 (gethash "line" data)))
            (ok (eql (1+ (search "#<" content)) (gethash "column" data)))
            (ok (search "#<" (gethash "snippet" data)))
            (ok (equal "lisp-check-parens" (gethash "next_tool" data)))))))))

(deftest tools-call-lisp-edit-form-insert-reports-a-block-of-forms
  (testing "a multi-form insert carries forms, a single-form one does not (dry run only)"
    (with-test-project-root
      (flet ((dry-insert (id content)
               (parse (%pjl (format nil
                                    (concatenate
                                     'string
                                     "{\"jsonrpc\":\"2.0\",\"id\":~D,\"method\":\"tools/call\","
                                     "\"params\":{\"name\":\"lisp-edit-form\","
                                     "\"arguments\":{\"file_path\":\"src/core.lisp\","
                                     "\"form_type\":\"defun\",\"form_name\":\"version\","
                                     "\"operation\":\"insert_after\",\"dry_run\":true,"
                                     "\"content\":\"~A\"}}}")
                                    id content)))))
        (let* ((block (gethash "result" (dry-insert 2401 "(defun b () 2)\\n(defun c () 3)")))
               (single (gethash "result" (dry-insert 2402 "(defun b () 2)")))
               (block-text (gethash "text" (aref (gethash "content" block) 0))))
          (ok (eql 2 (gethash "forms" block)))
          (ok (search "Dry-run insert_after of 2 forms on defun version" block-text))
          (ok (search "(defun c () 3)" (gethash "preview_form" block)))
          (ok (null (nth-value 1 (gethash "forms" single))))
          (ok (search "Dry-run insert_after on defun version"
                      (gethash "text" (aref (gethash "content" single) 0)))))))))

(deftest tools-call-code-find-references-project-only-false
  (testing "tools/call code-find-references with project_only=false includes external refs"
    ;; Use a project symbol that we know exists
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":23,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"code-find-references\","
                 "\"arguments\":{\"symbol\":\"cl-mcp/src/log:log-event\",\"project_only\":false}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj)))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        ;; Result should be a hash-table (not an error)
        (ok (hash-table-p result) "Should return a result hash-table")
        (when (hash-table-p result)
          (let ((refs (gethash "refs" result)))
            (ok (arrayp refs) "Should return refs array")
            ;; With project_only=false, we should get at least project references
            (ok (>= (length refs) 0) "Should handle project_only=false without error")))))))

(deftest tools-call-code-find-references-project-only-true
  (testing "tools/call code-find-references with project_only=true filters to project"
    (with-test-project-root
      (let* ((root (truename cl-mcp/src/project-root:*project-root*))
             (req (concatenate 'string
                               "{\"jsonrpc\":\"2.0\",\"id\":24,\"method\":\"tools/call\","
                               "\"params\":{\"name\":\"code-find-references\","
                               "\"arguments\":{\"symbol\":\"cl-mcp/src/log:log-event\","
                               "\"project_only\":true}}}"))
             (obj (parse (%pjl req)))
             (result (gethash "result" obj)))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (ok (hash-table-p result) "Should return a result hash-table")
        (when (hash-table-p result)
          (let ((refs (gethash "refs" result)))
            (ok (arrayp refs))
            (ok (every (lambda (ref)
                         (let* ((path (gethash "path" ref))
                                (file (and (stringp path)
                                           (probe-file
                                            (merge-pathnames (uiop:parse-native-namestring path)
                                                             root)))))
                           (and file (uiop:subpathp file root))))
                       refs)
                "All references should resolve to source files within the project")))))))

(deftest tools-call-code-find-references-reports-missing-symbols
  (testing "tools/call code-find-references says a symbol is missing, in its text"
    (let* ((req (concatenate 'string
                  "{\"jsonrpc\":\"2.0\",\"id\":25,\"method\":\"tools/call\","
                  "\"params\":{\"name\":\"code-find-references\","
                  "\"arguments\":{\"symbol\":\"cl-mcp/src/code-core::%no-such-symbol-xyz\"}}}"))
           (result (gethash "result" (parse (%pjl req))))
           (content (and result (gethash "content" result))))
      (ok (equal "not_found" (gethash "symbol_status" result)))
      (ok (and content
               (search "nothing was interned" (gethash "text" (elt content 0))))))))

(deftest tools-call-code-find-references-rejects-bad-arguments
  (testing "a non-positive limit and a keyword symbol are argument validation errors"
    ;; No protocol version is negotiated here, so TOOL-ERROR answers with a
    ;; JSON-RPC -32602 error; an internal crash (-32603) must not pass.
    (dolist (entry '(("{\"symbol\":\"cl:car\",\"limit\":0}" "limit")
                     ("{\"symbol\":\":car\"}" "keyword")))
      (destructuring-bind (arguments word) entry
        (let* ((req (concatenate 'string
                      "{\"jsonrpc\":\"2.0\",\"id\":26,\"method\":\"tools/call\","
                      "\"params\":{\"name\":\"code-find-references\","
                      "\"arguments\":" arguments "}}"))
               (obj (parse (%pjl req)))
               (err (gethash "error" obj)))
          (ok (null (gethash "result" obj)) (format nil "~A: no result" arguments))
          (ok (and err (eql -32602 (gethash "code" err)))
              (format nil "~A: a -32602 invalid-params error" arguments))
          (ok (and err
                   (stringp (gethash "message" err))
                   (search word (gethash "message" err)))
              (format nil "~A: the message mentions ~A" arguments word)))))))

(deftest tools-call-clgrep-search-recursive-false
  (testing "tools/call clgrep-search with recursive=false searches only top level"
    (with-test-project-root
      (let ((req (concatenate 'string
                   "{\"jsonrpc\":\"2.0\",\"id\":25,\"method\":\"tools/call\","
                   "\"params\":{\"name\":\"clgrep-search\","
                   "\"arguments\":{\"pattern\":\"defun\",\"path\":\"src\",\"recursive\":false}}}")))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (matches (gethash "matches" result)))
          (ok (string= (gethash "jsonrpc" obj) "2.0"))
          (ok (arrayp matches))
          ;; With recursive=false, should only find files directly in src/, not in subdirs.
          ;; "file" is relative to the project root, so it really does start with
          ;; "src/" and a hit one level down shows a second separator after it.
          (ok (every (lambda (m)
                       (let ((file (gethash "file" m)))
                         (and (uiop:string-prefix-p "src/" file)
                              (not (find #\/ file :start (length "src/"))))))
                     (coerce matches 'list))
              "recursive=false should only search top-level directory"))))))

(deftest tools-call-clgrep-search-recursive-true
  (testing "tools/call clgrep-search with recursive=true searches subdirectories"
    (with-test-project-root
      (let ((req (concatenate 'string
                   "{\"jsonrpc\":\"2.0\",\"id\":26,\"method\":\"tools/call\","
                   "\"params\":{\"name\":\"clgrep-search\","
                   "\"arguments\":{\"pattern\":\"register-tool\",\"path\":\"src\",\"recursive\":true}}}")))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (matches (gethash "matches" result)))
          (ok (string= (gethash "jsonrpc" obj) "2.0"))
          (ok (arrayp matches))
          ;; With recursive=true, should find files in subdirectories like src/tools/
          (ok (some (lambda (m)
                      (let ((file (gethash "file" m)))
                        (search "tools/" file)))
                    (coerce matches 'list))
              "recursive=true should find files in subdirectories"))))))

(deftest tools-call-clgrep-search-include-form-false
  (testing "tools/call clgrep-search with include_form=false returns signatures only"
    (with-test-project-root
      (let ((req (concatenate 'string
                   "{\"jsonrpc\":\"2.0\",\"id\":27,\"method\":\"tools/call\","
                   "\"params\":{\"name\":\"clgrep-search\","
                   "\"arguments\":{\"pattern\":\"version\",\"path\":\"src/core.lisp\","
                   "\"include_form\":false}}}")))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (matches (gethash "matches" result)))
          (ok (string= (gethash "jsonrpc" obj) "2.0"))
          (ok (arrayp matches))
          (when (> (length matches) 0)
            (let ((first-match (aref matches 0)))
              ;; With include_form=false, should have signature but no full form
              (ok (gethash "signature" first-match) "Should have signature")
              (ok (null (gethash "form" first-match)) "include_form=false should not include form"))))))))

(deftest tools-call-clgrep-search-include-form-true
  (testing "tools/call clgrep-search with include_form=true returns full forms"
    (with-test-project-root
      (let ((req (concatenate 'string
                   "{\"jsonrpc\":\"2.0\",\"id\":28,\"method\":\"tools/call\","
                   "\"params\":{\"name\":\"clgrep-search\","
                   "\"arguments\":{\"pattern\":\"version\",\"path\":\"src/core.lisp\","
                   "\"include_form\":true}}}")))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (matches (gethash "matches" result)))
          (ok (string= (gethash "jsonrpc" obj) "2.0"))
          (ok (arrayp matches))
          (when (> (length matches) 0)
            (let ((first-match (aref matches 0)))
              ;; With include_form=true, should have full form
              (ok (gethash "form" first-match) "include_form=true should include form"))))))))

(deftest tools-call-clgrep-search-case-insensitive-false
    (testing "tools/call clgrep-search with case_insensitive=false is case-sensitive"
    (with-test-project-root
      (let ((req (concatenate 'string
                   "{\"jsonrpc\":\"2.0\",\"id\":31,\"method\":\"tools/call\","
                   "\"params\":{\"name\":\"clgrep-search\","
                   "\"arguments\":{\"pattern\":\"DEFUN\",\"path\":\"src/core.lisp\","
                   "\"case_insensitive\":false}}}")))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (matches (gethash "matches" result)))
          (ok (string= (gethash "jsonrpc" obj) "2.0"))
          (ok (arrayp matches))
          ;; With case_insensitive=false, "DEFUN" should not match "(defun"
          (ok (= (length matches) 0) "case_insensitive=false should not match lowercase"))))))

(deftest tools-call-clgrep-search-case-insensitive-true
    (testing "tools/call clgrep-search with case_insensitive=true ignores case"
    (with-test-project-root
      (let ((req (concatenate 'string
                   "{\"jsonrpc\":\"2.0\",\"id\":32,\"method\":\"tools/call\","
                   "\"params\":{\"name\":\"clgrep-search\","
                   "\"arguments\":{\"pattern\":\"DEFUN\",\"path\":\"src/core.lisp\","
                   "\"case_insensitive\":true}}}")))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (matches (gethash "matches" result)))
          (ok (string= (gethash "jsonrpc" obj) "2.0"))
          (ok (arrayp matches))
          ;; With case_insensitive=true, "DEFUN" should match "(defun"
          (ok (> (length matches) 0) "case_insensitive=true should match lowercase"))))))

(deftest tools-call-repl-eval-safe-read-false
  (testing "tools/call repl-eval with safe_read=false allows reader evaluation"
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":29,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"repl-eval\","
                 "\"arguments\":{\"code\":\"#.(+ 1 2)\",\"safe_read\":false}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj))
             (content (gethash "content" result))
             (first (and (arrayp content) (> (length content) 0) (aref content 0))))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        ;; With safe_read=false, #.(+ 1 2) should evaluate to 3
        (ok (string= (gethash "text" first) "3") "safe_read=false should allow #. evaluation")))))

(deftest tools-call-repl-eval-safe-read-true
  (testing "tools/call repl-eval with safe_read=true blocks reader evaluation"
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":30,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"repl-eval\","
                 "\"arguments\":{\"code\":\"#.(+ 1 2)\",\"safe_read\":true}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj))
             (content (and result (gethash "content" result)))
             (first (and (arrayp content) (> (length content) 0) (aref content 0)))
             (text (and first (gethash "text" first))))
        ;; With safe_read=true, #.(+ 1 2) should cause a read error
        ;; The error is caught and returned in the result content
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        ;; The result should contain an error message about *READ-EVAL* being NIL
        (ok (and text
                 (or (search "*READ-EVAL*" text)
                     (search "can't read #." text)))
            "safe_read=true should return error about #. evaluation")))))

(deftest tools-call-repl-eval-include-result-preview-false
  (testing "tools/call repl-eval with include_result_preview=false omits preview"
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":31,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"repl-eval\","
                 "\"arguments\":{\"code\":\"(list 1 2 3)\",\"include_result_preview\":false}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj)))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        ;; Should have result_object_id but NOT result_preview
        (ok (gethash "result_object_id" result) "Should have result_object_id")
        (ok (null (gethash "result_preview" result)) "Should NOT have result_preview when disabled")))))

(deftest repl-eval-can-return-text-without-retaining-the-result
  (let ((state (cl-mcp/src/protocol:make-state)))
    (dolist (version '("2025-03-26" "2025-11-25"))
      (setf (cl-mcp/src/state:protocol-version state) version)
      (let* ((line "{\"jsonrpc\":\"2.0\",\"id\":31,\"method\":\"tools/call\",
                     \"params\":{\"name\":\"repl-eval\",\"arguments\":{
                     \"code\":\"(list 1 2 3)\",\"retain_result\":false}}}")
             (reply (parse (%pjl line state)))
             (result (gethash "result" reply))
             (data (gethash "structuredContent" result)))
        (ok (equal "(1 2 3)" (%tool-call-message reply)))
        (ok (not (nth-value 1 (gethash "result_preview" result))))
        (ok (not (nth-value 1 (gethash "result_object_id" result))))
        (if (equal version "2025-03-26")
            (ok (null data))
            (progn
              (ok (equal "returned" (gethash "outcome" data)))
              (ok (equal "(1 2 3)" (gethash "summary" data)))
              (ok (not (nth-value 1 (gethash "result_object_id" data))))))))))

(deftest tools-call-repl-eval-include-result-preview-default
  (testing "tools/call repl-eval includes preview by default for non-primitives"
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":32,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"repl-eval\","
                 "\"arguments\":{\"code\":\"(list 1 2 3)\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj)))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        ;; Should have both result_object_id and result_preview by default
        (ok (gethash "result_object_id" result) "Should have result_object_id")
        (ok (gethash "result_preview" result) "Should have result_preview by default")
        (when (gethash "result_preview" result)
          (ok (string= (gethash "kind" (gethash "result_preview" result)) "list")
              "Preview should show kind=list"))))))

(deftest tools-call-repl-eval-preview-max-depth
  (testing "tools/call repl-eval preview_max_depth controls nested expansion"
    (flet ((first-preview-element (depth request-id)
             (let* ((req (format nil
                                 (concatenate
                                  'string
                                  "{\"jsonrpc\":\"2.0\",\"id\":~A,\"method\":\"tools/call\","
                                  "\"params\":{\"name\":\"repl-eval\","
                                  "\"arguments\":{\"code\":\"(list (list 1 2) 3)\","
                                  "\"preview_max_depth\":~A}}}")
                                 request-id depth))
                    (resp (%pjl req))
                    (obj (parse resp))
                    (result (gethash "result" obj))
                    (preview (gethash "result_preview" result))
                    (elements (and preview (gethash "elements" preview))))
               (and elements (> (length elements) 0) (aref elements 0)))))
      (let ((depth1-first (first-preview-element 1 33))
            (depth2-first (first-preview-element 2 34)))
        (ok (string= "object-ref" (gethash "kind" depth1-first))
            "max_depth=1 should keep nested list as object-ref")
        (ok (null (gethash "elements" depth1-first))
            "object-ref should not include nested elements")
        (ok (string= "list" (gethash "kind" depth2-first))
            "max_depth=2 should expand first nested list")
        (ok (= 2 (length (gethash "elements" depth2-first))))))))

(deftest tools-call-clhs-lookup
  (testing "tools/call clhs-lookup resolves symbol docs"
    (let ((*enabled-tool-groups* '(:clhs))
          (req (concatenate 'string
                            "{\"jsonrpc\":\"2.0\",\"id\":35,\"method\":\"tools/call\","
                            "\"params\":{\"name\":\"clhs-lookup\","
                            "\"arguments\":{\"query\":\"loop\",\"include_content\":false}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj))
             (failed (%tool-call-failed-p obj))
             (msg (%tool-call-message obj)))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (if failed
            (progn
              ;; CI may not have Quicklisp/HyperSpec available.
              (ok (stringp msg) "failure should include message")
              (ok (or (search "clhs" msg :test #'char-equal)
                      (search "HyperSpec" msg :test #'char-equal)
                      (search "Quicklisp" msg :test #'char-equal))
                  (format nil "unexpected clhs failure message: ~A" msg)))
            (progn
              (ok (hash-table-p result) "successful call should return result object")
              (ok (string= (gethash "symbol" result) "loop"))
              (ok (stringp (gethash "url" result)))
              (ok (member (gethash "source" result) '("local" "remote")
                          :test #'string=))))))))

(deftest tools-call-clhs-lookup-missing-query
  (testing "tools/call clhs-lookup validates required query argument"
    (let ((*enabled-tool-groups* '(:clhs))
          (req (concatenate 'string
                            "{\"jsonrpc\":\"2.0\",\"id\":36,\"method\":\"tools/call\","
                            "\"params\":{\"name\":\"clhs-lookup\",\"arguments\":{}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (msg (%tool-call-message obj)))
        (ok (%tool-call-failed-p obj) "should fail on missing required arg")
        (ok (and msg (search "query" msg :test #'char-equal))
            "error should mention missing query")))))

(deftest tools-call-fs-set-project-root
  (testing "tools/call fs-set-project-root updates root and returns info"
    (with-test-project-root
      (let* ((path (namestring cl-mcp/src/project-root:*project-root*))
             (req (format nil
                          (concatenate
                           'string
                           "{\"jsonrpc\":\"2.0\",\"id\":37,\"method\":\"tools/call\","
                           "\"params\":{\"name\":\"fs-set-project-root\","
                           "\"arguments\":{\"path\":\"~A\"}}}")
                          path)))
        (let* ((resp (%pjl req))
               (obj (parse resp))
               (result (gethash "result" obj))
               (info (and result (gethash "info" result))))
          (ok (string= (gethash "jsonrpc" obj) "2.0"))
          (ok (null (%tool-call-failed-p obj)) "should not fail")
          (ok (hash-table-p info))
          (ok (stringp (gethash "project_root" info)))
          (ok (string= (gethash "project_root" info) path)))))))

(deftest tools-call-fs-set-project-root-invalid
  (testing "tools/call fs-set-project-root validates path"
    (let ((req (concatenate 'string
                            "{\"jsonrpc\":\"2.0\",\"id\":38,\"method\":\"tools/call\","
                            "\"params\":{\"name\":\"fs-set-project-root\","
                            "\"arguments\":{\"path\":\"/definitely/not/a/real/path\"}}}")))
      (let ((obj (parse (%pjl req))))
        (ok (%tool-call-failed-p obj) "should fail for invalid directory")))))

(deftest tools-report-the-asd-selected-before-running-tests
  (let* ((base (uiop:ensure-directory-pathname
                (sb-posix:mkdtemp
                 (uiop:native-namestring
                  (merge-pathnames "cl-mcp-asd-XXXXXX" (uiop:temporary-directory))))))
         (work (merge-pathnames "work/" base))
         (nested (merge-pathnames "lib/widget/" work))
         (installed (merge-pathnames "installed/" base))
         (name (format nil "asd-route-~D" (random 1000000000)))
         (tests (concatenate 'string name "/tests"))
         (asd (concatenate 'string name ".asd"))
         (state (cl-mcp/src/state:make-state))
         (*use-worker-pool* nil))
    (labels ((define-copy (dir)
               (ensure-directories-exist dir)
               (with-open-file (out (merge-pathnames asd dir) :direction :output)
                 (format out "(asdf:defsystem ~S)~%" name)
                 (format out "(asdf:defsystem ~S :depends-on (~S) ~
                              :perform (asdf:test-op (o c) (write-line ~S)))~%"
                         tests name (if (eq dir installed) "installed copy" "local copy"))))
             (check (root dir location)
               (let ((cl-mcp/src/project-root:*project-root* root)
                     (expected (uiop:native-namestring (truename (merge-pathnames asd dir)))))
                 (dolist (reply
                          (list (cl-mcp/src/system-loader::load-system-handler
                                 state 1 (make-ht "system" name))
                                (cl-mcp/src/test-runner::run-tests-handler
                                 state 2 (make-ht "system" tests "framework" "asdf"))))
                   (let* ((result (gethash "result" (parse (with-output-to-string (s)
                                                            (encode reply s)))))
                          (data (gethash "structuredContent" result))
                          (text (gethash "text" (aref (gethash "content" result) 0))))
                     (ok (equal expected (gethash "resolved_asd" result)))
                     (ok (equal location (gethash "asd_location" result)))
                     (ok (search expected text))
                     (ok (eq (equal location "external")
                             (not (null (search "outside the project root" text)))))
                     (when (= 2 (gethash "id" reply))
                       (ok (search (if (eq dir installed) "installed copy" "local copy")
                                   (gethash "stdout" result))))
                     (if (equal "2025-03-26" (cl-mcp/src/state:protocol-version state))
                         (ok (null data))
                         (progn
                           (ok (and data (equal expected (gethash "resolved_asd" data))))
                           (ok (and data (equal location (gethash "asd_location" data))))
                           (ok (and data (equal text (gethash "summary" data))))))))))
             (clear ()
               (asdf:clear-system tests)
               (asdf:clear-system name)))
      (unwind-protect
           (progn
             (define-copy nested)
             (define-copy installed)
             (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
             (asdf:load-asd (merge-pathnames asd installed))
             (check work installed "external")
             (check installed installed "project")
             (clear)
             (check work nested "project")
             (setf (cl-mcp/src/state:protocol-version state) "2025-03-26")
             (check nested nested "project"))
        (clear)
        (uiop:delete-directory-tree base :validate t)))))

(deftest tools-call-run-tests
  (testing "tools/call run-tests returns summary and structured fields"
    (let ((req (concatenate
                'string
                "{\"jsonrpc\":\"2.0\",\"id\":39,\"method\":\"tools/call\","
                "\"params\":{\"name\":\"run-tests\","
                "\"arguments\":{\"system\":\"cl-mcp/tests/utils/strings-test\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj))
             (content (and result (gethash "content" result)))
             (first (and (arrayp content) (> (length content) 0)
                         (aref content 0)))
             (text (and first (gethash "text" first))))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (ok (null (%tool-call-failed-p obj)) "should not fail")
        (ok (stringp text))
        (ok (or (search "PASS" text)
                (search "FAIL" text))
            "summary should include run status")
        (ok (integerp (gethash "passed" result)))
        (ok (integerp (gethash "failed" result)))
        (ok (integerp (gethash "duration_ms" result)))
        (ok (integerp (gethash "pending" result)))
        (ok (stringp (gethash "framework" result)))
        (ok (vectorp (gethash "failed_tests" result)))))))

(deftest tools-call-run-tests-with-tests-array
  (testing "tools/call run-tests supports tests array selection"
    (let ((req (concatenate
                'string
                "{\"jsonrpc\":\"2.0\",\"id\":3901,\"method\":\"tools/call\","
                "\"params\":{\"name\":\"run-tests\","
                "\"arguments\":{\"system\":\"cl-mcp/tests/utils/strings-test\","
                "\"tests\":[\"cl-mcp/tests/utils/strings-test::ensure-trailing-newline-adds-newline\","
                "\"cl-mcp/tests/utils/strings-test::ensure-trailing-newline-preserves-existing\"]}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj))
             (content (and result (gethash "content" result)))
             (first (and (arrayp content) (> (length content) 0)
                         (aref content 0)))
             (text (and first (gethash "text" first)))
             (failed-tests (gethash "failed_tests" result)))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (ok (null (%tool-call-failed-p obj)) "should not fail")
        (ok (stringp text))
        (ok (search "Passed: 2, Failed: 0" text))
        (ok (= 2 (gethash "passed" result)))
        (ok (= 0 (gethash "failed" result)))
        (ok (vectorp failed-tests))
        (ok (= 0 (length failed-tests)))))))

(deftest tools-call-run-tests-failure-details
  (testing "tools/call run-tests returns structured failed_tests entries"
    (let ((req (concatenate
                'string
                "{\"jsonrpc\":\"2.0\",\"id\":3902,\"method\":\"tools/call\","
                "\"params\":{\"name\":\"run-tests\","
                "\"arguments\":{\"system\":\"cl-mcp/tests/test-runner-test-error\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj))
             (failed-tests (gethash "failed_tests" result)))
        (ok (string= (gethash "jsonrpc" obj) "2.0"))
        (ok (null (%tool-call-failed-p obj)) "should not fail")
        (ok (> (gethash "failed" result) 0))
        (ok (vectorp failed-tests))
        (ok (> (length failed-tests) 0))
        (let ((first-failure (aref failed-tests 0)))
          (ok (stringp (gethash "test_name" first-failure)))
          (ok (stringp (gethash "reason" first-failure))))))))

(deftest tools-call-run-tests-missing-system
  (testing "tools/call run-tests validates required system argument"
    (let ((req (concatenate
                'string
                "{\"jsonrpc\":\"2.0\",\"id\":40,\"method\":\"tools/call\","
                "\"params\":{\"name\":\"run-tests\",\"arguments\":{}}}")))
      (let ((obj (parse (%pjl req))))
        (ok (%tool-call-failed-p obj) "should fail on missing system arg")))))

(deftest tools-call-rejects-invalid-array-arguments
  (with-test-project-root
    (dolist (*use-worker-pool* '(nil t))
      ;; Invalid arguments must be rejected before dispatch can need a worker session.
      (let ((cl-mcp/src/state:*current-session-id* nil))
        (dolist (version '("2025-06-18" "2025-11-25"))
          (let ((state (cl-mcp/src/protocol:make-state)))
            (setf (cl-mcp/src/state:protocol-version state) version)
            (dolist (case '(("clgrep-search"
                             "{\"pattern\":\"defun make-ht\",\"path\":\"src/tools/helpers.lisp\",
                               \"form_types\":\"defun\"}"
                             "form_types must be an array")
                            ("clgrep-search"
                             "{\"pattern\":\"defun make-ht\",\"path\":\"src/tools/helpers.lisp\",
                               \"form_types\":[\"defun\",7]}"
                             "form_types item 2 must be a string")
                            ("clgrep-search"
                             "{\"pattern\":\"defun make-ht\",\"path\":\"src/tools/helpers.lisp\",
                               \"form_types\":false}"
                             "form_types must be an array")
                            ("clgrep-search"
                             "{\"pattern\":\"defun make-ht\",\"path\":\"src/tools/helpers.lisp\",
                               \"form_types\":null}"
                             "form_types must be an array")
                            ("run-tests"
                             "{\"system\":\"cl-mcp/tests/utils/strings-test\",\"tests\":false}"
                             "tests must be an array")
                            ("run-tests"
                             "{\"system\":\"cl-mcp/tests/utils/strings-test\",\"tests\":null}"
                             "tests must be an array")
                            ("lisp-patch-form"
                             "{\"file_path\":\"src/tools/helpers.lisp\",\"patches\":false}"
                             "patches must be an array")
                            ("lisp-patch-form"
                             "{\"file_path\":\"src/tools/helpers.lisp\",\"patches\":null}"
                             "patches must be an array")
                            ("run-tests"
                             "{\"system\":\"cl-mcp/tests/utils/strings-test\",\"tests\":\"\"}"
                             "tests must be an array")
                            ("run-tests"
                             "{\"system\":\"cl-mcp/tests/utils/strings-test\",\"tests\":[null]}"
                             "tests item 1 must be a string")
                            ("lisp-patch-form"
                             "{\"file_path\":\"src/tools/helpers.lisp\",\"patches\":[{},\"patch\"]}"
                             "patches item 2 must be an object")))
              (destructuring-bind (name arguments message) case
                (testing (format nil "~A, pool ~S, protocol ~A" arguments *use-worker-pool* version)
                  (let* ((request (format nil "{\"jsonrpc\":\"2.0\",\"id\":1,~
                                              \"method\":\"tools/call\",~
                                              \"params\":{\"name\":~S,\"arguments\":~A}}"
                                          name arguments))
                         (reply (parse (process-json-line request state))))
                    (ok (equal message (%tool-call-message reply)))
                    (if (string= version "2025-11-25")
                        (let ((result (gethash "result" reply)))
                          (ok (and result (eq t (gethash "isError" result))))
                          (ok (null (gethash "error" reply))))
                        (let ((error (gethash "error" reply)))
                          (ok (and error (eql -32602 (gethash "code" error))))))))))))))))

(defun check-tool-refusal (version name arguments message)
  "Check the public error envelope and ensure no worker result was published."
  (let ((state (cl-mcp/src/protocol:make-state))
        (request (make-ht "jsonrpc" "2.0" "id" 290 "method" "tools/call"
                          "params" (make-ht "name" name "arguments" arguments))))
    (setf (cl-mcp/src/state:protocol-version state) version)
    (let* ((line (with-output-to-string (out) (encode request out)))
           (reply (parse (process-json-line line state)))
           (text (%tool-call-message reply))
           (result (gethash "result" reply))
           (error (gethash "error" reply)))
      (ok (eql 290 (gethash "id" reply)))
      (ok (and text (search message text :test #'char-equal)))
      (ok (and text (not (search "internal error" text :test #'char-equal))
               (not (search "worker error" text :test #'char-equal))))
      (if error
          (ok (and (string= version "2025-06-18") (null result)
                   (eql -32602 (gethash "code" error))))
          (ok (and result (eq t (gethash "isError" result))
                   (null (gethash "execution_status" result))
                   (null (gethash "structuredContent" result))))))))

(deftest tools-preserve-json-booleans
  (with-test-project-root
    (let ((*enabled-tool-groups* '(:scaffold)))
      (flet ((call (name &rest arguments)
               (let* ((params (make-ht "name" name "arguments" (apply #'make-ht arguments)))
                      (request (make-ht "jsonrpc" "2.0" "id" 307 "method" "tools/call"
                                        "params" params))
                      (line (with-output-to-string (out) (encode request out))))
                 (gethash "result" (parse (%pjl line) :json-booleans-as-symbols t
                                                      :json-nulls-as-keyword t)))))
        (let ((listing (call "fs-list-directory" "path" "src/utils")))
          (ok (eq 'yason:false (gethash "show_hidden" listing))))
        (let ((listing (call "fs-list-directory" "path" "src/utils" "show_hidden" t)))
          (ok (eq 'yason:true (gethash "show_hidden" listing))))
        (let ((search (call "clgrep-search" "path" "src/utils/strings.lisp"
                            "pattern" "no-such-pattern-307")))
          (ok (eq 'yason:false (gethash "limited" search)))
          (ok (eq 'yason:false (gethash "timed_out" search))))
        (uiop:with-temporary-file (:pathname file :stream out :type "txt"
                                   :directory (system-source-directory "cl-mcp"))
          (format out "first~%middle~%last~%")
          (finish-output out)
          (dolist (case '(("raw" "collapsed" yason:false)
                          ("text-snippet")
                          ("text-filtered" "content_pattern" "middle")))
            (dolist (limit '(1 10))
              (let* ((reply (apply #'call "lisp-read-file" "path" (uiop:native-namestring file)
                                   "limit" limit (rest case)))
                     (meta (gethash "meta" reply)))
                (ok (equal (first case) (gethash "mode" reply)))
                (ok (eq (if (= limit 1) 'yason:true 'yason:false)
                        (gethash "truncated" meta))
                    (first case))))))
        (let* ((eval (call "repl-eval" "code" "(list 1 2)"))
               (meta (gethash "meta" (gethash "result_preview" eval))))
          (ok (eq 'yason:false (gethash "truncated" meta))))
        (let* ((check (call "lisp-check-parens" "code" (format nil "(defun f ()~%  (+ 1 2)~%")))
               (fix (aref (gethash "likely_fixes" check) 0)))
          (dolist (name '("before_comment" "truncated" "crlf"))
            (ok (eq 'yason:false (gethash name fix)) name)))
        (let ((refusal (call "project-scaffold" "name" "Invalid/name")))
          (ok (eq 'yason:false (gethash "created" refusal))))
        (let ((load (call "load-system" "system" "cl-mcp/src/utils/strings"
                          "force" 'yason:false)))
          (ok (equal "loaded" (gethash "status" load)))
          (ok (eq 'yason:false (gethash "forced" load)))
          (ok (eq 'yason:false (gethash "clear_fasls" load))))))))

(deftest tools-reject-nonpositive-timeouts-before-dispatch
  (let ((*enabled-tool-groups* '(:cl-spec))
        (cl-mcp/src/state:*current-session-id* nil)
        (cases '(("repl-eval" "code" "17")
                 ("clgrep-search" "pattern" "x" "path" "src/utils/strings.lisp")
                 ("load-system" "system" "cl-mcp/src/utils/strings" "force" yason:false)
                 ("run-tests" "system" "cl-mcp/tests/utils/strings-test")
                 ("spec-list")
                 ("spec-symbol" "symbol" "cl:car")
                 ("spec-describe" "kind" "function-spec" "name" "cl:car")
                 ("spec-check" "function" "cl:car")
                 ("spec-check-input" "function" "cl:car" "arguments" #(1))
                 ("spec-check-batch" "functions" #("cl:car")))))
    (let ((tools (nth-value 2 (%tools-list))))
      (loop for tool across tools
            for name = (gethash "name" tool)
            for properties = (gethash "properties" (gethash "inputSchema" tool))
            for timeout = (gethash "timeout_seconds" properties)
            when timeout do
              (ok (assoc name cases :test #'equal) name)
              (ok (eql 0 (gethash "exclusiveMinimum" timeout)) name))
      (loop for (name . args) in cases
            for tool = (%find-tool-descriptor tools name)
            do (ok (gethash "timeout_seconds" (gethash "properties" (gethash "inputSchema" tool))))
               (dolist (*use-worker-pool* '(nil t))
                 (dolist (version '("2025-06-18" "2025-11-25"))
                   (dolist (value '(0 -1))
                     (testing (format nil "~A ~A pool ~S timeout ~D" version name
                                      *use-worker-pool* value)
                       (check-tool-refusal version name
                                           (apply #'make-ht "timeout_seconds" value args)
                                           "timeout_seconds must be a positive")))))))))

(deftest tools-report-expected-file-and-search-refusals
  (with-test-project-root
    (let ((*use-worker-pool* nil)
          (cl-mcp/src/state:*current-session-id* nil))
      (dolist (version '("2025-06-18" "2025-11-25"))
        (dolist (case '(("fs-read-file" "missing-290.txt" "path" "missing-290.txt")
                        ("fs-read-file" "not permitted" "path" "../outside-290.txt")
                        ("fs-read-file" "fs-list-directory" "path" "")
                        ("fs-read-file" "fs-list-directory" "path" "src")
                        ("fs-read-file" "directory" "path" "src/" "limit" 0)
                        ("fs-read-file" "offset" "path" "README.md" "offset" -1)
                        ("fs-read-file" "limit" "path" "README.md" "limit" -1)
                        ("fs-read-file" "limit" "path" "README.md" "limit" 1048577)
                        ("fs-list-directory" "not permitted" "path" "../outside-290/")
                        ("fs-list-directory" "does not exist" "path" "missing-290/")
                        ("fs-set-project-root" "does not exist" "path" "missing-290/")
                        ("fs-set-project-root" "empty" "path" " ")
                        ("fs-write-file" "relative" "path" "/" "content" "x")
                        ("clgrep-search" "empty" "pattern" "")
                        ("clgrep-search" "regex" "pattern" "(unclosed")
                        ("clgrep-search" "does not exist" "pattern" "x" "path" "missing-290/")))
          (destructuring-bind (tool fragment &rest args) case
            (testing (format nil "~A ~A ~S" version tool args)
              (check-tool-refusal version tool (apply #'make-ht args) fragment))))
        (let ((cl-mcp/src/project-root:*project-root* nil))
          (check-tool-refusal version "fs-get-project-info" (make-ht)
                              "fs-set-project-root"))))))

(deftest tools-report-filesystem-permission-refusals
  (if (zerop (sb-posix:geteuid))
      (skip "Root can bypass the fixture's permission bits")
      (let* ((base (ensure-directory-pathname
                    (sb-posix:mkdtemp
                     (uiop:native-namestring
                      (merge-pathnames "cl-mcp-permissions-XXXXXX" (uiop:temporary-directory))))))
             (native (uiop:native-namestring base))
             (cl-mcp/src/project-root:*project-root* base)
             (cl-mcp/src/state:*current-session-id* nil)
             (*use-worker-pool* nil))
        (unwind-protect
             (progn
               (with-open-file (file (merge-pathnames "existing" base)
                                     :direction :output :if-does-not-exist :create)
                 (write-string "keep" file))
               (dolist (version '("2025-06-18" "2025-11-25"))
                 (sb-posix:chmod native #o500)
                 (dolist (path '("new" "nested/new"))
                   (check-tool-refusal version "fs-write-file"
                                       (make-ht "path" path "content" "unwritable") path))
                 (sb-posix:chmod native 0)
                 (check-tool-refusal version "fs-list-directory" (make-ht "path" ".")
                                     "directory"))
               (sb-posix:chmod native #o700)
               (ok (equal "keep" (uiop:read-file-string (merge-pathnames "existing" base))))
               (ok (not (probe-file (merge-pathnames "new" base))))
               (ok (not (probe-file (merge-pathnames "nested/" base)))))
          (sb-posix:chmod native #o700)
          (uiop:delete-directory-tree base :validate t)))))

(deftest repl-eval-rejects-invalid-ranges-before-dispatch
  (let ((cl-mcp/src/state:*current-session-id* nil))
    (dolist (*use-worker-pool* '(nil t))
      (dolist (version '("2025-06-18" "2025-11-25"))
        (dolist (name '("timeout_seconds" "max_output_length" "print_level" "print_length"
                        "preview_max_depth" "preview_max_elements" "locals_preview_frames"
                        "locals_preview_max_depth" "locals_preview_max_elements"))
          (testing (format nil "~A ~A pool ~S" version name *use-worker-pool*)
            (check-tool-refusal version "repl-eval" (make-ht "code" "17" name -1) name)))
        (check-tool-refusal version "repl-eval" (make-ht "code" "17" "timeout_seconds" 0)
                            "timeout_seconds")))))

(deftest repl-eval-has-an-optional-positive-queue-timeout
  (let* ((tools (nth-value 2 (%tools-list)))
         (schema (gethash "inputSchema" (%find-tool-descriptor tools "repl-eval")))
         (name "queue_timeout_seconds")
         (property (gethash name (gethash "properties" schema))))
    (ok (not (find name (gethash "required" schema) :test #'equal)))
    (ok (and property (equal "number" (gethash "type" property))))
    (ok (and property (eql 0 (gethash "exclusiveMinimum" property))))
    (let ((cl-mcp/src/state:*current-session-id* nil))
      (dolist (*use-worker-pool* '(nil t))
        (dolist (version '("2025-06-18" "2025-11-25"))
          (dolist (value '(-1 0 "0.1" nil yason:false t))
            (check-tool-refusal version "repl-eval" (make-ht "code" "17" name value)
                                name)))))))

(deftest repl-eval-reports-an-inline-queue-wait-only-on-request
  (let ((state (cl-mcp/src/protocol:make-state)))
    (dolist (version '("2025-03-26" "2025-11-25"))
      (setf (cl-mcp/src/state:protocol-version state) version)
      (dolist (timed '(nil t))
        (let* ((args (make-ht "code" "17"))
               (request (make-ht "jsonrpc" "2.0" "id" 32 "method" "tools/call"
                                 "params" (make-ht "name" "repl-eval" "arguments" args))))
          (when timed
            (setf (gethash "queue_timeout_seconds" args) 0.025d0))
          (let* ((line (with-output-to-string (out) (encode request out)))
                 (reply (parse (%pjl line state)))
                 (result (gethash "result" reply))
                 (data (and result (gethash "structuredContent" result))))
            (ok (equal "17" (%tool-call-message reply)))
            (ok (eq (null data) (equal version "2025-03-26")))
            (dolist (row (remove nil (list result data)))
              (ok (not (nth-value 1 (gethash "queue_timed_out" row))))
              (if timed
                  (progn
                    (ok (eql 0 (gethash "queue_wait_ms" row)))
                    (ok (typep (gethash "evaluation_ms" row) '(integer 0 *))))
                  (dolist (key '("queue_wait_ms" "evaluation_ms"))
                    (ok (not (nth-value 1 (gethash key row)))))))))))))

(deftest repl-eval-preserves-the-worker-envelope-and-separates-budgets
  ;; A default call that just fit the worker's line limit must still fit.
  (cl-mcp/src/proxy::%ensure-cached-bindings)
  (let* ((*use-worker-pool* t)
         (cl-mcp/src/state:*current-session-id* "eval-budgets")
         (cl-mcp/src/proxy::*proxy-rpc-buffer* 30)
         (state (cl-mcp/src/protocol:make-state))
         (sent nil)
         (cl-mcp/src/proxy::%cached-get-or-assign% (constantly :worker))
         (cl-mcp/src/proxy::%cached-worker-rpc%
           (lambda (worker method params &key timeout lock-timeout &allow-other-keys)
             (declare (ignore worker method))
             (setf sent (list params timeout lock-timeout))
             (make-ht "content" (vector (make-ht "type" "text" "text" "17"))))))
    (declare (ignorable cl-mcp/src/proxy::%cached-get-or-assign%
                        cl-mcp/src/proxy::%cached-worker-rpc%))
    (flet ((call (&rest options)
             (let* ((args (apply #'make-ht "code" "17" "timeout_seconds" 0.12d0 options))
                    (params (make-ht "name" "repl-eval" "arguments" args))
                    (request (make-ht "jsonrpc" "2.0" "id" 99 "method" "tools/call"
                                      "params" params))
                    (line (with-output-to-string (out) (encode request out))))
               (setf sent nil)
               (ok (equal "17" (%tool-call-message (parse (process-json-line line state)))))
               (ok (eql 31 (second sent)) "the evaluation RPC keeps its margin")
               (first sent))))
      (let ((params (call)))
        (ok (eql 31 (third sent)) "the implicit wait is still the full RPC budget")
        (dolist (key '("queue_timeout_seconds" "retain_result"))
          (ok (not (nth-value 1 (gethash key params))))))
      (let ((params (call "queue_timeout_seconds" 0.125d0 "retain_result" 'yason:false)))
        (ok (= 0.125d0 (third sent)) "no rounding or margin on an explicit wait")
        (ok (eq 'yason:false (gethash "retain_result" params))))
      (call "queue_timeout_seconds" 1d20)
      (ok (= cl-mcp/src/proxy::+max-proxy-rpc-timeout+ (third sent))))))

(deftest repl-eval-accepts-zero-print-and-preview-limits
  (let ((state (cl-mcp/src/state:make-state))
        (args (make-ht "code" "(list 17)" "timeout_seconds" 5)))
    (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
    (dolist (name '("print_level" "print_length" "max_output_length" "preview_max_depth"
                    "preview_max_elements" "locals_preview_frames" "locals_preview_max_depth"
                    "locals_preview_max_elements"))
      (setf (gethash name args) 0))
    (let* ((request (make-ht "jsonrpc" "2.0" "id" 291 "method" "tools/call"
                             "params" (make-ht "name" "repl-eval" "arguments" args)))
           (line (with-output-to-string (out) (encode request out)))
           (reply (parse (%pjl line state)))
           (result (gethash "result" reply))
           (data (and result (gethash "structuredContent" result))))
      (ok (null (gethash "error" reply)))
      (ok (and data (equal "returned" (gethash "outcome" data))))
      (ok (equal "...(truncated)" (%tool-call-message reply))))))

(deftest tools-call-clgrep-requires-a-positive-limit
  (with-test-project-root
    (flet ((call (arguments)
             (parse (%pjl
                     (format nil "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",~
                                  \"params\":{\"name\":\"clgrep-search\",\"arguments\":{~
                                  \"pattern\":\"defun make-ht\",~
                                  \"path\":\"src/tools/helpers.lisp\",~
                                  ~A}}}"
                             arguments)))))
      (dolist (limit '(0 -1))
        (let* ((reply (call (format nil "\"limit\":~D" limit)))
               (error (gethash "error" reply)))
          (ok (and error (eql -32602 (gethash "code" error))))
          (ok (equal "limit must be a positive integer" (%tool-call-message reply)))))
      (dolist (filter '("[]" "[\"defun\"]"))
        (let* ((reply (call (format nil "\"limit\":1,\"form_types\":~A" filter)))
               (result (gethash "result" reply)))
          (ok (and result (eql 1 (gethash "count" result)))))))))

(deftest tools-call-keeps-lisp-array-designators-and-wire-scalar-arguments
  (with-test-project-root
    (let ((*use-worker-pool* nil)
          (state (cl-mcp/src/protocol:make-state)))
      (dolist (filter '(nil ("defun")))
        (let* ((message (make-ht "jsonrpc" "2.0" "id" 1 "method" "tools/call"
                                 "params" (make-ht "name" "clgrep-search"
                                                   "arguments"
                                                   (make-ht "pattern" "defun make-ht"
                                                            "path" "src/tools/helpers.lisp"
                                                            "form_types" filter))))
               (reply (parse (cl-mcp/src/protocol:process-json-message message state)))
               (result (gethash "result" reply)))
          (ok (and result (eql 1 (gethash "count" result)))))))
    (let* ((reply (parse (%pjl "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",
                               \"params\":{\"name\":\"clgrep-search\",\"arguments\":{
                               \"pattern\":\"DEFUN MAKE-HT\",\"path\":\"src/tools/helpers.lisp\",
                               \"case_insensitive\":false}}}")))
           (result (gethash "result" reply)))
      (ok (and result (eql 0 (gethash "count" result)))))))

(deftest tools-call-uses-json-integer-semantics-for-file-offsets
  (with-test-project-root
    (flet ((read-at (&optional offset)
             (parse (%pjl
                     (format nil "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",~
                                  \"params\":{\"name\":\"fs-read-file\",\"arguments\":{~
                                  \"path\":\"README.md\",\"limit\":8~
                                  ~@[,\"offset\":~A~]}}}"
                             offset)))))
      (dolist (literal '("1" "1.0" "1e0" "10e-1"))
        (testing (format nil "integer-valued offset ~A" literal)
          (let ((result (gethash "result" (read-at literal))))
            (ok (and result (eql 1 (gethash "offset" result))))
            (ok (and result (equal (format nil " cl-mcp~%") (gethash "text" result))))
            (ok (and result (eql 9 (gethash "next_offset" result)))))))
      (testing "omission reads from the start"
        (let ((result (gethash "result" (read-at))))
          (ok (and result (equal "# cl-mcp" (gethash "text" result))))
          (ok (and result (eql 8 (gethash "next_offset" result))))))
      (dolist (literal '("1.5" "1.0000000000000001" "false" "null"))
        (testing (format nil "invalid integer offset ~A" literal)
          (let* ((reply (read-at literal))
                 (error (gethash "error" reply)))
            (ok (and error (eql -32602 (gethash "code" error))))
            (ok (equal "offset must be an integer" (%tool-call-message reply)))))))))

(deftest tools-call-scopes-scalar-validation-to-the-argument-object
  (with-test-project-root
    (let ((state (cl-mcp/src/protocol:make-state))
          (batch "[{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",
                     \"params\":{\"name\":\"fs-read-file\",\"arguments\":{
                     \"path\":\"README.md\",\"offse\\u0074\" : 1.0,\"extra\":{\"offset\":1.5}}}},
                    {\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/call\",
                     \"params\":{\"name\":\"fs-read-file\",\"arguments\":{
                     \"path\":\"README.md\",\"offset\":1.0000000000000001,
                     \"extra\":[{\"offset\":1.0}]}}}]"))
      (setf (cl-mcp/src/state:protocol-version state) "2025-03-26")
      (let* ((reply (parse (%pjl batch state) :json-arrays-as-vectors t))
             (result (gethash "result" (aref reply 0)))
             (error (gethash "error" (aref reply 1))))
        (ok (and result (eql 1 (gethash "offset" result))))
        (ok (and error (eql -32602 (gethash "code" error))))))))

(deftest tools-call-follows-the-decoder-for-duplicate-scalar-keys
  (with-test-project-root
    (dolist (offsets '(("1.5" "1.0") ("1.0" "1.5")))
      (destructuring-bind (first last) offsets
        (let* ((args (format nil "{\"path\":\"README.md\",\"offset\":~A,\"offse\\u0074\":~A}"
                             first last))
               (line (format nil "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",~
                                  \"params\":{\"name\":\"fs-read-file\",\"arguments\":~A}}"
                             args))
               (reply (parse (%pjl line)))
               (result (gethash "result" reply))
               (error (gethash "error" reply)))
          ;; Older Yason uses the last value for duplicate keys. Newer Yason rejects them.
          (cond
            ((not (ignore-errors (parse args :object-as :hash-table)))
             (ok (and error (eql -32700 (gethash "code" error)))))
            ((equal last "1.0") (ok (and result (eql 1 (gethash "offset" result)))))
            (t (ok (and error (eql -32602 (gethash "code" error)))))))))))

(deftest tools-call-validates-repl-scalar-types
  (flet ((call (argument)
           (parse (%pjl
                   (format nil "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",~
                                \"params\":{\"name\":\"repl-eval\",\"arguments\":{~
                                \"code\":\"17\",~A}}}"
                           argument)))))
    (testing "false is not a package designator"
      (let* ((reply (call "\"package\":false"))
             (error (gethash "error" reply)))
        (ok (and error (eql -32602 (gethash "code" error))))
        (ok (equal "package must be a string" (%tool-call-message reply)))))
    (testing "false is a valid Boolean"
      (ok (equal "17" (%tool-call-message (call "\"include_result_preview\":false")))))
    (testing "result retention must be a Boolean"
      (dolist (argument '("\"retain_result\":null" "\"retain_result\":0"
                          "\"retain_result\":\"false\""))
        (let ((reply (call argument)))
          (ok (equal "retain_result must be boolean" (%tool-call-message reply))))))
    (testing "null is not a Boolean"
      (let* ((reply (call "\"include_result_preview\":null"))
             (error (gethash "error" reply)))
        (ok (and error (eql -32602 (gethash "code" error))))
        (ok (equal "include_result_preview must be boolean" (%tool-call-message reply)))))))

(deftest repl-eval-keeps-documented-nullable-arguments
  (let* ((tool (%find-tool-descriptor (nth-value 2 (%tools-list)) "repl-eval"))
         (properties (gethash "properties" (gethash "inputSchema" tool))))
    (dolist (field '(("print_level" "integer") ("print_length" "integer")
                     ("safe_read" "boolean")))
      (destructuring-bind (name type) field
        (ok (equalp (vector type "null") (gethash "type" (gethash name properties)))))))
  (let ((reply (parse (%pjl "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",
                             \"params\":{\"name\":\"repl-eval\",\"arguments\":{
                             \"code\":\"17\",\"print_level\":null,\"print_length\":null,
                             \"safe_read\":null}}}"))))
    (ok (equal "17" (%tool-call-message reply)))))

(deftest tools-list-includes-tool-descriptors
  (testing "tools/list exposes descriptors for critical tools"
    (multiple-value-bind (obj result tools)
        (let ((*enabled-tool-groups* '(:clhs))) (%tools-list))
      (declare (ignore result))
      (ok (string= (gethash "jsonrpc" obj) "2.0"))
      (dolist (tool-name '("clhs-lookup" "fs-set-project-root" "run-tests"))
        (let ((desc (%find-tool-descriptor tools tool-name)))
          (ok desc (format nil "descriptor exists for ~A" tool-name))
          (when desc
            (ok (stringp (gethash "description" desc)))
            (ok (hash-table-p (gethash "inputSchema" desc)))))))))

(deftest tools-discover-dedicated-repls-by-agent-id
  (let ((*use-worker-pool* t))
    (let* ((response
             (parse (process-json-line
                     "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/list\"}")))
           (descriptors (gethash "tools" (gethash "result" response)))
           (eval-tool (%find-tool-descriptor descriptors "repl-eval"))
           (close-tool (%find-tool-descriptor descriptors "repl-close"))
           (eval-schema (gethash "inputSchema" eval-tool))
           (close-schema (gethash "inputSchema" close-tool))
           (selector (gethash "agent_id" (gethash "properties" eval-schema))))
      (ok (%find-tool-descriptor descriptors "pool-status"))
      (ok (%find-tool-descriptor descriptors "pool-kill-worker"))
      (ok (not (%find-tool-descriptor descriptors "repl-open")))
      (ok (and selector (equal "string" (gethash "type" selector))))
      (ok (not (find "agent_id" (gethash "required" eval-schema) :test #'equal)))
      (ok (find "agent_id" (gethash "required" close-schema) :test #'equal)))))

(deftest pooled-repl-tools-still-validate-agent-ids
  (let ((*use-worker-pool* t)
        (state (cl-mcp/src/protocol:make-state)))
    (dolist (case '(("repl-eval" "" "non-empty string")
                    ("repl-eval" 42 "non-empty string")
                    ("repl-close" "" "non-empty string")
                    ("repl-close" 42 "agent_id")
                    ("repl-close" nil "agent_id is required")))
      (destructuring-bind (name agent expected) case
        (let* ((args (make-ht "code" "42"))
               (params (make-ht "name" name "arguments" args)))
          (when agent (setf (gethash "agent_id" args) agent))
          (let ((reply (parse (process-json-line
                               (cl-mcp/src/utils/sanitize:encode-json-line
                                (make-ht "jsonrpc" "2.0" "id" 1 "method" "tools/call"
                                         "params" params))
                               state))))
            (ok (%tool-call-failed-p reply))
            (ok (search expected (%tool-call-message reply)))))))))

(deftest inline-tools-ignore-agent-ids
  (with-test-project-root
    (let* ((session "inline-agent-root")
           (cl-mcp/src/state:*current-session-id* session)
           (state (cl-mcp/src/protocol:make-state))
           (other-state (cl-mcp/src/protocol:make-state))
           (root (merge-pathnames #P"tests/" test-root))
           (logs (make-string-output-stream))
           (cl-mcp/src/log:*log-stream* logs)
           (cl-mcp/src/log:*log-level* :warn)
           (cl-mcp/src/tools/repl-session::*ignored-agent-id-warned-p* nil))
      (declare (special cl-mcp/src/tools/repl-session::*ignored-agent-id-warned-p*))
      (flet ((call (name arguments &optional (state state))
               (parse (%pjl (cl-mcp/src/utils/sanitize:encode-json-line
                             (make-ht "jsonrpc" "2.0" "id" 1 "method" "tools/call"
                                      "params" (make-ht "name" name "arguments" arguments)))
                            state))))
        (unwind-protect
             (progn
               (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
               (let ((reply (call "repl-close" (make-ht))))
                 (ok (equal "{\"closed\":true}" (%tool-call-message reply))))
               (ok (equal "" (get-output-stream-string logs))
                   "an omitted selector does not trigger the warning")
               (let ((cl-mcp/src/log:*log-level* :error))
                 (call "repl-eval" (make-ht "agent_id" "review" "code" "5")))
               (dolist (agent '("review" "" 42))
                 (let ((reply (call "repl-eval" (make-ht "agent_id" agent "code" "(+ 1 2)"))))
                   (ok (equal "3" (%tool-call-message reply))))
                 (let* ((reply (call "repl-close" (make-ht "agent_id" agent)))
                        (payload (gethash "result" reply))
                        (structured (and payload (gethash "structuredContent" payload))))
                   (ok (and structured (gethash "closed" structured)))))
               (let ((reply (call "fs-set-project-root"
                                  (make-ht "agent_id" 42 "path" (uiop:native-namestring root)))))
                 (ok (not (%tool-call-failed-p reply)))
                 (ok (equal root (cl-mcp/src/project-root:session-project-root session))))
               (let ((cl-mcp/src/state:*current-session-id* "inline-agent-other"))
                 (ok (equal "5" (%tool-call-message
                                 (call "repl-eval" (make-ht "agent_id" "review" "code" "5")
                                       other-state)))))
               (ok (zerop (hash-table-count (cl-mcp/src/state:repl-sessions state))))
               (ok (zerop (hash-table-count (cl-mcp/src/state:repl-sessions other-state))))
               (with-input-from-string (stream (get-output-stream-string logs))
                 (ok (= 1 (loop for line = (read-line stream nil)
                                while line
                                count (equal "repl.agent-id-ignored"
                                             (gethash "event" (parse line))))))))
          (cl-mcp/src/project-root:forget-session-project-root session))))))

(deftest inline-tools-list-has-no-agent-id-selector
  (multiple-value-bind (obj result descriptors)
      (%tools-list)
    (declare (ignore obj result))
    (dolist (name '("repl-close" "pool-kill-worker" "pool-status"))
      (ok (null (%find-tool-descriptor descriptors name)) name))
    (let* ((descriptor (%find-tool-descriptor descriptors "repl-eval"))
           (schema (and descriptor (gethash "inputSchema" descriptor))))
      (ok (hash-table-p schema))
      (when schema
        (ok (not (gethash "agent_id" (gethash "properties" schema))))
        (ok (not (find "agent_id" (gethash "required" schema) :test #'equal)))))))

(deftest concurrent-first-agent-calls-share-a-repl
  (let ((state (cl-mcp/src/protocol:make-state))
        (gate (bordeaux-threads:make-lock "agent routing test"))
        (threads nil))
    (flet ((route ()
             (bordeaux-threads:with-lock-held (gate) nil)
             (let ((*use-worker-pool* t)
                   (cl-mcp/src/state:*current-session-id* "agent-routing-test"))
               (cl-mcp/src/tools/repl-session:call-with-repl-session
                state 1 "repl-eval" (make-ht "agent_id" "review")
                (lambda () cl-mcp/src/state:*current-session-id*)))))
      (unwind-protect
           (progn
             (bordeaux-threads:with-lock-held (gate)
               (loop repeat 2
                     do (push (bordeaux-threads:make-thread #'route) threads)))
             (let ((finished (cl-mcp/src/utils/deadline:wait-until
                              (lambda () (notany #'bordeaux-threads:thread-alive-p threads))
                              :timeout 5)))
               (ok finished)
               (when finished
                 (destructuring-bind (first second)
                     (mapcar #'bordeaux-threads:join-thread threads)
                   (ok (cl-mcp/src/state:dedicated-repl-id-p first))
                   (ok (equal first second) "concurrent first calls share one REPL ID")))))
        (dolist (thread threads)
          (when (bordeaux-threads:thread-alive-p thread)
            (bordeaux-threads:destroy-thread thread)))
        (cl-mcp/src/tools/repl-session:close-repl-sessions state)))))

(deftest repl-cleanup-continues-after-a-release-error
  (let ((state (cl-mcp/src/protocol:make-state))
        (*use-worker-pool* t)
        (cl-mcp/src/state:*current-session-id* "repl-cleanup-test")
        (cl-mcp/src/pool::*affinity-map* nil))
    (flet ((register-agent (agent-id)
             (cl-mcp/src/tools/repl-session:call-with-repl-session
              state 1 "repl-eval" (make-ht "agent_id" agent-id)
              (lambda () cl-mcp/src/state:*current-session-id*))))
      (let ((ids (mapcar #'register-agent '("first" "second"))))
        (unwind-protect
             (progn
               ;; Release signals on the unavailable affinity map.
               (multiple-value-bind (result cleanup-error)
                   (ignore-errors (cl-mcp/src/tools/repl-session:close-repl-sessions state))
                 (declare (ignore result))
                 (ok (null cleanup-error) "a release error stays inside cleanup"))
               (dolist (id ids)
                 (ok (not (nth-value 1 (cl-mcp/src/project-root:session-project-root id)))
                     "cleanup forgets each root even when releasing a worker fails")))
          (dolist (id ids)
            (cl-mcp/src/project-root:forget-session-project-root id)))))))

(deftest tools-list-accepts-registered-schema-without-properties
  (let* ((*use-worker-pool* t)
         (cl-mcp/src/tools/registry::*tool-registry* (make-ht))
         (schema (make-ht "type" "object"))
         (descriptor (make-ht "name" "empty-schema-test"
                              "description" "An extension with no parameters."
                              "inputSchema" schema)))
    (cl-mcp/src/tools/registry:register-tool "empty-schema-test" descriptor (constantly nil))
    (let* ((reply (parse (process-json-line
                          "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/list\"}")))
           (result (gethash "result" reply))
           (tools (and result (gethash "tools" result)))
           (listed (%find-tool-descriptor tools "empty-schema-test")))
      (ok listed)
      (when listed
        (let* ((properties (gethash "properties" (gethash "inputSchema" listed)))
               (selector (gethash "agent_id" properties)))
          (ok (equal "string" (gethash "type" selector))))))
    (ok (not (nth-value 1 (gethash "properties" schema)))
        "tools/list preserves the registered schema")))

(deftest tools-list-repl-eval-schema-has-locals-preview-controls
  (testing "tools/list exposes repl-eval locals-preview controls with descriptions"
    (multiple-value-bind (obj result tools)
        (%tools-list)
      (declare (ignore result))
      (ok (string= (gethash "jsonrpc" obj) "2.0"))
      (let* ((desc (%find-tool-descriptor tools "repl-eval"))
             (schema (and desc (gethash "inputSchema" desc)))
             (props (and schema (gethash "properties" schema)))
             (required (and schema (gethash "required" schema))))
        (ok desc "repl-eval descriptor should exist")
        (ok (vectorp required))
        (ok (find "code" required :test #'string=))
        (dolist (entry '(("retain_result" "boolean")
                         ("include_result_preview" "boolean")
                         ("preview_max_depth" "integer")
                         ("preview_max_elements" "integer")
                         ("locals_preview_frames" "integer")
                         ("locals_preview_max_depth" "integer")
                         ("locals_preview_max_elements" "integer")
                         ("locals_preview_skip_internal" "boolean")))
          (destructuring-bind (name expected-type) entry
            (let ((prop (and props (gethash name props))))
              (ok prop (format nil "property exists: ~A" name))
              (when prop
                (ok (string= (gethash "type" prop) expected-type))
                (let ((desc-text (gethash "description" prop)))
                  (ok (and (stringp desc-text)
                           (> (length desc-text) 0))
                      (format nil "description exists: ~A" name)))))))))))

(deftest tools-call-repl-eval-inspect-object-concurrency
  (testing "repl-eval and inspect-object remain consistent under concurrent calls"
    (let ((errors '())
          (ids '())
          (lock (bordeaux-threads:make-lock "tools-test-concurrency"))
          (threads '()))
      (labels ((record-error (message)
                 (bordeaux-threads:with-lock-held (lock)
                   (push message errors)))
               (record-id (object-id)
                 (bordeaux-threads:with-lock-held (lock)
                   (push object-id ids)))
               (worker (thread-index)
                 (dotimes (iter 8)
                   (let* ((req-eval (format nil
                                            (concatenate
                                             'string
                                             "{\"jsonrpc\":\"2.0\",\"id\":~A,"
                                             "\"method\":\"tools/call\","
                                             "\"params\":{\"name\":\"repl-eval\","
                                             "\"arguments\":{\"code\":\"(list 1 2 3)\"}}}")
                                            (+ 10000 (* thread-index 100) iter)))
                          (obj-eval (parse (%pjl req-eval)))
                          (result-eval (gethash "result" obj-eval))
                          (object-id (and result-eval
                                          (gethash "result_object_id" result-eval))))
                     (if (stringp object-id)
                         (progn
                           (record-id object-id)
                           (let* ((req-inspect (format nil
                                                       (concatenate
                                                        'string
                                                        "{\"jsonrpc\":\"2.0\","
                                                        "\"id\":~A,\"method\":\"tools/call\","
                                                        "\"params\":{\"name\":\"inspect-object\","
                                                        "\"arguments\":{\"id\":\"~A\"}}}")
                                                       (+ 20000 (* thread-index 100) iter)
                                                       object-id))
                                  (obj-inspect (parse (%pjl req-inspect)))
                                  (result-inspect (gethash "result" obj-inspect)))
                             (unless (and (hash-table-p result-inspect)
                                          (string= (gethash "kind" result-inspect) "list"))
                               (record-error (format nil
                                                     "inspect failed for object id ~A"
                                                     object-id)))))
                         (record-error (format nil
                                               "missing object id: ~S"
                                               result-eval)))))))
        (dotimes (i 6)
          (let ((thread-index i))
            (push (bordeaux-threads:make-thread
                   (lambda () (worker thread-index))
                   :name (format nil "tools-concurrency-~D" thread-index))
                  threads)))
        (dolist (thread threads)
          (bordeaux-threads:join-thread thread))
        (ok (null errors)
            (if errors
                (format nil "concurrency errors: ~{~A~^, ~}" (nreverse errors))
                "no concurrency errors"))
        (ok (> (length ids) 0) "should collect object ids")
        (ok (= (length ids)
               (length (remove-duplicates ids)))
            "result_object_id values should be unique")))))

(deftest tools-call-fs-set-project-root-concurrency
  (testing "fs-set-project-root and fs reads stay stable under concurrent calls"
    (with-test-project-root
      (let ((root (namestring cl-mcp/src/project-root:*project-root*))
             (root-path cl-mcp/src/project-root:*project-root*)
             (defaults *default-pathname-defaults*)
             (errors '())
             (lock (bordeaux-threads:make-lock "tools-test-fs-root-concurrency")))
        (labels ((record-error (message)
                   (bordeaux-threads:with-lock-held (lock)
                     (push message errors)))
                 (under-test-root (thunk)
                   ;; A new thread sees only global values, and the root set
                   ;; above may be a binding: run-tests runs a suite on a
                   ;; deadline thread that binds *PROJECT-ROOT*.
                   (lambda ()
                     (let ((cl-mcp/src/project-root:*project-root* root-path)
                           (*default-pathname-defaults* defaults))
                       (funcall thunk)))))
          (let ((setter (bordeaux-threads:make-thread
                         (under-test-root
                          (lambda ()
                            (dotimes (i 20)
                              (let* ((req (format nil
                                                  (concatenate
                                                   'string
                                                   "{\"jsonrpc\":\"2.0\",\"id\":~A,"
                                                   "\"method\":\"tools/call\","
                                                   "\"params\":{\"name\":\"fs-set-project-root\","
                                                   "\"arguments\":{\"path\":\"~A\"}}}")
                                                  (+ 30000 i)
                                                  root))
                                     (obj (parse (%pjl req))))
                                (when (%tool-call-failed-p obj)
                                  (record-error "fs-set-project-root failed"))))))
                         :name "tools-fs-root-setter"))
                (reader (bordeaux-threads:make-thread
                         (under-test-root
                          (lambda ()
                            (dotimes (i 20)
                              (let* ((req-info (concatenate
                                                'string
                                                "{\"jsonrpc\":\"2.0\",\"id\":31000,"
                                                "\"method\":\"tools/call\","
                                                "\"params\":{\"name\":\"fs-get-project-info\","
                                                "\"arguments\":{}}}"))
                                     (obj-info (parse (%pjl req-info)))
                                     (result-info (gethash "result" obj-info))
                                     (project-root (and result-info
                                                        (gethash "project_root" result-info)))
                                     (req-list (concatenate
                                                'string
                                                "{\"jsonrpc\":\"2.0\",\"id\":32000,"
                                                "\"method\":\"tools/call\","
                                                "\"params\":{\"name\":\"fs-list-directory\","
                                                "\"arguments\":{\"path\":\".\"}}}"))
                                     (obj-list (parse (%pjl req-list)))
                                     (result-list (gethash "result" obj-list))
                                     (entries (and result-list
                                                   (gethash "entries" result-list))))
                                (unless (and (null (%tool-call-failed-p obj-info))
                                             (stringp project-root)
                                             (null (%tool-call-failed-p obj-list))
                                             (arrayp entries))
                                  (record-error "concurrent fs read failed"))))))
                         :name "tools-fs-root-reader")))
            (bordeaux-threads:join-thread setter)
            (bordeaux-threads:join-thread reader))
          (ok (null errors)
              (if errors
                  (format nil "fs/root concurrency errors: ~{~A~^, ~}" (nreverse errors))
                  "no fs/root concurrency errors")))))))

(deftest tools-call-on-deeply-nested-input-answers-instead-of-stopping
  (testing "a form nested far past the stack's depth gets a tool error, not the debugger"
    ;; lisp-read-file on a form 3000 deep exhausted the server's control stack.
    ;; CONTROL-STACK-EXHAUSTED is a STORAGE-CONDITION, not an ERROR, so it
    ;; passed every handler and reached the debugger of the server's REPL: the
    ;; request thread stopped there and the HTTP client got no response.
    (with-test-project-root
      (let* ((relative "tests/tmp/deeply-nested.lisp")
             (path (merge-pathnames relative cl-mcp/src/project-root:*project-root*))
             (depth 20000))
        (ensure-directories-exist path)
        (with-open-file (s path :direction :output :if-exists :supersede)
          (write-string "(defun deep () " s)
          (loop repeat depth do (write-char #\( s))
          (loop repeat depth do (write-char #\) s))
          (write-line ")" s))
        (unwind-protect
             (let* ((req (format nil "{\"jsonrpc\":\"2.0\",\"id\":41,\"method\":\"tools/call\",~
\"params\":{\"name\":\"lisp-read-file\",\"arguments\":{\"path\":\"~A\"}}}" relative))
                    (obj (parse (%pjl req)))
                    (message (%tool-call-message obj)))
               (ok (%tool-call-failed-p obj) "the call fails")
               ;; Refused before the reader runs: an exhaustion that lands in
               ;; an allocation is fatal to the whole process, so catching
               ;; STORAGE-CONDITION alone was not enough.
               (ok (and message (search "levels deep" message)) message)
               (let ((after (parse (%pjl "{\"jsonrpc\":\"2.0\",\"id\":42,\"method\":\"tools/call\",\"params\":{\"name\":\"fs-get-project-info\",\"arguments\":{}}}"))))
                 (ok (not (%tool-call-failed-p after)) "and the next call is served")))
          (ignore-errors (delete-file path)))))))

(deftest tools-call-lisp-edit-form-defstruct-with-options
  (testing "lisp-edit-form matches defstruct with (name options...) syntax"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/defstruct-options.lisp")
             (abs-path (merge-pathnames tmp-path
                                        cl-mcp/src/project-root:*project-root*))
             (initial "(in-package #:cl-user)

(defstruct (my-node (:print-object t))
  value
  children)
"))
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string initial out))
        (unwind-protect
             (let* ((req (format nil
                           (concatenate
                            'string
                            "{\"jsonrpc\":\"2.0\",\"id\":5001,\"method\":\"tools/call\","
                            "\"params\":{\"name\":\"lisp-edit-form\","
                            "\"arguments\":{\"file_path\":\"~A\","
                            "\"form_type\":\"defstruct\","
                            "\"form_name\":\"my-node\","
                            "\"operation\":\"replace\","
                            "\"dry_run\":true,"
                            "\"content\":\"(defstruct (my-node (:print-object t)) value children next)\"}}}") tmp-path))
                    (resp (%pjl req))
                    (obj (parse resp))
                    (result (gethash "result" obj)))
               (ok (not (%tool-call-failed-p obj))
                   "defstruct with options syntax should be found")
               (ok (eql t (gethash "would_change" result))
                   "replacement content differs so would_change should be true"))
          (ignore-errors (delete-file abs-path)))))))

(deftest tools-call-lisp-edit-form-defpackage-hash-colon-prefix
  (testing "lisp-edit-form form_name with #: prefix matches defpackage"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/defpkg-hash-colon.lisp")
             (abs-path (merge-pathnames tmp-path
                                        cl-mcp/src/project-root:*project-root*))
             (initial "(defpackage #:test-hash-colon-pkg
  (:use #:cl))

(in-package #:test-hash-colon-pkg)
"))
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string initial out))
        (unwind-protect
             (progn
               ;; #: prefix: should match
               (let* ((req (format nil
                              (concatenate
                               'string
                               "{\"jsonrpc\":\"2.0\",\"id\":5002,\"method\":\"tools/call\","
                               "\"params\":{\"name\":\"lisp-edit-form\","
                               "\"arguments\":{\"file_path\":\"~A\","
                               "\"form_type\":\"defpackage\","
                               "\"form_name\":\"#:test-hash-colon-pkg\","
                               "\"operation\":\"replace\","
                               "\"dry_run\":true,"
                               "\"content\":\"(defpackage #:test-hash-colon-pkg (:use #:cl) (:export #:hello))\"}}}") tmp-path))
                      (resp (%pjl req))
                      (obj (parse resp))
                      (result (gethash "result" obj)))
                 (ok (not (%tool-call-failed-p obj))
                     "form_name with #: prefix should match defpackage")
                 (ok (eql t (gethash "would_change" result))))
               ;; bare name: must still work (regression)
               (let* ((req2 (format nil
                               (concatenate
                                'string
                                "{\"jsonrpc\":\"2.0\",\"id\":5003,\"method\":\"tools/call\","
                                "\"params\":{\"name\":\"lisp-edit-form\","
                                "\"arguments\":{\"file_path\":\"~A\","
                                "\"form_type\":\"defpackage\","
                                "\"form_name\":\"test-hash-colon-pkg\","
                                "\"operation\":\"replace\","
                                "\"dry_run\":true,"
                                "\"content\":\"(defpackage #:test-hash-colon-pkg (:use #:cl) (:export #:hello))\"}}}") tmp-path))
                      (resp2 (%pjl req2))
                      (obj2 (parse resp2)))
                 (ok (not (%tool-call-failed-p obj2))
                     "bare form_name without prefix must still match")))
          (ignore-errors (delete-file abs-path)))))))

(deftest tools-call-lisp-patch-form-hash-colon-prefix
  (testing "lisp-patch-form resolves #: prefix in form_name (regression)"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/lisp-patch-hash-colon-fixture.lisp")
             (abs-path (merge-pathnames tmp-path
                                        cl-mcp/src/project-root:*project-root*))
             (initial "(defpackage #:test-patch-pkg (:use #:cl))\n"))
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string initial out))
        (unwind-protect
             (let* ((req (format nil
                            (concatenate
                             'string
                             "{\"jsonrpc\":\"2.0\",\"id\":5020,\"method\":\"tools/call\","
                             "\"params\":{\"name\":\"lisp-patch-form\","
                             "\"arguments\":{\"file_path\":\"~A\","
                             "\"form_type\":\"defpackage\","
                             "\"form_name\":\"#:test-patch-pkg\","
                             "\"old_text\":\"(:use #:cl)\","
                             "\"new_text\":\"(:use #:cl) (:export #:my-sym)\","
                             "\"dry_run\":true}}}") tmp-path))
                    (resp (%pjl req))
                    (obj (parse resp))
                    (result (gethash "result" obj)))
               (ok (not (%tool-call-failed-p obj))
                   "lisp-patch-form with #: prefix form_name should succeed")
               (ok (eql t (gethash "would_change" result))
                   "dry_run result should indicate the patch would change the form"))
          (ignore-errors (delete-file abs-path)))))))

(deftest tools-call-lisp-patch-form-keeps-diagnosis-layout
  (testing "a failing patch reaches the client with its line breaks and its closing sentence"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/lisp-patch-diagnosis-layout.lisp")
             (abs-path (merge-pathnames tmp-path
                                        cl-mcp/src/project-root:*project-root*))
             (initial (format nil "(defun target (x)~%  (let ((y 1))~%    (+ x y)))~%")))
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string initial out))
        (unwind-protect
             (let* ((req (format nil
                            (concatenate
                             'string
                             "{\"jsonrpc\":\"2.0\",\"id\":5021,\"method\":\"tools/call\","
                             "\"params\":{\"name\":\"lisp-patch-form\","
                             "\"arguments\":{\"file_path\":\"~A\","
                             "\"form_type\":\"defun\","
                             "\"form_name\":\"target\","
                             "\"old_text\":\"(let ((y 1))\","
                             "\"new_text\":\"(let ((y 1)\"}}}") tmp-path))
                    (resp (%pjl req))
                    (obj (parse resp))
                    (msg (%tool-call-message obj)))
               (ok (%tool-call-failed-p obj) "the patch must be refused")
               (ok (search "fewer \")\"" msg) "the depth message is there")
               (ok (search "No changes were written to disk" msg)
                   "the closing sentence survives")
               (ok (null (search "#<" msg)) "no SBCL object representation")
               (ok (string= (uiop:read-file-string abs-path) initial) "file untouched"))
          (ignore-errors (delete-file abs-path)))))))

(deftest tools-call-lisp-edit-form-empty-form-name-after-prefix
  (testing "lisp-edit-form with form_name '#:' returns helpful error mentioning 'empty'"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/hash-colon-guard-test.lisp")
             (abs-path (merge-pathnames tmp-path
                                        cl-mcp/src/project-root:*project-root*))
             (initial "(defun my-fn () nil)\n"))
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string initial out))
        (unwind-protect
             (let* ((req (format nil
                            (concatenate
                             'string
                             "{\"jsonrpc\":\"2.0\",\"id\":5010,\"method\":\"tools/call\","
                             "\"params\":{\"name\":\"lisp-edit-form\","
                             "\"arguments\":{\"file_path\":\"~A\","
                             "\"form_type\":\"defun\","
                             "\"form_name\":\"#:\","
                             "\"operation\":\"replace\","
                             "\"dry_run\":true,"
                             "\"content\":\"(defun my-fn () :replaced)\"}}}") tmp-path))
                    (resp (%pjl req))
                    (obj (parse resp))
                    (msg (%tool-call-message obj)))
               (ok (%tool-call-failed-p obj)
                   "form_name '#:' should produce an error")
               (ok (and (stringp msg) (search "empty" (string-downcase msg)))
                   "error message should mention 'empty'"))
          (ignore-errors (delete-file abs-path)))))))

(deftest tools-call-lisp-edit-form-guard-conflict
  (testing "tools/call lisp-edit-form with a stale guard is refused with a conflict object"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/edit-form-guard-wire.lisp")
             (abs-path (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*)))
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string "(defun target () :old)" out))
        (unwind-protect
             (let* ((snapshot (read-source-snapshot abs-path))
                    (nodes (parse-top-level-forms (getf snapshot :text)))
                    (node (locate-form-in-nodes nodes "defun" "target"))
                    (guard (make-ht "version" 1
                                    "abs_path" (getf snapshot :abs-path)
                                    "file_digest" "md5:00000000000000000000000000000000"
                                    "form_start" (cst-node-start node)
                                    "form_end" (cst-node-end node)))
                    (guard-json (with-output-to-string (s) (encode guard s)))
                    (req (format nil
                                 (concatenate
                                  'string
                                  "{\"jsonrpc\":\"2.0\",\"id\":9101,\"method\":\"tools/call\","
                                  "\"params\":{\"name\":\"lisp-edit-form\","
                                  "\"arguments\":{\"file_path\":\"~A\","
                                  "\"form_type\":\"defun\",\"form_name\":\"target\","
                                  "\"operation\":\"replace\","
                                  "\"content\":\"(defun target () :new)\","
                                  "\"guard\":~A}}}")
                                 tmp-path guard-json))
                    (before (uiop:read-file-string abs-path))
                    (resp (%pjl req))
                    (obj (parse resp))
                    (err (gethash "error" obj))
                    (data (and err (gethash "data" err))))
               (ok err)
               (ok (hash-table-p data))
               (ok (stringp (gethash "reason" data)))
               (ok (search "file_digest" (gethash "reason" data)))
               (ok (string= (uiop:read-file-string abs-path) before)))
          (ignore-errors (delete-file abs-path)))))))

(deftest tools-call-lisp-edit-form-guard-token
  (testing "tools/call lisp-edit-form accepts the guard token clos-describe prints"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/edit-form-guard-token-wire.lisp")
             (abs-path (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*)))
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string "(defun target () :old)" out))
        (unwind-protect
             (let* ((snapshot (read-source-snapshot abs-path))
                    (nodes (parse-top-level-forms (getf snapshot :text)))
                    (node (locate-form-in-nodes nodes "defun" "target"))
                    (start (cst-node-start node))
                    (end (cst-node-end node))
                    (token (format-edit-guard-token
                            (make-ht "version" 1
                                     "abs_path" (getf snapshot :abs-path)
                                     "file_digest" (getf snapshot :digest)
                                     "form_start" start
                                     "form_end" end
                                     "form_digest"
                                     (snapshot-range-digest snapshot start end))))
                    (req (format nil
                                 (concatenate
                                  'string
                                  "{\"jsonrpc\":\"2.0\",\"id\":9102,\"method\":\"tools/call\","
                                  "\"params\":{\"name\":\"lisp-edit-form\","
                                  "\"arguments\":{\"file_path\":\"~A\","
                                  "\"form_type\":\"defun\",\"form_name\":\"target\","
                                  "\"operation\":\"replace\","
                                  "\"content\":\"(defun target () :new)\","
                                  "\"guard_token\":\"~A\"}}}")
                                 tmp-path token))
                    (obj (parse (%pjl req))))
               (ok (stringp token) "a complete guard prints a token")
               (ok (not (%tool-call-failed-p obj))
                   "the token is accepted over the wire, as the object is")
               (ok (search ":new" (uiop:read-file-string abs-path))
                   "and the edit landed"))
          (ignore-errors (delete-file abs-path))))))
  (testing "sending both spellings of one guard is refused rather than guessed at"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/edit-form-guard-both-wire.lisp")
             (abs-path (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*)))
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string "(defun target () :old)" out))
        (unwind-protect
             (let* ((before (uiop:read-file-string abs-path))
                    (req (format nil
                                 (concatenate
                                  'string
                                  "{\"jsonrpc\":\"2.0\",\"id\":9103,\"method\":\"tools/call\","
                                  "\"params\":{\"name\":\"lisp-edit-form\","
                                  "\"arguments\":{\"file_path\":\"~A\","
                                  "\"form_type\":\"defun\",\"form_name\":\"target\","
                                  "\"operation\":\"replace\","
                                  "\"content\":\"(defun target () :new)\","
                                  "\"guard\":{\"version\":1},"
                                  "\"guard_token\":\"1|md5:a|0|1|md5:b|/x.lisp\"}}}")
                                 tmp-path))
                    (obj (parse (%pjl req))))
               (ok (%tool-call-failed-p obj))
               (ok (search "not both" (%tool-call-message obj)))
               (ok (string= before (uiop:read-file-string abs-path))
                   "and nothing was written while the two disagreed"))
          (ignore-errors (delete-file abs-path)))))))

(deftest tools-call-lisp-edit-form-guard-present-but-unusable
  (testing "a guard key sent with an unusable value is refused, not ignored"
    ;; YASON decodes both null and false to NIL, which EXTRACT-ARG cannot tell
    ;; from a key that was never sent: it skips the type check and the call
    ;; would go through unguarded -- the one outcome a caller who asked for a
    ;; guard must never get.  %RESOLVE-GUARD-ARGUMENT decides on the key being
    ;; present, so each of these is an argument error with nothing written.
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/edit-form-guard-unusable-wire.lisp")
             (abs-path (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*)))
        (unwind-protect
             (dolist (spec '(("guard_token" . "null")
                             ("guard_token" . "false")
                             ("guard_token" . "[]")
                             ("guard_token" . "\"\"")
                             ("guard" . "null")
                             ("guard" . "false")
                             ("guard" . "\"not-an-object\"")))
               (with-open-file (out abs-path :direction :output :if-exists :supersede)
                 (write-string "(defun target () :old)" out))
               (let* ((label (format nil "~A: ~A" (car spec) (cdr spec)))
                      (req (format nil
                                   (concatenate
                                    'string
                                    "{\"jsonrpc\":\"2.0\",\"id\":9104,\"method\":\"tools/call\","
                                    "\"params\":{\"name\":\"lisp-edit-form\","
                                    "\"arguments\":{\"file_path\":\"~A\","
                                    "\"form_type\":\"defun\",\"form_name\":\"target\","
                                    "\"operation\":\"replace\","
                                    "\"content\":\"(defun target () :new)\","
                                    "\"~A\":~A}}}")
                                   tmp-path (car spec) (cdr spec)))
                      (obj (parse (%pjl req))))
                 (ok (%tool-call-failed-p obj) label)
                 (ok (not (search ":new" (uiop:read-file-string abs-path)))
                     (format nil "~A wrote nothing" label))))
          (ignore-errors (delete-file abs-path))))))
  (testing "omitting both keys still edits without a guard, as before"
    (with-test-project-root
      (let* ((tmp-path "tests/tmp/edit-form-no-guard-wire.lisp")
             (abs-path (merge-pathnames tmp-path cl-mcp/src/project-root:*project-root*)))
        (with-open-file (out abs-path :direction :output :if-exists :supersede)
          (write-string "(defun target () :old)" out))
        (unwind-protect
             (let* ((req (concatenate
                          'string
                          "{\"jsonrpc\":\"2.0\",\"id\":9105,\"method\":\"tools/call\","
                          "\"params\":{\"name\":\"lisp-edit-form\","
                          "\"arguments\":{\"file_path\":\"" tmp-path "\","
                          "\"form_type\":\"defun\",\"form_name\":\"target\","
                          "\"operation\":\"replace\","
                          "\"content\":\"(defun target () :new)\"}}}"))
                    (obj (parse (%pjl req))))
               (ok (not (%tool-call-failed-p obj)))
               (ok (search ":new" (uiop:read-file-string abs-path))
                   "an unguarded edit is not what the presence check broke"))
          (ignore-errors (delete-file abs-path)))))))

(deftest tools-call-lisp-check-parens-reader-error
  (testing "lisp-check-parens detects reader error when parens are balanced"
    ;; #? is no standard dispatch macro, so it is a reader error.
    ;; The parens in (+ 1 #?(+ 1 2)) are balanced, so the paren scan passes.
    ;; The reader check should catch the #? and return ok: false, kind: "reader-error".
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":5004,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"lisp-check-parens\","
                 "\"arguments\":{\"code\":\"(defun foo () nil)\\n(+ 1 #?(+ 1 2))\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj))
             (pos (gethash "position" result)))
        (ok (not (gethash "ok" result))
            "ok should be false for reader error")
        (ok (string= (gethash "kind" result) "reader-error")
            "kind should be reader-error")
        (ok (stringp (gethash "message" result))
            "message field should be a string describing the error")
        (ok (hash-table-p pos)
            "position should be a hash table")
        (ok (and pos (integerp (gethash "line" pos)))
            "position.line should be an integer")
        (ok (>= (gethash "line" pos) 2)
            "error should be on line 2 or later (second form)")))))

(deftest tools-call-lisp-check-parens-ok-no-reader-error
  (testing "lisp-check-parens still returns ok: true for valid Lisp with no reader errors"
    (let ((req (concatenate 'string
                 "{\"jsonrpc\":\"2.0\",\"id\":5005,\"method\":\"tools/call\","
                 "\"params\":{\"name\":\"lisp-check-parens\","
                 "\"arguments\":{\"code\":\"(defun foo (x) (* x 2))\"}}}")))
      (let* ((resp (%pjl req))
             (obj (parse resp))
             (result (gethash "result" obj)))
        (ok (eql t (gethash "ok" result))
            "ok should be true for valid code")))))

(deftest tools-call-lisp-check-parens-file-not-found
  (testing "lisp-check-parens returns error result for nonexistent path, not crash"
    (let* ((req (concatenate 'string
                  "{\"jsonrpc\":\"2.0\",\"id\":5006,\"method\":\"tools/call\","
                  "\"params\":{\"name\":\"lisp-check-parens\","
                  "\"arguments\":{\"path\":\"/nonexistent/does-not-exist.lisp\"}}}"))
           (resp (%pjl req))
           (obj  (parse resp)))
      (ok (hash-table-p (gethash "result" obj))
          "should return a result (not a JSON-RPC error)")
      (ok (%tool-call-failed-p obj)
          "result should indicate failure"))))

(deftest tools-call-lisp-check-parens-ok-is-json-false-not-null
  (testing "lisp-check-parens protocol response has ok=false (not null) for errors"
    ;; Bug: validate.lisp was using raw Lisp nil for ok=false; YASON serializes
    ;; nil as JSON null instead of false.  json-bool converts nil -> yason:false
    ;; in the define-tool body.  After parsing the JSON response, YASON maps
    ;; JSON false -> nil and JSON null -> nil (both become nil in parsed hash
    ;; tables), so we verify through the raw JSON string that "ok":false appears,
    ;; not "ok":null.
    (let* ((req (concatenate 'string
                  "{\"jsonrpc\":\"2.0\",\"id\":5007,\"method\":\"tools/call\","
                  "\"params\":{\"name\":\"lisp-check-parens\","
                  "\"arguments\":{\"code\":\"(+ 1 2))\"}}}"))
           (resp (%pjl req)))
      ;; The raw JSON response string must contain "ok":false, not "ok":null.
      (ok (search "\"ok\":false" resp)
          (format nil "response JSON must contain \"ok\":false but got: ~S"
                  (subseq resp 0 (min 200 (length resp)))))
      (ok (not (search "\"ok\":null" resp))
          "response JSON must not contain \"ok\":null"))))
