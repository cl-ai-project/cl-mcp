;;;; tests/logging-test.lisp

(defpackage #:cl-mcp/tests/logging-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/protocol #:process-json-line)
  (:import-from #:cl-mcp/src/log
                #:*log-level* #:*log-stream* #:*log-context*
                #:*log-file-stream* #:should-log-p #:log-event
                #:setup-log-file)
  (:import-from #:cl-mcp/src/worker-client)
  (:import-from #:bordeaux-threads))

(in-package #:cl-mcp/tests/logging-test)

(deftest loading-cl-mcp-preserves-the-hosts-json-array-setting
  (let ((yason:*parse-json-arrays-as-vectors* nil)
        (*log-level* *log-level*)
        (*log-context* nil)
        (*log-stream* *log-stream*)
        (*log-file-stream* nil))
    (unwind-protect
         (progn
           (load (asdf:system-relative-pathname "cl-mcp" "src/log.lisp")
                 :verbose nil :print nil)
           (ok (equal '(1 2) (yason:parse "[1,2]"))))
      (when *log-file-stream* (close *log-file-stream*)))))

(deftest logging-rpc-dispatch
  (testing "process-json-line emits debug logs when level=debug"
    (let ((req "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}")
          (sink (make-string-output-stream)))
      (let ((*log-level* :debug)
            (*log-stream* sink))
        (ok (stringp (process-json-line req)))
        (let ((s (get-output-stream-string sink)))
          (ok (> (length s) 0))
          (ok (search "\"event\":\"rpc.dispatch\"" s))
          (ok (search "\"event\":\"rpc.result\"" s)))))))

(deftest logging-json-encoding-errors-keeps-payloads-out-of-logs
  ;; An unencodable ID is put back on retry, so both attempts fail.
  (let ((*log-level* :warn)
        (*log-stream* (make-string-output-stream))
        (*log-context* nil)
        (reply (make-hash-table :test #'equal)))
    (setf (gethash "id" reply) (make-condition 'simple-error :format-control "private-value"))
    (let ((response (yason:parse (cl-mcp/src/protocol::%encode-json reply)))
          (log (get-output-stream-string *log-stream*)))
      (ok (= -32603 (gethash "code" (gethash "error" response))))
      (ok (not (search "private-value" log)))
      (with-input-from-string (lines log)
        (dolist (event '("json-encode-retry" "json-encode-failed"))
          (let ((record (yason:parse (read-line lines))))
            (ok (equal event (gethash "event" record)))
            (ok (equal "JSON-ENCODING-ERROR" (gethash "reason" record)))))))))

(define-condition circular-report-error (error)
  ((object :initarg :object :reader circular-report-object))
  (:report (lambda (condition stream)
             (format stream "cannot use ~S" (circular-report-object condition))))
  (:documentation "An error whose report prints an object it was given: printed
without bounds, a circular one never ends."))

(deftest logging-messages-without-an-id-or-a-method
  ;; Issue #393: an absent member reached LOG-EVENT as :ABSENT, which yason
  ;; cannot encode, and the whole line was dropped without a trace.
  (flet ((log-of (line)
           (let ((sink (make-string-output-stream)))
             (let ((*log-level* :debug)
                   (*log-stream* sink))
               (process-json-line line))
             (get-output-stream-string sink)))
         (call-with-failing-handler (condition thunk)
           (let ((original (fdefinition 'cl-mcp/src/protocol:handle-notification)))
             (unwind-protect
                  (progn
                    (setf (fdefinition 'cl-mcp/src/protocol:handle-notification)
                          (lambda (&rest arguments)
                            (declare (ignore arguments))
                            (error condition)))
                    (funcall thunk))
               (setf (fdefinition 'cl-mcp/src/protocol:handle-notification) original)))))
    (testing "a notification is logged, its id null"
      (let ((s (log-of "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")))
        (ok (search "\"event\":\"rpc.dispatch\"" s) "rpc.dispatch is written")
        (ok (search "\"id\":null" s) "the id is null")))
    (testing "a client's response is logged, its method null"
      (let ((s (log-of "{\"jsonrpc\":\"2.0\",\"id\":7,\"result\":{}}")))
        (ok (search "\"event\":\"rpc.dispatch\"" s) "rpc.dispatch is written")
        (ok (search "\"method\":null" s) "the method is null")))
    (testing "a notification handler that fails is logged as rpc.internal"
      (call-with-failing-handler
       (make-condition 'simple-error :format-control "the handler broke")
       (lambda ()
         (let ((s (log-of "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")))
           (ok (search "\"event\":\"rpc.internal\"" s) "rpc.internal is written")
           (ok (search "the handler broke" s) "with the condition's message")))))
    (testing "a notification failure keeps its cause after an argument that prints at length"
      (call-with-failing-handler
       (make-condition 'simple-error
                       :format-control "Cannot read ~S: no such option"
                       :format-arguments
                       (let ((long (make-string 700 :initial-element #\x)))
                         (list (make-condition 'simple-error :format-control long))))
       (lambda ()
         (let ((s (log-of "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")))
           (ok (search "Cannot read" s))
           (ok (search "SIMPLE-ERROR" s))
           (ok (search "no such option" s))))))
    (testing "a failure whose condition cannot be printed is still logged"
      (call-with-failing-handler
       (make-condition 'simple-error)
       (lambda ()
         (let ((s (log-of "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")))
           (ok (search "\"event\":\"rpc.internal\"" s) "rpc.internal is written")
           (ok (search "unprintable" s) "naming the failure as unprintable")
           (ok (search "SIMPLE-ERROR" s) "with the condition's type")))))
    (testing "a failure whose report prints a circular object is logged, cut short"
      ;; Its car and its cdr are both itself: printed without bounds the report
      ;; never ends.
      (let ((object (list 1 2))
            (s nil)
            (thread nil))
        (setf (cddr object) (cons object object))
        (call-with-failing-handler
         (make-condition 'circular-report-error :object object)
         (lambda ()
           (unwind-protect
                (progn
                  (setf thread (bordeaux-threads:make-thread
                                (lambda ()
                                  (setf s (log-of (format nil "{\"jsonrpc\":\"2.0\",~
                                                   \"method\":\"notifications/initialized\"}"))))
                                :name "logging-test-circular-report"))
                  (loop repeat 500
                        while (bordeaux-threads:thread-alive-p thread)
                        do (sleep 0.01d0)))
             ;; A hang must fail the test, not leave a thread looping behind it.
             (when (and thread (bordeaux-threads:thread-alive-p thread))
               (ignore-errors (bordeaux-threads:destroy-thread thread))))))
        (ok (stringp s) "answered")
        (ok (and (stringp s) (search "\"event\":\"rpc.internal\"" s))
            "rpc.internal is written")
        (ok (and (stringp s) (search "cannot use #1=" s))
            "with the report, its cycle labelled")))))

(deftest should-log-p-level-filtering
  (testing "warn and error are visible at default debug level"
    (let ((*log-level* :debug))
      (ok (should-log-p :debug) "debug at debug")
      (ok (should-log-p :info) "info at debug")
      (ok (should-log-p :warn) "warn at debug")
      (ok (should-log-p :error) "error at debug")))
  (testing "debug is suppressed at warn level"
    (let ((*log-level* :warn))
      (ok (not (should-log-p :debug)) "debug hidden at warn")
      (ok (not (should-log-p :info)) "info hidden at warn")
      (ok (should-log-p :warn) "warn at warn")
      (ok (should-log-p :error) "error at warn"))))

(deftest log-context-appended-to-output
  (testing "log-event includes *log-context* fields in output"
    (let ((sink (make-string-output-stream)))
      (let ((*log-level* :debug)
            (*log-stream* sink)
            (*log-context* (list "worker_id" "42" "role" "test")))
        (log-event :info "ctx.test")
        (let ((s (get-output-stream-string sink)))
          (ok (search "\"worker_id\":\"42\"" s) "worker_id in output")
          (ok (search "\"role\":\"test\"" s) "role in output"))))))

(deftest log-file-creates-timestamped-file
  (testing "setup-log-file creates a broadcast stream to stderr and file"
    (let ((tmp-dir (namestring (uiop:ensure-pathname
                                (uiop:temporary-directory)
                                :truenamize t)))
          (old-stream *log-stream*)
          (old-file-stream *log-file-stream*))
      (unwind-protect
           (let ((template (format nil "~Acl-mcp-test.log" tmp-dir)))
             (setf (uiop/os:getenv "MCP_LOG_FILE") template)
             (setf *log-stream* *error-output*)
             (setf *log-file-stream* nil)
             (setup-log-file)
             (ok (not (null *log-file-stream*)) "file stream opened")
             (ok (typep *log-stream* 'broadcast-stream) "broadcast stream created")
             ;; Write a log line and verify it appears in the file
             (let ((*log-level* :debug)
                   (*log-context* nil))
               (log-event :info "file.test" "key" "val"))
             (finish-output *log-file-stream*)
             (let ((path (pathname *log-file-stream*)))
               (ok (probe-file path) "log file exists on disk")
               (let ((content (uiop:read-file-string path)))
                 (ok (search "\"event\":\"file.test\"" content)
                     "log line written to file")
                 (ok (search "\"key\":\"val\"" content)
                     "key-value in file output"))
               ;; Cleanup
               (close *log-file-stream*)
               (ignore-errors (delete-file path))))
        (setf *log-stream* old-stream)
        (setf *log-file-stream* old-file-stream)
        (setf (uiop/os:getenv "MCP_LOG_FILE") "")))))

(deftest log-file-name-includes-pid
  (testing "setup-log-file includes PID in the generated filename"
    (let ((tmp-dir (namestring (uiop:ensure-pathname
                                (uiop:temporary-directory)
                                :truenamize t)))
          (old-stream *log-stream*)
          (old-file-stream *log-file-stream*))
      (unwind-protect
           (let ((template (format nil "~Acl-mcp-pid-test.log" tmp-dir)))
             (setf (uiop/os:getenv "MCP_LOG_FILE") template)
             (setf *log-stream* *error-output*)
             (setf *log-file-stream* nil)
             (setup-log-file)
             (ok (not (null *log-file-stream*)) "file stream opened")
             (let* ((path (pathname *log-file-stream*))
                    (name (pathname-name path))
                    (pid-str (format nil "~D" (sb-posix:getpid))))
               (let ((suffix (format nil "-~A" pid-str)))
                 (ok (and (>= (length name) (length suffix))
                          (string= suffix name
                                   :start2 (- (length name) (length suffix))))
                     (format nil "filename ~A ends with -~A" name pid-str)))
               ;; Cleanup
               (close *log-file-stream*)
               (ignore-errors (delete-file path))))
        (setf *log-stream* old-stream)
        (setf *log-file-stream* old-file-stream)
        (setf (uiop/os:getenv "MCP_LOG_FILE") "")))))

(deftest worker-env-excludes-mcp-log-file
  (testing "%build-environment strips MCP_LOG_FILE from child env"
    (let ((old-val (uiop/os:getenv "MCP_LOG_FILE")))
      (unwind-protect
           (progn
             (setf (uiop/os:getenv "MCP_LOG_FILE") "/tmp/test.log")
             (let ((env (cl-mcp/src/worker-client::%build-environment
                         "secret" 99)))
               (ok (not (find-if (lambda (s)
                                   (and (stringp s)
                                        (>= (length s) 13)
                                        (string= "MCP_LOG_FILE=" s :end2 13)))
                                 env))
                   "MCP_LOG_FILE not in worker environment")))
        (setf (uiop/os:getenv "MCP_LOG_FILE") (or old-val ""))))))

(deftest worker-env-excludes-empty-mcp-log-file
  (testing "%build-environment strips MCP_LOG_FILE= from child env"
    (let ((old-val (uiop/os:getenv "MCP_LOG_FILE")))
      (unwind-protect
           (progn
             (setf (uiop/os:getenv "MCP_LOG_FILE") "")
             (let ((env (cl-mcp/src/worker-client::%build-environment
                         "secret" 99)))
               (ok (not (find-if (lambda (s)
                                   (and (stringp s)
                                        (>= (length s) 13)
                                        (string= "MCP_LOG_FILE=" s :end2 13)))
                                 env))
                   "MCP_LOG_FILE= not in worker environment")))
        (setf (uiop/os:getenv "MCP_LOG_FILE") (or old-val ""))))))

(deftest worker-env-replaces-empty-mcp-worker-id
  (testing "%build-environment removes inherited MCP_WORKER_ID= and sets one value"
    (let ((old-val (uiop/os:getenv "MCP_WORKER_ID")))
      (unwind-protect
           (progn
             (setf (uiop/os:getenv "MCP_WORKER_ID") "")
             (let* ((env (cl-mcp/src/worker-client::%build-environment
                          "secret" 99))
                    (matches (remove-if-not
                              (lambda (s)
                                (and (stringp s)
                                     (>= (length s) 14)
                                     (string= "MCP_WORKER_ID=" s :end2 14)))
                              env)))
               (ok (= (length matches) 1)
                   "exactly one MCP_WORKER_ID entry")
               (ok (string= (first matches) "MCP_WORKER_ID=99")
                   "MCP_WORKER_ID entry has expected value")))
        (setf (uiop/os:getenv "MCP_WORKER_ID") (or old-val ""))))))
