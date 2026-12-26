;;;; tests/worker-test.lisp
;;;;
;;;; Tests for worker process TCP server infrastructure.

(defpackage #:cl-mcp/tests/worker-test
  (:use #:cl)
  (:import-from #:cl-mcp/tests/framing-upgrade
                #:unique-source-component #:run-framing-upgrade)
  (:import-from #:rove
                #:deftest #:testing #:ok
                #:skip)
  (:import-from #:cl-mcp/src/worker/server
                #:make-worker-server
                #:server-port
                #:start-accept-loop
                #:stop-server
                #:register-method)
  (:import-from #:cl-mcp/src/worker/handlers
                #:register-all-handlers)
  (:import-from #:cl-mcp/src/worker/main)
  (:import-from #:cl-mcp/src/worker-client
                #:worker-spawn-failed)
  (:import-from #:cl-mcp/src/fs
                #:fs-write-file)
  (:import-from #:cl-mcp/src/project-root
                #:*project-root*))

(in-package #:cl-mcp/tests/worker-test)

(define-condition dispatch-boundary-condition (condition) ())

(define-condition dispatch-unprintable-condition (condition)
  ()
  (:report (lambda (condition stream)
             (declare (ignore condition stream))
             (error "dispatch report failed"))))

(defclass dispatch-debugger-value () ())

(defmethod yason:encode ((value dispatch-debugger-value) &optional stream)
  (declare (ignore value stream))
  (invoke-debugger (make-condition 'dispatch-boundary-condition)))

(defun %make-authenticated-server ()
  "Create a synthetic server for tests of post-authentication behavior."
  (let ((server (make-worker-server :port 0)))
    (setf (cl-mcp/src/worker/server::worker-server-authenticated-p server) t)
    server))

(deftest dispatch-encoding-and-unprintable-debugger-escapes
  (dolist (case (list (list "test/debugger-encoding"
                           (lambda () (make-instance 'dispatch-debugger-value))
                           "DISPATCH-BOUNDARY-CONDITION")
                     (list "test/debugger-report"
                           (lambda ()
                             (invoke-debugger
                              (make-condition 'dispatch-unprintable-condition)))
                           "DISPATCH-UNPRINTABLE-CONDITION")))
    (destructuring-bind (method thunk type-name) case
      (let ((server (%make-authenticated-server)))
        (unwind-protect
             (progn
               (register-method server method
                                (lambda (params)
                                  (declare (ignore params))
                                  (funcall thunk)))
               (let ((line
                       (block escaped
                         (let ((sb-ext:*invoke-debugger-hook*
                                 (lambda (condition previous-hook)
                                   (declare (ignore condition previous-hook))
                                   (return-from escaped nil))))
                           (cl-mcp/src/worker/server::%dispatch-request
                            server 18 method nil)))))
                 (ok (stringp line) "debugger entry returns an encoded response")
                 (when line
                   (let ((error (gethash "error" (yason:parse line))))
                     (ok (= -32603 (gethash "code" error)))
                     (ok (search type-name (gethash "message" error)))))))
          (stop-server server))))))

(deftest dispatch-keeps-handler-details-out-of-logs
  (let ((server (cl-mcp/src/worker/server::%make-worker-server :authenticated-p t))
        (cl-mcp/src/log:*log-level* :warn)
        (cl-mcp/src/log:*log-stream* (make-string-output-stream))
        (cl-mcp/src/log:*log-context* nil))
    (register-method server "test/check"
                     (lambda (params)
                       (declare (ignore params))
                       (error "Cannot read ~S"
                              (make-condition 'simple-error :format-control "private-value"))))
    (let* ((line (cl-mcp/src/worker/server::%dispatch-request server 12 "test/check" nil))
           (error (gethash "error" (yason:parse line)))
           (log (get-output-stream-string cl-mcp/src/log:*log-stream*))
           (record (yason:parse log)))
      (ok (= -32603 (gethash "code" error)))
      (ok (search "Cannot read" (gethash "message" error)))
      (ok (search "SIMPLE-ERROR" (gethash "message" error)))
      (ok (search "private-value" (gethash "message" error)) "the client is told")
      (ok (equal "worker.handler.error" (gethash "event" record)))
      (ok (equal "test/check" (gethash "method" record)))
      (ok (equal "SIMPLE-ERROR" (gethash "error" record)))
      (ok (not (search "private-value" log))))))

(define-condition withdrawn-condition (error) ()
  (:documentation "An error whose class name a test takes away.")
  (:report "withdrawn"))

(deftest dispatch-answers-an-error-whose-class-has-lost-its-name
  ;; TYPE-OF then returns the class itself, which SYMBOL-NAME refuses.
  (let ((server (cl-mcp/src/worker/server::%make-worker-server :authenticated-p t))
        (class (find-class 'withdrawn-condition))
        (condition (make-condition 'withdrawn-condition))
        (cl-mcp/src/log:*log-level* :warn)
        (cl-mcp/src/log:*log-stream* (make-string-output-stream))
        (cl-mcp/src/log:*log-context* nil))
    (register-method server "test/check"
                     (lambda (params)
                       (declare (ignore params))
                       (error condition)))
    (unwind-protect
         (progn
           (setf (find-class 'withdrawn-condition) nil)
           (let ((line (handler-case (cl-mcp/src/worker/server::%dispatch-request
                                      server 12 "test/check" nil)
                         (error () nil))))
             (ok (stringp line) "the request is answered")
             (when line
               (ok (search "withdrawn" (gethash "message"
                                                (gethash "error" (yason:parse line))))))
             (ok (search "WITHDRAWN-CONDITION"
                         (get-output-stream-string cl-mcp/src/log:*log-stream*)))))
      (setf (find-class 'withdrawn-condition) class))))

(deftest dispatch-debugger-escape-uses-existing-internal-error
  (let ((server (make-worker-server :port 0)))
    (unwind-protect
         (progn
           (setf (cl-mcp/src/worker/server::worker-server-authenticated-p server) t)
           (register-method
            server "test/debugger-boundary"
            (lambda (params)
              (declare (ignore params))
              (invoke-debugger (make-condition 'dispatch-boundary-condition))))
           ;; A missing request boundary must fail the test, not stop its worker.
           (let ((line
                   (block escaped
                     (let ((sb-ext:*invoke-debugger-hook*
                             (lambda (condition previous-hook)
                               (declare (ignore condition previous-hook))
                               (return-from escaped nil))))
                       (cl-mcp/src/worker/server::%dispatch-request
                        server 17 "test/debugger-boundary" nil)))))
             (ok (stringp line) "dispatch contains explicit debugger entry")
             (when line
               (let* ((response (yason:parse line))
                      (error (gethash "error" response)))
                 (ok (= 17 (gethash "id" response)))
                 (ok error)
                 (ok (= -32603 (gethash "code" error)))
                 (ok (search "DISPATCH-BOUNDARY-CONDITION"
                             (gethash "message" error)))))))
      (stop-server server))))

(defun %restore-env (name value)
  "Set environment variable NAME to VALUE, or unset it when VALUE is NIL."
  (if value
      (setf (uiop/os:getenv name) value)
      (sb-posix:unsetenv name)))

(defun socket-available-p ()
  "Return T if we can bind a TCP socket on localhost."
  (handler-case
      (let ((sock (usocket:socket-listen "127.0.0.1" 0
                                         :reuse-address t
                                         :element-type 'character)))
        (unwind-protect t
          (ignore-errors (usocket:socket-close sock))))
    (error () nil)))

(deftest worker-server-accepts-connection-and-pings
  (testing "start worker server, connect, send ping, get pong"
    (if (not (socket-available-p))
        (skip "socket unavailable")
        (let ((server (%make-authenticated-server)))
          (unwind-protect
               (let ((port (server-port server))
                      (thread (bordeaux-threads:make-thread
                               (lambda () (start-accept-loop server))
                               :name "test-accept")))
                 (declare (ignore thread))
                 ;; Give server time to enter accept
                 (sleep 0.1)
                 (let ((socket (usocket:socket-connect
                                "127.0.0.1" port
                                :element-type 'character)))
                   (unwind-protect
                        (let ((stream (usocket:socket-stream socket)))
                          (write-line
                           "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"worker/ping\"}"
                           stream)
                          (force-output stream)
                          (let* ((line (read-line stream))
                                 (response (yason:parse line)))
                            (ok (gethash "result" response)
                                "response has result")
                            (ok (equal (gethash "id" response) 1)
                                "response id matches")
                            (ok (gethash "pong" (gethash "result" response))
                                "result contains pong=true")))
                     (ignore-errors (usocket:socket-close socket)))))
            (stop-server server))))))

(deftest worker-server-dispatches-registered-methods
  (testing "register a custom method and verify dispatch"
    (if (not (socket-available-p))
        (skip "socket unavailable")
        (let ((server (%make-authenticated-server)))
          (register-method server "test/echo"
                           (lambda (params)
                             (let ((ht (make-hash-table :test 'equal)))
                               (setf (gethash "echo" ht)
                                     (gethash "msg" params))
                               ht)))
          (unwind-protect
               (let ((port (server-port server))
                      (thread (bordeaux-threads:make-thread
                               (lambda () (start-accept-loop server))
                               :name "test-accept")))
                 (declare (ignore thread))
                 (sleep 0.1)
                 (let ((socket (usocket:socket-connect
                                "127.0.0.1" port
                                :element-type 'character)))
                   (unwind-protect
                        (let ((stream (usocket:socket-stream socket)))
                          (write-line
                           (concatenate
                            'string
                            "{\"jsonrpc\":\"2.0\",\"id\":2,"
                            "\"method\":\"test/echo\","
                            "\"params\":{\"msg\":\"hello\"}}")
                           stream)
                          (force-output stream)
                          (let* ((line (read-line stream))
                                 (response (yason:parse line)))
                            (ok (equal (gethash "id" response) 2)
                                "response id matches")
                            (ok (string= "hello"
                                         (gethash "echo"
                                                  (gethash "result" response)))
                                "echo value matches")))
                     (ignore-errors (usocket:socket-close socket)))))
            (stop-server server))))))

(deftest worker-reports-the-number-of-installed-methods
  (let* ((server (cl-mcp/src/worker/server::%make-worker-server))
         (log (with-output-to-string (stream)
                (let ((cl-mcp/src/log:*log-level* :info)
                      (cl-mcp/src/log:*log-stream* stream))
                  (register-all-handlers server))))
         (event (yason:parse log))
         (methods (cl-mcp/src/worker/server::worker-server-methods server)))
    (ok (equal "worker.handlers.registered" (gethash "event" event)))
    (ok (gethash "worker/eval" methods))
    (ok (= (hash-table-count methods) (gethash "count" event)))))

(deftest worker-core-methods-are-reserved-before-a-provider-loads
  (let ((server (cl-mcp/src/worker/server::%make-worker-server))
        (manifest (uiop:getenv "MCP_WORKER_METHOD_SYSTEMS"))
        (cl-mcp/extensions::*extensions* nil))
    ;; Use only the core table regardless of the manifest of a test runner's own worker.
    (unwind-protect
         (progn (setf (uiop:getenv "MCP_WORKER_METHOD_SYSTEMS") "{}")
                (register-all-handlers server))
      (%restore-env "MCP_WORKER_METHOD_SYSTEMS" manifest))
    (let ((methods (cl-mcp/src/worker/server::worker-server-methods server)))
      ;; Authentication is dispatched directly. The listener constructor installs ping.
      (dolist (method (list* "worker/authenticate" "worker/ping"
                             (loop for name being the hash-keys of methods collect name)))
        (ok (handler-case
                (progn (cl-mcp/extensions:register-extension
                        :collision :parent-system "parent" :worker-system "worker"
                        :worker-methods (list method))
                       nil)
              (error () t))
            method)))))

(deftest worker-extension-registration-can-recover-and-reload
  (let* ((method "worker/recover-registration")
         (system "cl-mcp/src/tools/helpers")
         (systems (make-hash-table :test 'equal))
         (cl-mcp/src/worker/handlers::*extension-handlers* (make-hash-table :test 'equal))
         (dispatch (cl-mcp/src/worker/handlers::%extension-handler method system systems)))
    (ok (handler-case (progn (funcall dispatch nil) nil)
          (error (condition) (search method (princ-to-string condition)))))
    (ok (null (gethash system systems))
        "An incomplete provider can be loaded again on the next request")
    (cl-mcp/src/worker/handlers:register-worker-handler method #'identity)
    (ok (equal 7 (funcall dispatch 7)))
    (cl-mcp/src/worker/handlers:register-worker-handler method #'list)
    (ok (equal '(8) (funcall dispatch 8))
        "The existing worker uses the handler installed by a reload")))

(defun %call-with-delayed-extension (load-seconds thunk)
  ;; A real ASDF load registers the method only after LOAD-SECONDS. Each test gets a
  ;; fresh system so a previously loaded FASL cannot turn a cold request into a warm one.
  (uiop:with-temporary-file (:stream stream :pathname path :type "asd")
    (let ((system (pathname-name path))
          (method "worker/deadline-fixture")
          (server (cl-mcp/src/worker/server::%make-worker-server :authenticated-p t))
          (cl-mcp/src/worker/handlers::*extension-handlers* (make-hash-table :test 'equal)))
      (with-standard-io-syntax
        (write `(asdf:defsystem ,system
                  :perform (asdf:load-op (op sys)
                             (sleep ,load-seconds)
                             (cl-mcp/src/worker/handlers:register-worker-handler
                              ,method (lambda (params)
                                        (sleep (gethash "work" params))
                                        (cl-mcp/src/tools/helpers:make-ht "finished" t)))))
               :stream stream))
      (finish-output stream)
      (unwind-protect
           (progn
             (asdf:load-asd path)
             (register-method server method
                              (cl-mcp/src/worker/handlers::%extension-handler
                               method system (make-hash-table :test 'equal)))
             (flet ((request (timeout work)
                      (yason:parse
                       (cl-mcp/src/worker/server::%dispatch-request
                        server 1 method (cl-mcp/src/tools/helpers:make-ht
                                         "timeout_seconds" timeout "work" work)))))
               (funcall thunk #'request)))
        (asdf:clear-system system)))))

(deftest cold-worker-extension-times-out-behind-init
  (%call-with-delayed-extension
   0 (lambda (request)
       (let* ((held (bt:make-semaphore))
              (release (bt:make-semaphore))
              (init (bt:make-thread
                     (lambda ()
                       (cl-mcp/src/worker/init-hook:with-asdf-load-lock
                         (bt:signal-semaphore held)
                         ;; Also let the broken implementation return so the test can fail.
                         (bt:wait-on-semaphore release :timeout 4)))
                     :name "mcp-worker-init")))
         (unwind-protect
              (progn
                (bt:wait-on-semaphore held)
                (let ((error (gethash "error" (funcall request 1 0))))
                  (ok (and error (search "init hook is still loading" (gethash "message" error)))
                      "A short cold request reports the init that holds the lock")))
           (bt:signal-semaphore release)
           (bt:join-thread init))
         (ok (gethash "finished" (gethash "result" (funcall request 4 0)))
             "The same worker can retry after init releases the lock")))))

(deftest cold-worker-extension-times-out-during-load
  (%call-with-delayed-extension
   3/2 (lambda (request)
         (let ((error (gethash "error" (funcall request 1 0))))
           (ok (and error (search "handler did not run" (gethash "message" error)))
               "The caller can retry when only the ASDF load timed out"))
         (ok (gethash "finished" (gethash "result" (funcall request 4 0)))
             "An interrupted load can be retried"))))

(deftest cold-worker-extension-shares-deadline-with-its-handler
  (%call-with-delayed-extension
   4/5 (lambda (request)
         (let ((error (gethash "error" (funcall request 1 4/5))))
           (ok (and error (search "handler may have made changes" (gethash "message" error)))
               "Loading and execution share a deadline, and executed work is identified"))
         (ok (gethash "finished" (gethash "result" (funcall request 1 0)))
             "The loaded handler still answers on the same worker"))))

(deftest worker-server-returns-method-not-found-for-unknown
  (testing "unknown method returns JSON-RPC error -32601"
    (if (not (socket-available-p))
        (skip "socket unavailable")
        (let ((server (%make-authenticated-server)))
          (unwind-protect
               (let ((port (server-port server))
                      (thread (bordeaux-threads:make-thread
                               (lambda () (start-accept-loop server))
                               :name "test-accept")))
                 (declare (ignore thread))
                 (sleep 0.1)
                 (let ((socket (usocket:socket-connect
                                "127.0.0.1" port
                                :element-type 'character)))
                   (unwind-protect
                        (let ((stream (usocket:socket-stream socket)))
                          (write-line
                           "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"no/such\"}"
                           stream)
                          (force-output stream)
                          (let* ((line (read-line stream))
                                 (response (yason:parse line)))
                            (ok (equal (gethash "id" response) 3)
                                "response id matches")
                            (ok (gethash "error" response)
                                "response has error field")
                            (ok (= -32601
                                   (gethash "code"
                                            (gethash "error" response)))
                                "error code is -32601")))
                     (ignore-errors (usocket:socket-close socket)))))
            (stop-server server))))))

(deftest worker-server-handles-handler-error
  (testing "handler that signals an error returns JSON-RPC -32603"
    (if (not (socket-available-p))
        (skip "socket unavailable")
        (let ((server (%make-authenticated-server)))
          (register-method server "test/boom"
                           (lambda (params)
                             (declare (ignore params))
                             (error "kaboom")))
          (unwind-protect
               (let ((port (server-port server))
                      (thread (bordeaux-threads:make-thread
                               (lambda () (start-accept-loop server))
                               :name "test-accept")))
                 (declare (ignore thread))
                 (sleep 0.1)
                 (let ((socket (usocket:socket-connect
                                "127.0.0.1" port
                                :element-type 'character)))
                   (unwind-protect
                        (let ((stream (usocket:socket-stream socket)))
                          (write-line
                           "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"test/boom\"}"
                           stream)
                          (force-output stream)
                          (let* ((line (read-line stream))
                                 (response (yason:parse line)))
                            (ok (equal (gethash "id" response) 4)
                                "response id matches")
                            (ok (gethash "error" response)
                                "response has error field")
                            (ok (= -32603
                                   (gethash "code"
                                            (gethash "error" response)))
                                "error code is -32603")
                            (ok (search "kaboom"
                                        (gethash "message"
                                                 (gethash "error" response)))
                                "error message includes original")))
                     (ignore-errors (usocket:socket-close socket)))))
            (stop-server server))))))

(deftest worker-server-multiple-requests
  (testing "send multiple requests on same connection"
    (if (not (socket-available-p))
        (skip "socket unavailable")
        (let ((server (%make-authenticated-server)))
          (unwind-protect
               (let ((port (server-port server))
                      (thread (bordeaux-threads:make-thread
                               (lambda () (start-accept-loop server))
                               :name "test-accept")))
                 (declare (ignore thread))
                 (sleep 0.1)
                 (let ((socket (usocket:socket-connect
                                "127.0.0.1" port
                                :element-type 'character)))
                   (unwind-protect
                        (let ((stream (usocket:socket-stream socket)))
                          ;; First request
                          (write-line
                           "{\"jsonrpc\":\"2.0\",\"id\":10,\"method\":\"worker/ping\"}"
                           stream)
                          (force-output stream)
                          (let* ((line1 (read-line stream))
                                 (r1 (yason:parse line1)))
                            (ok (equal (gethash "id" r1) 10)
                                "first response id"))
                          ;; Second request
                          (write-line
                           "{\"jsonrpc\":\"2.0\",\"id\":11,\"method\":\"worker/ping\"}"
                           stream)
                          (force-output stream)
                          (let* ((line2 (read-line stream))
                                 (r2 (yason:parse line2)))
                            (ok (equal (gethash "id" r2) 11)
                                "second response id")))
                     (ignore-errors (usocket:socket-close socket)))))
            (stop-server server))))))

;;; ---------------------------------------------------------------------------
;;; Helper for handler tests
;;; ---------------------------------------------------------------------------

(defun %make-request (id method &optional params)
  "Build a JSON-RPC request string."
  (let ((ht (make-hash-table :test 'equal)))
    (setf (gethash "jsonrpc" ht) "2.0"
          (gethash "id" ht) id
          (gethash "method" ht) method)
    (when params
      (setf (gethash "params" ht) params))
    (with-output-to-string (s) (yason:encode ht s))))

(defmacro with-handler-server ((stream-var &key authenticated) &body body)
  "Start a worker server with all handlers registered, connect to it,
and execute BODY with STREAM-VAR bound to the connection stream.
Cleans up server and socket on exit. AUTHENTICATED selects post-auth tests."
  (let ((server (gensym "SERVER"))
        (port (gensym "PORT"))
        (thread (gensym "THREAD"))
        (socket (gensym "SOCKET")))
    `(if (not (socket-available-p))
         (skip "socket unavailable")
         (let ((,server (if ,authenticated
                            (%make-authenticated-server)
                            (make-worker-server :port 0))))
           (register-all-handlers ,server)
           (unwind-protect
                (let* ((,port (server-port ,server))
                       (,thread (bordeaux-threads:make-thread
                                 (lambda () (start-accept-loop ,server))
                                 :name "test-handler-accept")))
                  (declare (ignore ,thread))
                  (sleep 0.1)
                  (let ((,socket (usocket:socket-connect
                                  "127.0.0.1" ,port
                                  :element-type 'character)))
                    (unwind-protect
                         (let ((,stream-var (usocket:socket-stream ,socket)))
                           ,@body)
                      (ignore-errors (usocket:socket-close ,socket)))))
             (stop-server ,server))))))

(defun %send-and-receive (stream id method &optional params)
  "Send a JSON-RPC request on STREAM and return the parsed response."
  (write-line (%make-request id method params) stream)
  (force-output stream)
  (let ((line (read-line stream)))
    (yason:parse line :json-arrays-as-vectors t)))

(defun %result-of (response)
  "Extract the result hash-table from a JSON-RPC response."
  (gethash "result" response))

;;; ---------------------------------------------------------------------------
;;; Handler tests
;;; ---------------------------------------------------------------------------

(deftest worker-eval-returns-result
  (testing "worker/eval evaluates code and returns result with content"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "code" params) "(+ 1 2)"
              (gethash "package" params) "CL-USER")
        (let* ((response (%send-and-receive stream 100 "worker/eval" params))
               (result (%result-of response)))
          (ok (equal (gethash "id" response) 100)
              "response id matches")
          (ok result "response has result")
          (ok (gethash "content" result)
              "result has content field")
          ;; content is a vector of text parts
          (let ((parts (gethash "content" result)))
            (ok (> (length parts) 0) "content has at least one part")
            (ok (search "3" (gethash "text" (aref parts 0)))
                "content text contains the result 3"))
          ;; stdout and stderr should be present (possibly empty)
          (ok (stringp (gethash "stdout" result))
              "result has stdout string"))))))

(deftest worker-eval-preserves-supplementary-display-text
  (with-handler-server (stream :authenticated t)
    (let ((params (make-hash-table :test 'equal))
          (expected (format nil "😀~C~%~C!" #\Tab #\Return)))
      (setf (gethash "code" params)
            "(let ((s (format nil \"~C[31m😀~C[0m~C~C~C~%~C!\" (code-char 27) (code-char 27)
                              (code-char 0) (code-char 7) #\\Tab #\\Return)))
               (write-string s)
               (write-string s *error-output*)
               s)")
      (let* ((result (%result-of (%send-and-receive stream 1 "worker/eval" params)))
             (text (gethash "text" (aref (gethash "content" result) 0))))
        (ok (eql 0 (search (prin1-to-string expected) text))
            "the printed value starts the decoded content with the emoji and whitespace intact")
        (ok (string= expected (gethash "stdout" result)))
        (ok (string= expected (gethash "stderr" result)))))))

(deftest worker-survives-a-lone-surrogate-in-a-result
  (testing "a result holding U+DFFF is answered, and the connection goes on"
    ;; Yason writes a lone surrogate as the character itself, and the UTF-8
    ;; stream to the parent cannot encode one: the write signalled and the
    ;; worker died, for any result or output line holding (code-char #xDFFF).
    (with-handler-server (stream :authenticated t)
      (flet ((eval-code (id code)
               (let ((params (make-hash-table :test 'equal)))
                 (setf (gethash "code" params) code
                       (gethash "package" params) "CL-USER")
                 (%result-of (%send-and-receive stream id "worker/eval" params)))))
        (let* ((result (eval-code 110 "(format nil \"a~Cb\" (code-char #xDFFF))"))
               (text (gethash "text" (aref (gethash "content" result) 0))))
          (ok (search (coerce (list #\a (code-char #xFFFD) #\b) 'string) text)
              (format nil "replaced by U+FFFD: ~S" text))
          (ok (notany (lambda (c) (<= #xD800 (char-code c) #xDFFF)) text)
              "no surrogate reaches the parent"))
        (let* ((result (eval-code 111 "(progn (princ (code-char #xDC00)) :printed)"))
               (text (gethash "text" (aref (gethash "content" result) 0))))
          (ok (search "printed" text :test #'char-equal) "output holding one is answered too"))
        (let* ((result (eval-code 112 "(+ 1 2)"))
               (text (gethash "text" (aref (gethash "content" result) 0))))
          (ok (search "3" text) "and the worker is still serving"))))))

(deftest worker-answers-a-deeply-nested-line
  (testing "a line nested past the parser's stack is a -32700, and the connection goes on"
    ;; STORAGE-CONDITION is not an ERROR: the parse's ERROR clause let it
    ;; through and the worker's connection thread stopped.
    (with-handler-server (stream :authenticated t)
      (let ((depth 200000))
        (format stream "{\"jsonrpc\":\"2.0\",\"id\":120,\"method\":\"worker/eval\",\"params\":~A~A}~%"
                (make-string depth :initial-element #\[)
                (make-string depth :initial-element #\]))
        (finish-output stream)
        (let ((response (yason:parse (read-line stream))))
          (ok (eql -32700 (gethash "code" (gethash "error" response))))))
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "code" params) "(+ 1 2)"
              (gethash "package" params) "CL-USER")
        (let* ((result (%result-of (%send-and-receive stream 121 "worker/eval" params)))
               (text (gethash "text" (aref (gethash "content" result) 0))))
          (ok (search "3" text) "the worker is still serving"))))))

(deftest encode-response-keeps-a-pair-escaped-and-replaces-a-lone-surrogate
  (let ((encode #'cl-mcp/src/worker/server::%encode-response)
         (ht (make-hash-table :test 'equal)))
    (setf (gethash "s" ht) (coerce (list #\x (code-char #xD800) (code-char #x1F600)) 'string))
    (let ((json (funcall encode ht)))
      (ok (notany (lambda (c) (<= #xD800 (char-code c) #xDFFF)) json))
      (ok (search (string (code-char #xFFFD)) json))
      (ok (search "\\uD83D\\uDE00" json :test #'char-equal)
          "a character above U+FFFF is still escaped as its pair"))))

(deftest worker-eval-returns-object-preview
  (testing "worker/eval returns result_preview for non-primitive results"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "code" params) "(list 1 2 3)"
              (gethash "package" params) "CL-USER")
        (let* ((response (%send-and-receive stream 101 "worker/eval" params))
               (result (%result-of response)))
          (ok (gethash "result_object_id" result)
              "result has result_object_id")
          (ok (gethash "result_preview" result)
              "result has result_preview")
          (ok (equal "list"
                     (gethash "kind" (gethash "result_preview" result)))
              "preview kind is list"))))))

(deftest worker-eval-returns-error-context
  (testing "worker/eval returns error_context on signaled condition"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "code" params) "(error \"test-boom\")"
              (gethash "package" params) "CL-USER")
        (let* ((response (%send-and-receive stream 102 "worker/eval" params))
               (result (%result-of response)))
          (ok result "response has result (not JSON-RPC error)")
          (ok (gethash "error_context" result)
              "result has error_context")
          (let ((ctx (gethash "error_context" result)))
            (ok (gethash "condition_type" ctx)
                "error_context has condition_type")
            (ok (search "test-boom" (gethash "message" ctx))
                "error_context message contains original")))))))

(deftest worker-eval-requires-code
  (testing "worker/eval errors when code param is missing"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "package" params) "CL-USER")
        (let ((response (%send-and-receive stream 103 "worker/eval" params)))
          (ok (gethash "error" response)
              "response is JSON-RPC error when code missing"))))))

(deftest worker-code-describe-returns-info
  (testing "worker/code-describe returns symbol info for cl:car"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "symbol" params) "cl:car")
        (let* ((response (%send-and-receive stream 200 "worker/code-describe" params))
               (result (%result-of response)))
          ;; code-describe-symbol may fail if sb-introspect is unavailable
          ;; in the test environment; only check structure when we get a result
          (ok (or result (gethash "error" response))
              "response has result or error")
          (when result
            (ok (gethash "name" result) "result has name")
            (ok (gethash "type" result) "result has type")
            (ok (gethash "content" result) "result has content")))))))

(deftest worker-macroexpand-expands-form
  (testing "worker/macroexpand expands a form in an existing package"
    (with-handler-server (stream :authenticated t)
      (let ((entry (make-hash-table :test 'equal))
            (params (make-hash-table :test 'equal)))
        (setf (gethash "label" entry) "probe")
        (setf (gethash "source" entry) "(when t 1)")
        (setf (gethash "forms" params) (vector entry))
        (setf (gethash "package" params) "COMMON-LISP-USER")
        (setf (gethash "level" params) "once")
        (let* ((response (%send-and-receive stream 300 "worker/macroexpand" params))
               (result (%result-of response)))
          (ok result "response has a result")
          (when result
            (ok (gethash "content" result) "result has content")
            (ok (= 1 (gethash "count" result)) "one expansion returned")
            (let ((text (gethash "text" (aref (gethash "content" result) 0))))
              (ok (search "if" text) "(when t 1) expands into an IF"))))))))

(deftest worker-macroexpand-missing-package-is-actionable
  (testing "worker/macroexpand reports an absent package as a tool error"
    (with-handler-server (stream :authenticated t)
      (let ((entry (make-hash-table :test 'equal))
            (params (make-hash-table :test 'equal)))
        (setf (gethash "label" entry) "probe")
        (setf (gethash "source" entry) "(when t 1)")
        (setf (gethash "forms" params) (vector entry))
        (setf (gethash "package" params) "NO-SUCH-PACKAGE-XYZZY")
        (let* ((response (%send-and-receive stream 301 "worker/macroexpand" params))
               (result (%result-of response)))
          (ok result "handled as a tool-error payload, not a transport failure")
          (when result
            (ok (gethash "isError" result) "isError is set")
            (let ((text (gethash "text" (aref (gethash "content" result) 0))))
              (ok (search "load-system" text)
                  "the message tells the caller how to recover"))))))))

(deftest worker-code-find-not-found
  (testing "worker/code-find returns error for nonexistent symbol"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "symbol" params) "nonexistent-pkg:nonexistent-sym-xyz")
        (let* ((response (%send-and-receive stream 201 "worker/code-find" params))
               (result (%result-of response)))
          ;; Could be JSON-RPC error (if code-find-definition signals on
          ;; bad package) or isError result (if symbol not found).
          (ok (or (gethash "error" response)
                  (and result (gethash "isError" result)))
              "response indicates error for nonexistent symbol"))))))

(deftest worker-set-project-root-changes-root
  (testing "worker/set-project-root updates *project-root*"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "path" params) "/var/tmp")
        (let* ((response (%send-and-receive stream 300 "worker/set-project-root" params))
               (result (%result-of response)))
          (ok result "response has result")
          (ok (gethash "path" result) "result has path")
          (ok (gethash "content" result) "result has content"))))))

(deftest worker-set-project-root-requires-path
  (testing "worker/set-project-root errors when path missing"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (let ((response (%send-and-receive stream 301 "worker/set-project-root" params)))
          (ok (gethash "error" response)
              "response is JSON-RPC error when path missing"))))))

(deftest worker-set-project-root-rejects-nonexistent
  (testing "worker/set-project-root errors for nonexistent directory"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "path" params) "/nonexistent-path-xyz-12345")
        (let ((response (%send-and-receive stream 302 "worker/set-project-root" params)))
          (ok (gethash "error" response)
              "response is JSON-RPC error for nonexistent path"))))))

(deftest worker-inspect-object-not-found
  (testing "worker/inspect-object returns isError for invalid ID"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "id" params) "o-000000000000-999999")
        (let* ((response (%send-and-receive stream 400 "worker/inspect-object" params))
               (result (%result-of response)))
          (ok result "response has result")
          (ok (equal "INVALID_OBJECT_ID" (gethash "code" result)))
          (ok (gethash "isError" result)
              "result has isError for nonexistent object"))))))

;;; ---------------------------------------------------------------------------
;;; Error context & inspect integration tests
;;; ---------------------------------------------------------------------------

(deftest worker-eval-error-context-has-frames
  (testing "error_context contains frames with index, function, and locals"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "code" params)
              "(labels ((foo () (bar)) (bar () (error \"deep-stack-error\"))) (foo))"
              (gethash "package" params) "CL-USER")
        (let* ((response (%send-and-receive stream 500 "worker/eval" params))
               (result (%result-of response))
               (ctx (gethash "error_context" result)))
          (ok ctx "result has error_context")
          (ok (search "deep-stack-error" (gethash "message" ctx))
              "error message contains original text")
          (let ((frames (gethash "frames" ctx)))
            (ok (vectorp frames) "frames is a vector")
            (when (ok (plusp (length frames)) "the evaluated code left frames")
              (let ((frame (aref frames 0)))
                (ok (integerp (gethash "index" frame))
                    "frame has integer index")
                (ok (stringp (gethash "function" frame))
                    "frame has string function")
                (ok (vectorp (gethash "locals" frame))
                    "frame has locals vector")))))))))

(deftest worker-eval-then-inspect-round-trip
  (testing "eval returns result_object_id, inspect-object resolves it"
    (with-handler-server (stream :authenticated t)
      ;; Step 1: eval (list 1 2 3) to get a result_object_id
      (let ((eval-params (make-hash-table :test 'equal)))
        (setf (gethash "code" eval-params) "(list 1 2 3)"
              (gethash "package" eval-params) "CL-USER")
        (let* ((eval-resp (%send-and-receive stream 510 "worker/eval" eval-params))
               (eval-result (%result-of eval-resp))
               (obj-id (gethash "result_object_id" eval-result)))
          (ok (stringp obj-id) "eval returned a string result_object_id")
          ;; Step 2: inspect the object by ID on the same connection
          (let ((inspect-params (make-hash-table :test 'equal)))
            (setf (gethash "id" inspect-params) obj-id)
            (let* ((inspect-resp (%send-and-receive
                                  stream 511 "worker/inspect-object"
                                  inspect-params))
                   (inspect-result (%result-of inspect-resp)))
              (ok (not (gethash "isError" inspect-result))
                  "inspect-object did not return isError")
              (ok (equal "list" (gethash "kind" inspect-result))
                  "inspected kind is list")
              (let ((elements (gethash "elements" inspect-result)))
                (ok (vectorp elements) "elements is a vector")
                (ok (= 3 (length elements))
                    "elements has 3 entries")))))))))

(deftest worker-eval-locals-preview-frames
  (testing "locals_preview_frames adds preview to frame locals"
    (with-handler-server (stream :authenticated t)
      ;; DEBUG 3 keeps the user's X visible independently of SBCL's own frames.
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "code" params)
              "(funcall (lambda (x) (declare (optimize (debug 3)))
                          (error \"locals-preview-test ~A\" x)) (list 1 2))"
              (gethash "package" params) "CL-USER"
              (gethash "locals_preview_frames" params) 5)
        (let* ((response (%send-and-receive stream 520 "worker/eval" params))
               (result (%result-of response))
               (ctx (gethash "error_context" result)))
          (ok ctx "result has error_context")
          (let ((frames (gethash "frames" ctx)))
            (ok (vectorp frames) "frames is a vector")
            (ok (plusp (length frames)) "the evaluated code left frames")
            (let* ((local (loop for frame across frames
                                thereis (find "X" (gethash "locals" frame)
                                              :key (lambda (v) (gethash "name" v))
                                              :test #'equal)))
                   (preview (and local (gethash "preview" local))))
              (ok (hash-table-p preview) "X has a preview")
              (ok (equal "list" (and preview (gethash "kind" preview))))
              (ok (and local (stringp (gethash "object_id" local))))
              (ok (and preview
                       (equal (gethash "id" preview) (gethash "object_id" local)))))))))))

(deftest worker-eval-inspect-hash-table
  (testing "eval a hash-table, then inspect it to verify structure"
    (with-handler-server (stream :authenticated t)
      ;; Step 1: eval to create a hash-table
      (let ((eval-params (make-hash-table :test 'equal)))
        (setf (gethash "code" eval-params)
              "(let ((ht (make-hash-table :test 'equal))) (setf (gethash \"k\" ht) 42) ht)"
              (gethash "package" eval-params) "CL-USER")
        (let* ((eval-resp (%send-and-receive stream 530 "worker/eval" eval-params))
               (eval-result (%result-of eval-resp))
               (obj-id (gethash "result_object_id" eval-result)))
          (ok (stringp obj-id) "eval returned a string result_object_id")
          ;; Step 2: inspect the hash-table
          (let ((inspect-params (make-hash-table :test 'equal)))
            (setf (gethash "id" inspect-params) obj-id)
            (let* ((inspect-resp (%send-and-receive
                                  stream 531 "worker/inspect-object"
                                  inspect-params))
                   (inspect-result (%result-of inspect-resp)))
              (ok (not (gethash "isError" inspect-result))
                  "inspect-object did not return isError")
              (ok (equal "hash-table" (gethash "kind" inspect-result))
                  "inspected kind is hash-table")
              (ok (gethash "test" inspect-result)
                  "inspect result has test field")
              (let ((entries (gethash "entries" inspect-result)))
                (ok (vectorp entries) "entries is a vector")
                (ok (= 1 (length entries))
                    "entries has 1 entry")))))))))

;;; ---------------------------------------------------------------------------
;;; Worker entry point tests (src/worker/main.lisp)
;;; ---------------------------------------------------------------------------

(deftest worker-handshake-json-format
  (testing "handshake output is valid JSON with required keys"
    (let* ((output (with-output-to-string (s)
                     (cl-mcp/src/worker/main::%output-handshake
                      12345 4005 s)))
           (parsed (yason:parse output)))
      (ok (integerp (gethash "tcp_port" parsed))
          "tcp_port is an integer")
      (ok (= 12345 (gethash "tcp_port" parsed))
          "tcp_port matches supplied value")
      (ok (integerp (gethash "swank_port" parsed))
          "swank_port is an integer when supplied")
      (ok (= 4005 (gethash "swank_port" parsed))
          "swank_port matches supplied value")
      (ok (integerp (gethash "pid" parsed))
          "pid is an integer")
      (ok (plusp (gethash "pid" parsed))
          "pid is positive"))))

(deftest worker-handshake-null-swank-port
  (testing "handshake output has null swank_port when Swank unavailable"
    (let* ((output (with-output-to-string (s)
                     (cl-mcp/src/worker/main::%output-handshake
                      9999 nil s)))
           (parsed (yason:parse output)))
      (ok (= 9999 (gethash "tcp_port" parsed))
          "tcp_port matches supplied value")
      (ok (null (gethash "swank_port" parsed))
          "swank_port is null when nil supplied")
      (ok (integerp (gethash "pid" parsed))
          "pid is present"))))

(deftest worker-handshake-ends-with-newline
  (testing "handshake output ends with a newline for line-based reading"
    (let ((output (with-output-to-string (s)
                    (cl-mcp/src/worker/main::%output-handshake
                     8080 nil s))))
      (ok (char= #\Newline (char output (1- (length output))))
          "output ends with newline")
      ;; Verify it's exactly one line
      (ok (= 1 (count #\Newline output))
          "output contains exactly one newline"))))

(deftest worker-start-creates-server-and-handshakes
  (testing "start creates a server, outputs handshake, and accepts connections"
    (if (not (socket-available-p))
        (skip "socket unavailable")
        ;; We cannot call start directly because it blocks in
        ;; start-accept-loop.  Instead, verify the components work
        ;; together: create server, register handlers, output
        ;; handshake, then connect and ping.
        (let* ((server (%make-authenticated-server))
               (tcp-port (server-port server))
               (handshake-output
                 (with-output-to-string (s)
                   (cl-mcp/src/worker/main::%output-handshake
                    tcp-port nil s)))
               (parsed (yason:parse handshake-output)))
          (register-all-handlers server)
          (unwind-protect
               (progn
                 ;; Verify handshake contains the right port
                 (ok (= tcp-port (gethash "tcp_port" parsed))
                     "handshake tcp_port matches server port")
                 ;; Start accept loop in background and connect
                 (let ((thread (bordeaux-threads:make-thread
                                (lambda () (start-accept-loop server))
                                :name "test-start-accept")))
                   (declare (ignore thread))
                   (sleep 0.1)
                   (let ((socket (usocket:socket-connect
                                  "127.0.0.1" tcp-port
                                  :element-type 'character)))
                     (unwind-protect
                          (let ((stream (usocket:socket-stream socket)))
                            (write-line
                             "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"worker/ping\"}"
                             stream)
                            (force-output stream)
                            (let* ((line (read-line stream))
                                   (response (yason:parse line)))
                              (ok (gethash "pong"
                                           (gethash "result" response))
                                  "server responds to ping after handshake setup")))
                       (ignore-errors (usocket:socket-close socket))))))
            (stop-server server))))))

(deftest worker-setup-project-root-from-env
  (testing "setup-project-root reads MCP_PROJECT_ROOT and sets *project-root*"
    (let ((cl-mcp/src/project-root:*project-root* nil))
      ;; Save and restore the environment variable
      (let ((prev-env (uiop/os:getenv "MCP_PROJECT_ROOT")))
        (unwind-protect
             (progn
               (setf (uiop/os:getenv "MCP_PROJECT_ROOT") "/tmp")
               (let ((result
                       (cl-mcp/src/worker/main::%setup-project-root)))
                 (ok result "setup-project-root returns a pathname")
                 (ok cl-mcp/src/project-root:*project-root*
                     "*project-root* is set")))
          ;; Restore
          (if prev-env
              (setf (uiop/os:getenv "MCP_PROJECT_ROOT") prev-env)
              (setf (uiop/os:getenv "MCP_PROJECT_ROOT") "")))))))

;;; ---------------------------------------------------------------------------
;;; Authentication gate tests (Issue #1, Critical)
;;; ---------------------------------------------------------------------------

(deftest worker-auth-rejects-unauthenticated
  (testing "with MCP_WORKER_SECRET set, non-auth requests are rejected"
    (let ((prev (let ((v (uiop/os:getenv "MCP_WORKER_SECRET")))
                  (when (and v (plusp (length v))) v))))
      (unwind-protect
           (progn
             (setf (uiop/os:getenv "MCP_WORKER_SECRET") "test-secret-42")
             (with-handler-server (stream)
               (let ((params (make-hash-table :test 'equal)))
                 (setf (gethash "code" params) "(+ 1 2)"
                       (gethash "package" params) "CL-USER")
                 (let* ((response (%send-and-receive
                                   stream 200 "worker/eval" params))
                        (err (gethash "error" response)))
                   (ok err "response has error")
                   (ok (equal (gethash "code" err) -32600)
                       "error code is -32600")
                   (ok (search "Not authenticated"
                               (gethash "message" err))
                       "error message mentions authentication")))))
        (%restore-env "MCP_WORKER_SECRET" prev)))))

(deftest worker-auth-rejects-wrong-secret
  (testing "worker/authenticate with wrong secret returns error"
    (let ((prev (let ((v (uiop/os:getenv "MCP_WORKER_SECRET")))
                  (when (and v (plusp (length v))) v))))
      (unwind-protect
           (progn
             (setf (uiop/os:getenv "MCP_WORKER_SECRET") "correct-secret")
             (with-handler-server (stream)
               (let ((params (make-hash-table :test 'equal)))
                 (setf (gethash "secret" params) "wrong-secret")
                 (let* ((response (%send-and-receive
                                   stream 201 "worker/authenticate"
                                   params))
                        (err (gethash "error" response)))
                   (ok err "response has error")
                   (ok (equal (gethash "code" err) -32600)
                       "error code is -32600")
                   (ok (search "Authentication failed"
                               (gethash "message" err))
                       "error message says authentication failed")))))
        (%restore-env "MCP_WORKER_SECRET" prev)))))

(deftest worker-auth-accepts-correct-secret
  (testing "worker/authenticate with correct secret then eval succeeds"
    (let ((prev (let ((v (uiop/os:getenv "MCP_WORKER_SECRET")))
                  (when (and v (plusp (length v))) v))))
      (unwind-protect
           (progn
             (setf (uiop/os:getenv "MCP_WORKER_SECRET") "the-secret")
             (with-handler-server (stream)
               ;; Step 1: authenticate
               (let ((auth-params (make-hash-table :test 'equal)))
                 (setf (gethash "secret" auth-params) "the-secret")
                 (let* ((auth-resp (%send-and-receive
                                    stream 202 "worker/authenticate"
                                    auth-params))
                        (auth-result (%result-of auth-resp)))
                   (ok auth-result "auth response has result")
                   (ok (gethash "authenticated" auth-result)
                       "authenticated is true")))
               ;; Step 2: now eval should work
               (let ((eval-params (make-hash-table :test 'equal)))
                 (setf (gethash "code" eval-params) "(+ 10 20)"
                       (gethash "package" eval-params) "CL-USER")
                 (let* ((eval-resp (%send-and-receive
                                    stream 203 "worker/eval" eval-params))
                        (eval-result (%result-of eval-resp)))
                   (ok eval-result "eval response has result")
                   (ok (gethash "content" eval-result)
                       "eval result has content")))))
        (%restore-env "MCP_WORKER_SECRET" prev)))))

(deftest worker-auth-auto-when-no-secret
  (testing "without MCP_WORKER_SECRET, requests work without auth"
    (let ((prev (let ((v (uiop/os:getenv "MCP_WORKER_SECRET")))
                  (when (and v (plusp (length v))) v))))
      (unwind-protect
           (progn
             (sb-posix:unsetenv "MCP_WORKER_SECRET")
             (with-handler-server (stream)
               (let ((params (make-hash-table :test 'equal)))
                 (setf (gethash "code" params) "(+ 3 4)"
                       (gethash "package" params) "CL-USER")
                 (let* ((response (%send-and-receive
                                   stream 204 "worker/eval" params))
                        (result (%result-of response)))
                   (ok result "response has result without auth")
                   (ok (gethash "content" result)
                       "result has content")))))
        (%restore-env "MCP_WORKER_SECRET" prev)))))

;;; ---------------------------------------------------------------------------
;;; Missing handler coverage tests (Issue #6, Major)
;;; ---------------------------------------------------------------------------

(deftest worker-load-system-returns-result
  (testing "worker/load-system with a known system returns content"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "system" params) "cl-mcp")
        (let* ((response (%send-and-receive
                          stream 300 "worker/load-system" params))
               (result (%result-of response)))
          (ok result "response has result")
          (ok (gethash "content" result)
              "result has content field"))))))

(deftest worker-reports-the-loaded-system-definition
  (with-handler-server (stream :authenticated t)
    ;; The handler thread sees the server default, outside the test's bindings.
    (let* ((root (sb-ext:symbol-global-value '*project-root*))
           (asd (truename (asdf:system-source-file "cl-mcp")))
           (expected (uiop:native-namestring asd))
           (location (cond ((null root) "no-root")
                           ((uiop:subpathp asd (truename root)) "project")
                           (t "external")))
           (params (make-hash-table :test 'equal)))
      (loop for method in '("worker/load-system" "worker/run-tests")
            for name in '("cl-mcp" "cl-mcp/tests/utils/strings-test")
            for id from 300
            do (setf (gethash "system" params) name)
               (let* ((reply (%send-and-receive stream id method params))
                      (result (%result-of reply)))
                 (ok (equal expected (gethash "resolved_asd" result)))
                 (ok (equal location (gethash "asd_location" result)))
                 (ok (search expected (gethash "text" (elt (gethash "content" result) 0)))))))))

(deftest worker-run-tests-requires-system
  (testing "worker/run-tests without system param returns error"
    (with-handler-server (stream :authenticated t)
      (let* ((params (make-hash-table :test 'equal))
             (response (%send-and-receive
                        stream 301 "worker/run-tests" params))
             (err (gethash "error" response)))
        (ok err "response has error when system is missing")))))

(deftest worker-discovers-and-selects-tests
  (with-handler-server (stream :authenticated t)
    (let ((params (make-hash-table :test 'equal))
          (system "cl-mcp/tests/utils/strings-test"))
      (setf (gethash "system" params) system
            (gethash "discover_only" params) t)
      (let* ((report (%result-of (%send-and-receive stream 302 "worker/run-tests" params)))
             (names (gethash "tests" report)))
        (ok (equal "discovered" (gethash "verdict" report)))
        (ok (equal system (gethash "system" report)))
        (ok (equal "rove" (gethash "framework" report)))
        (ok (plusp (length names)))
        (when (plusp (length names))
          (remhash "discover_only" params)
          (setf (gethash "test" params) (elt names 0))
          (let ((run (%result-of (%send-and-receive stream 303 "worker/run-tests" params))))
            (ok (equal "pass" (gethash "verdict" run)))
            (ok (= 1 (gethash "passed" run)))))))))

(deftest worker-code-find-references-returns-result
  (testing "worker/code-find-references with cl:car returns result"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "symbol" params) "cl:car"
              (gethash "project_only" params) nil)
        (let* ((response (%send-and-receive
                          stream 302 "worker/code-find-references" params))
               (result (%result-of response)))
          ;; Accept either a result (xref data available) or a JSON-RPC error
          ;; (xref data unavailable in some CI environments).
          ;; The key invariant: the handler processes the request without crash.
          (ok (or result (gethash "error" response))
              "response has result or error for code-find-references")
          (when result
            (ok (gethash "count" result)
                "result has count field")))))))

(deftest worker-clos-describe-returns-the-report
  (testing "worker/clos-describe returns the report, which the parent renders"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "symbol" params) "cl:print-object"
              (gethash "limit" params) 1)
        (let* ((response (%send-and-receive stream 420 "worker/clos-describe" params))
               (result (%result-of response))
               (gfs (gethash "generic_functions" result)))
          (ok (equal "found" (gethash "symbol_status" result)))
          (ok (= 1 (length gfs)))
          (ok (= 1 (length (gethash "methods" (elt gfs 0)))))
          (ok (not (nth-value 1 (gethash "content" result))) "no content text yet")))))
  (testing "worker/clos-describe needs a symbol"
    (with-handler-server (stream :authenticated t)
      (let ((response (%send-and-receive stream 421 "worker/clos-describe"
                                         (make-hash-table :test 'equal))))
        (ok (gethash "error" response))))))

(deftest worker-clos-verify-source-judges-entries-over-json
  (testing "worker/clos-verify-source resolves a matching defgeneric name over the wire"
    (with-handler-server (stream :authenticated t)
      (let ((name-identity (make-hash-table :test 'equal))
            (identity (make-hash-table :test 'equal))
            (head (make-hash-table :test 'equal))
            (name-token (make-hash-table :test 'equal))
            (candidate (make-hash-table :test 'equal))
            (entry (make-hash-table :test 'equal))
            (params (make-hash-table :test 'equal)))
        (setf (gethash "package" name-identity) "COMMON-LISP"
              (gethash "name" name-identity) "CAR")
        (setf (gethash "kind" identity) "generic-function"
              (gethash "generic_function" identity) name-identity)
        (setf (gethash "token" head) "defgeneric" (gethash "in_package" head) "CL-USER")
        (setf (gethash "token" name-token) "car" (gethash "in_package" name-token) "CL-USER")
        (setf (gethash "kind" candidate) "defgeneric"
              (gethash "head" candidate) head
              (gethash "name" candidate) name-token
              (gethash "methods" candidate) (vector))
        (setf (gethash "id" entry) "w1"
              (gethash "identity" entry) identity
              (gethash "candidates" entry) (vector candidate))
        (setf (gethash "entries" params) (vector entry))
        (let* ((response (%send-and-receive stream 500 "worker/clos-verify-source" params))
               (result (%result-of response))
               (results (coerce (gethash "results" result) 'list)))
          (ok (= 1 (length results)))
          (ok (equal "w1" (gethash "id" (first results))))
          (ok (equal "matched" (gethash "status" (first results))))
          (ok (= 0 (gethash "candidate_index" (first results)))))))))

(deftest worker-code-find-references-resolves-scan-sites
  (testing "worker/code-find-references resolves the sites the parent scanned"
    (with-handler-server (stream :authenticated t)
      (let ((site (make-hash-table :test 'equal))
            (form (make-hash-table :test 'equal))
            (scan (make-hash-table :test 'equal))
            (params (make-hash-table :test 'equal)))
        (setf (gethash "line" site) 3
              (gethash "column" site) 5
              (gethash "kind" site) "call"
              (gethash "token" site) "car"
              (gethash "context" site) "(car x)"
              (gethash "shadowed_by" site) nil)
        (setf (gethash "path" form) "virtual.lisp"
              (gethash "abs_path" form) "/virtual/virtual.lisp"
              (gethash "index" form) 0
              (gethash "start_line" form) 1
              (gethash "end_line" form) 4
              (gethash "form_type" form) "defun"
              (gethash "form_name" form) "virtual"
              (gethash "test_name" form) nil
              (gethash "test_framework" form) nil
              (gethash "in_package" form) "COMMON-LISP-USER"
              (gethash "context" form) "(defun virtual (x)"
              (gethash "sites" form) (vector site))
        (setf (gethash "target_name" scan) "CAR"
              (gethash "root" scan) "/virtual/"
              (gethash "files_scanned" scan) 1
              (gethash "files_matched" scan) 1
              (gethash "forms" scan) (vector form)
              (gethash "parse_failures" scan) (vector)
              (gethash "truncated_at" scan) nil
              (gethash "skipped_reason" scan) nil)
        (setf (gethash "symbol" params) "cl:car"
              (gethash "project_only" params) t
              (gethash "limit" params) 100000
              (gethash "scan" params) scan)
        (let* ((response (%send-and-receive stream 303 "worker/code-find-references" params))
               (result (%result-of response)))
          (ok result "handler returns a result")
          (when result
            (let ((ref (find "virtual" (coerce (gethash "refs" result) 'list)
                             :key (lambda (r) (gethash "form_name" r)) :test #'equal)))
              (ok ref "the scanned form survives the JSON round trip and is resolved")
              (when ref
                (ok (equal "source" (gethash "origin" ref)))
                (ok (= 3 (gethash "line" (elt (gethash "call_sites" ref) 0))))))))))))

(deftest worker-code-find-references-null-limit-keeps-every-reference
  (testing "a null limit, which the parent sends, keeps every reference"
    (with-handler-server (stream :authenticated t)
      (let ((params (make-hash-table :test 'equal)))
        (setf (gethash "symbol" params) "cl-mcp/src/log:log-event"
              (gethash "project_only" params) nil
              (gethash "limit" params) nil)
        (let* ((response (%send-and-receive stream 304 "worker/code-find-references" params))
               (result (%result-of response)))
          (ok result "handler returns a result")
          (when result
            (ok (= (gethash "count" result) (length (gethash "refs" result)))
                "no reference is cut")
            (ok (< 50 (gethash "count" result))
                "more than the default limit of 50 came back")
            (ok (every (lambda (ref) (stringp (gethash "abs_path" ref)))
                       (coerce (gethash "refs" result) 'list))
                "each reference names its file absolutely")
            (ok (null (gethash "content" result))
                "no text is rendered for a list the parent will cut and render")))))))

;;; ---------------------------------------------------------------------------
;;; Handshake parser noise tolerance tests (Issue #9, Major)
;;; ---------------------------------------------------------------------------

(deftest handshake-parser-skips-noise-lines
  (testing "%parse-handshake-from-stream skips non-JSON noise"
    (let* ((input (format nil "~{~A~%~}"
                          '("WARNING: loading system"
                            "some compiler output"
                            "{\"tcp_port\": 9999, \"swank_port\": null, \"pid\": 42}")))
           (stream (make-string-input-stream input)))
      (multiple-value-bind (tcp-port swank-port pid)
          (cl-mcp/src/worker-client::%parse-handshake-from-stream stream)
        (ok (equal tcp-port 9999) "tcp-port is 9999")
        (ok (null swank-port) "swank-port is nil for null")
        (ok (equal pid 42) "pid is 42")))))

(deftest handshake-parser-signals-on-eof
  (testing "%parse-handshake-from-stream signals on premature EOF"
    (let* ((input (format nil "~{~A~%~}"
                          '("not json at all"
                            "still not json")))
           (stream (make-string-input-stream input))
           (got-error nil))
      (handler-case
          (cl-mcp/src/worker-client::%parse-handshake-from-stream stream)
        (worker-spawn-failed () (setf got-error t)))
      (ok got-error
          "signals worker-spawn-failed on EOF without handshake"))))

;;; ---------------------------------------------------------------------------
;;; Root rejection test (Issue #12, Major)
;;; ---------------------------------------------------------------------------

(deftest worker-set-project-root-rejects-filesystem-root
  (testing "worker/set-project-root rejects / unless it is the configured root"
    (let ((previous (uiop:getenv "MCP_PROJECT_ROOT")))
      (unwind-protect
           (progn
             (sb-posix:unsetenv "MCP_PROJECT_ROOT")
             (with-handler-server (stream :authenticated t)
               (let ((params (make-hash-table :test 'equal)))
                 (setf (gethash "path" params) "/")
                 (let* ((response (%send-and-receive
                                   stream 400 "worker/set-project-root" params))
                        (err (gethash "error" response)))
                   (ok err "response has error for filesystem root")
                   (ok (and err (search "too broad" (gethash "message" err)))
                       "error mentions too broad")))))
        (%restore-env "MCP_PROJECT_ROOT" previous)))))

(deftest handshake-output-uses-nil-not-keyword-null
  (testing "handshake JSON uses nil (not :null) for absent swank_port — works on all YASON versions"
    (let ((raw (with-output-to-string (s)
                 (cl-mcp/src/worker/main::%output-handshake 5000 nil s))))
      ;; Raw JSON must contain "swank_port":null (lowercase)
      (ok (search "\"swank_port\":null" raw)
          "raw JSON contains swank_port:null")
      ;; If YASON encoded :null as a string it would produce ":null" (with quotes).
      ;; Verify there is no quoted \":null\" string literal in the output.
      (ok (not (search "\":null\"" raw))
          "raw JSON does not contain quoted \":null\" string literal"))))

(deftest handshake-parser-accepts-integer-swank-port
  (testing "%parse-handshake-from-stream returns integer swank_port when present"
    (let* ((input (format nil "{\"tcp_port\":8080,\"swank_port\":4005,\"pid\":99}~%"))
           (stream (make-string-input-stream input)))
      (multiple-value-bind (tcp-port swank-port pid)
          (cl-mcp/src/worker-client::%parse-handshake-from-stream stream)
        (ok (= 8080 tcp-port) "tcp-port is 8080")
        (ok (= 4005 swank-port) "swank-port is 4005")
        (ok (= 99 pid) "pid is 99")))))

(deftest handshake-parser-returns-nil-for-null-swank-port
  (testing "%parse-handshake-from-stream returns NIL for null swank_port"
    (let* ((input (format nil "{\"tcp_port\":8080,\"swank_port\":null,\"pid\":99}~%"))
           (stream (make-string-input-stream input)))
      (multiple-value-bind (tcp-port swank-port pid)
          (cl-mcp/src/worker-client::%parse-handshake-from-stream stream)
        (ok (= 8080 tcp-port) "tcp-port parsed")
        (ok (null swank-port) "swank-port is NIL for JSON null")
        (ok (= 99 pid) "pid parsed")))))

(deftest handshake-parser-returns-nil-for-missing-swank-port
  (testing "%parse-handshake-from-stream returns NIL when swank_port key is absent"
    (let* ((input (format nil "{\"tcp_port\":8080,\"pid\":99}~%"))
           (stream (make-string-input-stream input)))
      (multiple-value-bind (tcp-port swank-port pid)
          (cl-mcp/src/worker-client::%parse-handshake-from-stream stream)
        (ok (= 8080 tcp-port) "tcp-port parsed")
        (ok (null swank-port) "swank-port is NIL when key absent")
        (ok (= 99 pid) "pid parsed")))))

;;; ---------------------------------------------------------------------------
;;; Docker PID 1 fix tests (MCP_PARENT_PID injection via %build-environment)
;;; ---------------------------------------------------------------------------

(deftest worker-build-env-includes-parent-pid
  (testing "%build-environment injects MCP_PARENT_PID set to the current process PID"
    (let* ((env (cl-mcp/src/worker-client::%build-environment "test-secret" 99))
           (expected (format nil "MCP_PARENT_PID=~A" (sb-posix:getpid)))
           (found (find expected env :test #'string=)))
      (ok found "env list contains MCP_PARENT_PID=<current-pid>"))))

(deftest worker-build-env-strips-inherited-parent-pid
  (testing "%build-environment replaces any inherited MCP_PARENT_PID with the current PID"
    (let ((prev (uiop/os:getenv "MCP_PARENT_PID")))
      (unwind-protect
           (progn
             ;; Simulate a stale/inherited MCP_PARENT_PID (e.g. nested invocation)
             (setf (uiop/os:getenv "MCP_PARENT_PID") "99999")
             (let* ((env (cl-mcp/src/worker-client::%build-environment "s" 1))
                    (expected (format nil "MCP_PARENT_PID=~A" (sb-posix:getpid)))
                    (found (find expected env :test #'string=))
                    (stale (find "MCP_PARENT_PID=99999" env :test #'string=)))
               (ok found "env contains MCP_PARENT_PID=<current-pid>")
               (ok (not stale)
                   "inherited MCP_PARENT_PID=99999 is stripped from env")))
        (%restore-env "MCP_PARENT_PID" prev)))))

(deftest worker-build-env-carries-the-installed-method-catalog
  (let* ((variable "MCP_WORKER_METHOD_SYSTEMS")
         (previous (uiop:getenv variable))
         (prefix (concatenate 'string variable "=")))
    (unwind-protect
         (progn
           (setf (uiop:getenv variable) "{\"unregistered\":\"unregistered/system\"}")
           (let* ((entries (remove-if-not
                            (lambda (entry) (uiop:string-prefix-p prefix entry))
                            (cl-mcp/src/worker-client::%build-environment "secret" 1)))
                  (catalog (yason:parse (subseq (first entries) (length prefix)))))
             (ok (= 1 (length entries)))
             (ok (equal "cl-mcp/ext/cl-spec/worker" (gethash "worker/spec-list" catalog)))
             (ok (null (gethash "unregistered" catalog)))))
      (%restore-env variable previous))))

(deftest worker-build-env-inherits-parent-env
  (testing "%build-environment inherits parent env vars (local-only tool)"
    (let ((prev-fake (uiop/os:getenv "FAKE_API_KEY_FOR_TEST")))
      (unwind-protect
          (progn
            (setf (uiop/os:getenv "FAKE_API_KEY_FOR_TEST") "super-secret-123")
            (let ((env (cl-mcp/src/worker-client::%build-environment "sec" "id1")))
              ;; MCP vars should be present
              (ok (find-if (lambda (s) (search "MCP_WORKER_SECRET=sec" s)) env)
                  "MCP_WORKER_SECRET is set")
              (ok (find-if (lambda (s) (search "MCP_WORKER_ID=id1" s)) env)
                  "MCP_WORKER_ID is set")
              (ok (find-if (lambda (s) (search "MCP_NO_WORKER_POOL=1" s)) env)
                  "MCP_NO_WORKER_POOL is set")
              ;; PATH should be present (inherited)
              (ok (find-if (lambda (s)
                             (and (>= (length s) 5)
                                  (string= "PATH=" s :end2 5)))
                           env)
                  "PATH is inherited")
              ;; Parent env vars ARE inherited (this is a local-only tool)
              (ok (find-if (lambda (s)
                              (search "FAKE_API_KEY_FOR_TEST" s))
                            env)
                  "Parent env var is inherited (local-only tool)")
              ;; Denylisted vars should NOT appear as inherited duplicates
              (ok (not (find-if (lambda (s)
                                  (search "MCP_LOG_FILE=" s))
                                env))
                  "MCP_LOG_FILE is excluded (denylisted)")))
        (%restore-env "FAKE_API_KEY_FOR_TEST" prev-fake)))))

;;; ---------------------------------------------------------------------------
;;; Worker SBCL launch args — sb-posix preload (regression for issue where
;;; bare-SBCL worker FASL load failed because nothing in the worker's ASDF
;;; dep graph pulled in sb-posix transitively)
;;; ---------------------------------------------------------------------------

(deftest worker-build-sbcl-args-requires-sb-posix
  (testing "%build-sbcl-args injects --eval (require :sb-posix) before loading cl-mcp"
    (let* ((args (cl-mcp/src/worker-client::%build-sbcl-args))
           (require-pos
             (position-if
              (lambda (s)
                (and (stringp s) (search "(require :sb-posix)" s)))
              args))
           (load-pos
             (position-if
              (lambda (s)
                (and (stringp s)
                     (search "(asdf:load-system :cl-mcp/worker)" s)))
              args)))
      (ok require-pos
          "(require :sb-posix) appears in args")
      (ok load-pos
          "asdf:load-system call appears in args")
      (ok (and require-pos load-pos (< require-pos load-pos))
          "(require :sb-posix) is positioned before asdf:load-system"))))

;;; ---------------------------------------------------------------------------
;;; Spawn failure stderr capture — without this, "Worker closed stdout before
;;; handshake" failures arrive with no diagnostic context.
;;; ---------------------------------------------------------------------------

(defun %write-fake-sbcl (relative-path stderr-message)
  "Write an executable shell script to RELATIVE-PATH (under project root)
that prints STDERR-MESSAGE on stderr and exits 1.  Used to simulate a
child process that dies before emitting a handshake.  Returns the
absolute pathname namestring of the written script.

Uses cl-mcp/src/fs:fs-write-file (required wrapper for filesystem
writes) rather than raw with-open-file."
  (let ((script (format nil "#!/bin/sh~%printf '%s' ~S 1>&2~%exit 1~%"
                        stderr-message)))
    (fs-write-file relative-path script)
    (let ((abs (namestring (merge-pathnames relative-path *project-root*))))
      (sb-posix:chmod abs #o755)
      abs)))

(defun %make-process-worker (id script)
  "A WORKER whose process is `sh -c SCRIPT' with stderr as a stream."
  (cl-mcp/src/worker-client::make-worker
   :id id :state :bound :session-id (format nil "tail-~A" id)
   :process-info (sb-ext:run-program "/bin/sh" (list "-c" script)
                                     :output nil :error :stream :wait nil)))

(defun %start-quiet-drain (worker)
  "Start WORKER's stderr drain with what it forwards to the log discarded.
The drain is a thread of its own and does not see a binding of *LOG-STREAM* made
by the test's thread. Without this, the fatal messages a fixture writes would
reach the real stderr of the process running the suite."
  (let ((bordeaux-threads:*default-special-bindings*
          (acons 'cl-mcp/src/log:*log-stream* '(make-broadcast-stream)
                 bordeaux-threads:*default-special-bindings*)))
    (cl-mcp/src/worker-client::%start-stderr-drain worker)))

(defun %text-of-a-death (id state script)
  "Return the proxy error text when a worker in STATE has run SCRIPT and exited
before its death is recorded."
  (let* ((worker (%make-process-worker id script))
         (session (cl-mcp/src/worker-client::worker-session-id worker))
         (cl-mcp/src/log:*log-stream* (make-broadcast-stream))
         (cl-mcp/src/proxy::*current-session-id* session)
         (cl-mcp/src/proxy::%cached-get-or-assign%
           (lambda (session) (declare (ignore session)) worker))
         (cl-mcp/src/proxy::%cached-worker-rpc%
           (lambda (w &rest args)
             (declare (ignore args))
             (%start-quiet-drain w)
             (sb-ext:process-wait (cl-mcp/src/worker-client::worker-process-info w))
             (cl-mcp/src/worker-client::%mark-worker-crashed w "eof")
             (error 'cl-mcp/src/worker-client:worker-crashed :worker w :reason "eof")))
         (cl-mcp/src/proxy::%cached-worker-crashed-sym%
           'cl-mcp/src/worker-client:worker-crashed)
         (cl-mcp/src/proxy::%cached-worker-crashed-reason%
           #'cl-mcp/src/worker-client:worker-crashed-reason))
    (declare (ignorable cl-mcp/src/proxy::%cached-get-or-assign%
                        cl-mcp/src/proxy::%cached-worker-rpc%
                        cl-mcp/src/proxy::%cached-worker-crashed-sym%
                        cl-mcp/src/proxy::%cached-worker-crashed-reason%))
    (setf (cl-mcp/src/worker-client::worker-state worker) state)
    (unwind-protect
         (let ((result (cl-mcp/src/proxy:proxy-to-worker "tail-probe" "repl-eval" nil)))
           (gethash "text" (aref (gethash "content" result) 0)))
      (cl-mcp/src/worker-client:kill-worker worker)
      (cl-mcp/src/reset-events:discard-session-resets session))))

(defun %occurrences (needle text)
  "How many times NEEDLE occurs in TEXT, not counting overlaps."
  (loop with start = 0
        for at = (search needle text :start2 start)
        while at
        count t
        do (setf start (+ at (length needle)))))

(deftest worker-crash-diagnostic-is-safe-and-unique
  (let ((script (concatenate 'string
                             "echo 'Authorization: Bearer private-example' >&2; "
                             "echo 'Heap exhausted, game over.' >&2; "
                             "i=0; while [ $i -lt 35 ]; do "
                             "echo \"  $i: fp=0x1 pc=0x2 private-frame\" >&2; "
                             "i=$((i+1)); done; exit 1")))
    (dolist (state '(:bound :standby))
      (let ((text (%text-of-a-death -26 state script)))
        (ok (= 1 (%occurrences "SBCL reported heap exhaustion" text)) text)
        (ok (not (search "private-" text)))
        (ok (not (search "Authorization" text))))))
  (testing "unknown output and lookalikes never become part of a crash notice"
    (let ((text (%text-of-a-death
                 -27 :bound
                 "echo 'private-data: Heap exhausted, game over.' >&2; exit 1")))
      (ok (search "stopped unexpectedly" text))
      (ok (not (search "private-data" text)))
      (ok (not (search "heap exhaustion" text)))))
  (testing "the wording for a heap that runs out during a collection starts its line"
    (let ((text (%text-of-a-death
                 -35 :bound
                 (concatenate 'string
                              "echo 'Heap exhausted during garbage collection: "
                              "private-count bytes available, 16 requested.' >&2; exit 1"))))
      (ok (= 1 (%occurrences "SBCL reported heap exhaustion" text)) text)
      (ok (not (search "private-count" text))))
    (let ((text (%text-of-a-death
                 -35 :bound
                 (concatenate 'string
                              "echo 'private-data: Heap exhausted during garbage collection: "
                              "0 bytes available, 16 requested.' >&2; exit 1"))))
      (ok (search "stopped unexpectedly" text))
      (ok (not (search "heap exhaustion" text))))))

(deftest worker-crash-diagnostics-expire-and-drop-variable-text
  (let ((text (%text-of-a-death
               -28 :bound
               "echo 'Control stack exhausted, fault: private-address' >&2; exit 1")))
    (ok (search "SBCL reported control stack exhaustion" text))
    (ok (not (search "private-address" text))))
  (let ((text (%text-of-a-death
               -29 :bound (concatenate 'string
                                       "echo 'Heap exhausted, game over.' >&2; "
                                       "i=0; while [ $i -lt 20 ]; do "
                                       "echo private-data >&2; i=$((i+1)); done; exit 1"))))
    (ok (not (search "private-data" text)))
    (ok (not (search "heap exhaustion" text)))))

(deftest worker-crash-diagnostic-covers-every-control-stack-wording
  (testing "each fatal message SBCL prints on a guard page fault names stack exhaustion"
    (dolist (line '("Control stack exhausted with gc_active_p, fault: private-address, PC: 0x1"
                    "Control stack exhausted while pseudo-atomic, fault: private-address, PC: 0x1"
                    "control_stack_guard_page_protected not NIL"
                    "control_stack_guard_page_protected NIL"))
      (let ((text (%text-of-a-death
                   -33 :bound
                   (format nil "echo 'fatal error encountered in SBCL pid 1 tid 2:' >&2; ~
                                echo '~A' >&2; exit 1"
                           line))))
        (ok (= 1 (%occurrences "SBCL reported control stack exhaustion" text))
            (format nil "~A: ~A" line text))
        (ok (not (search "private-address" text)))
        (ok (not (search "guard_page" text))))))
  (testing "text around one of those messages leaves the death unclassified"
    (dolist (line '("private-data: control_stack_guard_page_protected not NIL"
                    "control_stack_guard_page_protected not NIL private-data"
                    "private-data: control_stack_guard_page_protected NIL"
                    "control_stack_guard_page_protected NIL private-data"
                    "private-data: Control stack exhausted, fault: 0x1"
                    "private-data: Control stack exhausted with gc_active_p, fault: 0x1"
                    "private-data: Control stack exhausted while pseudo-atomic, fault: 0x1"
                    ;; What a recoverable exhaustion says, as a Lisp condition.
                    "Control stack exhausted (no more space for function call frames)."))
      (let ((text (%text-of-a-death -34 :bound (format nil "echo '~A' >&2; exit 1" line))))
        (ok (search "stopped unexpectedly" text))
        (ok (not (search "private-data" text)))
        (ok (not (search "control stack exhaustion" text)) line)))))

(defun %observe-worker-eof (script &optional decision)
  "Return the reset notice and elapsed time for a child whose socket just closed."
  (let* ((worker (%make-process-worker -31 script))
         (session (cl-mcp/src/worker-client:worker-session-id worker)))
    (unwind-protect
         (progn
           (%start-quiet-drain worker)
           (when decision
             (cl-mcp/src/worker-client:record-worker-termination worker decision))
           (let ((start (get-internal-real-time)))
             (cl-mcp/src/worker-client::%mark-worker-crashed worker "eof")
             (values (cl-mcp/src/proxy:reset-notice
                      (cl-mcp/src/reset-events:claim-session-resets session))
                     (/ (- (get-internal-real-time) start)
                        (float internal-time-units-per-second)))))
      (cl-mcp/src/worker-client:kill-worker worker)
      (cl-mcp/src/reset-events:discard-session-resets session))))

(deftest monitor-refresh-keeps-recorded-exhaustion
  (loop for (line phrase reason)
          in '(("Control stack exhausted, fault: 0x1" "control stack exhaustion" "process-died")
               ("Heap exhausted, game over." "heap exhaustion" "stream-error"))
        do (let* ((session "monitor-expiring-tag")
                  (worker (cl-mcp/src/worker-client:make-worker
                           :id -48 :state :bound :session-id session
                           :last-crash-reason reason))
                  (remaining (cl-mcp/src/worker-client::%observe-stderr-line worker line 0)))
             (unwind-protect
                  (progn
                    (cl-mcp/src/worker-client:record-worker-termination
                     worker :crashed :reason reason)
                    ;; Noise ages the reader's tag out after the death was recorded.
                    (loop repeat 21
                          do (setf remaining (cl-mcp/src/worker-client::%observe-stderr-line
                                              worker "debugger noise" remaining)))
                    (ok (null (cl-mcp/src/worker-client::worker-diagnostic worker)))
                    (cl-mcp/src/worker-client::%remember-stderr-line worker "late marker")
                    (cl-mcp/src/worker-client::%refresh-monitor-stderr worker)
                    (let ((events (cl-mcp/src/reset-events:claim-session-resets session)))
                      (ok (search phrase (cl-mcp/src/proxy:reset-notice events)))
                      (ok (equal "late marker"
                                 (cl-mcp/src/worker-client:take-monitor-stderr events session)))))
               (cl-mcp/src/reset-events:discard-session-resets session)))))

(defclass monitor-first-input (sb-gray:fundamental-character-input-stream)
  ((worker :initarg :worker)
   (stream-error-p :initarg :stream-error-p)))

(defmethod sb-gray:stream-read-char ((stream monitor-first-input))
  ;; The request is on the wire. The monitor observes process exit before
  ;; the RPC learns of the broken connection or the reader drains stderr.
  (with-slots (worker stream-error-p) stream
    (sb-ext:process-wait (cl-mcp/src/worker-client:worker-process-info worker))
    (setf (cl-mcp/src/worker-client::worker-last-crash-reason worker) "process-died")
    (cl-mcp/src/worker-client:record-worker-termination worker :crashed :reason "process-died")
    (setf (cl-mcp/src/worker-client:worker-state worker) :crashed)
    (%start-quiet-drain worker)
    (if stream-error-p (error 'stream-error :stream stream) :eof)))

(deftest worker-rpc-drains-stderr-after-monitor-records-crash
  (cl-mcp/src/proxy::%ensure-cached-bindings)
  (dolist (stream-error-p '(nil t))
    (let* ((script "(sleep 0.25; echo 'Heap exhausted, game over.' >&2; printf final-line >&2) &
exit 1")
           (worker (%make-process-worker -49 script))
           (session (cl-mcp/src/worker-client:worker-session-id worker))
           (sent (make-string-output-stream))
           (input (make-instance 'monitor-first-input
                                 :worker worker :stream-error-p stream-error-p))
           (cl-mcp/src/proxy::*current-session-id* session)
           (cl-mcp/src/proxy::%cached-get-or-assign%
             (lambda (id) (declare (ignore id)) worker)))
      (declare (ignorable cl-mcp/src/proxy::%cached-get-or-assign%))
      (unwind-protect
           (progn
             (setf (cl-mcp/src/worker-client::worker-stream worker)
                   (make-two-way-stream input sent))
             (let* ((reply (cl-mcp/src/proxy:proxy-to-worker "monitor-first" "worker/ping" nil))
                    (items (gethash "content" reply)))
               (ok (search "worker/ping" (get-output-stream-string sent)))
               (ok (equal "execution-unknown" (gethash "execution_status" reply)))
               (ok (search "SBCL reported heap exhaustion" (gethash "text" (aref items 0))))
               (ok (and (= 2 (length items))
                        (search "final-line" (gethash "text" (aref items 1)))))
               (ok (null (cl-mcp/src/reset-events:claim-session-resets session)))))
        (cl-mcp/src/worker-client:kill-worker worker)
        (cl-mcp/src/reset-events:discard-session-resets session)))))

(deftest worker-crash-diagnostic-after-eof
  (let ((text (%observe-worker-eof
               "sleep 0.2; echo 'Heap exhausted, game over.' >&2; exit 1")))
    (ok (search "SBCL reported heap exhaustion" text) text)
    (ok (search "exit code 1" text)))
  (multiple-value-bind (text seconds) (%observe-worker-eof "exec sleep 10")
    (ok (search "stopped unexpectedly" text))
    (ok (< seconds 2.5))))

(deftest worker-dead-stream-error-finishes-drain
  (testing "a dead process can still have unread stderr after a socket error"
    (let* ((worker (%make-process-worker
                    -32 "(sleep 0.2; echo 'Heap exhausted, game over.' >&2) & exit 1"))
           (session (cl-mcp/src/worker-client:worker-session-id worker)))
      (unwind-protect
           (progn
             (sb-ext:process-wait (cl-mcp/src/worker-client::worker-process-info worker))
             (%start-quiet-drain worker)
             (cl-mcp/src/worker-client::%mark-worker-crashed worker "stream-error")
             (let ((text (cl-mcp/src/proxy:reset-notice
                          (cl-mcp/src/reset-events:claim-session-resets session))))
               (ok (search "SBCL reported heap exhaustion" text) text)))
        (cl-mcp/src/worker-client:kill-worker worker)
        (cl-mcp/src/reset-events:discard-session-resets session)))))

(deftest worker-planned-stops-skip-diagnostic-wait
  (dolist (cause (remove :crashed cl-mcp/src/reset-events:*termination-causes*))
    (multiple-value-bind (text seconds)
        (%observe-worker-eof "echo 'Heap exhausted, game over.' >&2; exec sleep 10" cause)
      (ok (< seconds 0.8) (format nil "~S took ~F seconds" cause seconds))
      (ok (not (search "heap exhaustion" text)))
      (ok (not (search "stopped unexpectedly" text))))))

(defun %call-with-worker-launcher (script thunk)
  "Run THUNK with SCRIPT in front of the real worker and capture its log."
  (let* ((*project-root* (asdf:system-source-directory :cl-mcp))
         (path (format nil "tests/tmp/worker-launch-~D-~D.sh" (sb-posix:getpid) (random 999999)))
         (file (namestring (merge-pathnames path *project-root*)))
         (program (if (cl-mcp/src/worker-client::%roswell-p)
                      (cl-mcp/src/worker-client::%find-ros-path)
                      (cl-mcp/src/worker-client::%find-sbcl-path)))
         (log (make-string-output-stream))
         (cl-mcp/src/log:*log-stream* log)
         (bt:*default-special-bindings*
           (acons 'cl-mcp/src/log:*log-stream* (list 'quote log) bt:*default-special-bindings*))
         (cl-mcp/src/worker-client::*cached-ros-path* file)
         (cl-mcp/src/worker-client::*cached-sbcl-path* file))
    (unwind-protect
         (progn
           (fs-write-file path (format nil "#!/bin/sh~%~A~%exec ~A \"$@\"~%"
                                       script (uiop:escape-sh-token program)))
           (sb-posix:chmod file #o700)
           (funcall thunk)
           (get-output-stream-string log))
      (ignore-errors (delete-file file)))))

(deftest worker-drains-stderr-before-handshake
  ;; More than a pipeful must pass before the launcher can even exec SBCL.
  (let ((output
          (%call-with-worker-launcher
           "i=0
while [ $i -lt 2048 ]; do
  printf '%0127d\\n' $i >&2
  i=$((i+1))
done
echo pre-handshake-marker >&2"
           (lambda ()
             (let* ((worker (cl-mcp/src/worker-client:spawn-worker))
                    (params (make-hash-table :test 'equal))
                    (reader (cl-mcp/src/worker-client::worker-stderr-thread worker)))
               (unwind-protect
                    (progn
                      (ok (null (cl-mcp/src/worker-client::worker-startup-stderr worker)))
                      (setf (gethash "code" params) "(+ 20 22)")
                      (let ((reply (cl-mcp/src/worker-client:worker-rpc
                                    worker "worker/eval" params :timeout 10)))
                        (ok (search "42" (gethash "text" (aref (gethash "content" reply) 0))))))
                 (cl-mcp/src/worker-client:kill-worker worker))
               (ok (not (bt:thread-alive-p reader))))))))
    (ok (= 1 (%occurrences "pre-handshake-marker" output)))))

(deftest worker-crash-returns-only-the-owning-call-stderr
  (%call-with-worker-launcher
   "echo startup-only >&2"
   (lambda ()
     (cl-mcp/src/proxy::%ensure-cached-bindings)
     (let* ((session "worker-stderr-test")
            (worker (cl-mcp/src/worker-client:spawn-worker))
            (params (make-hash-table :test 'equal))
            (cl-mcp/src/proxy::*current-session-id* session)
            (cl-mcp/src/proxy::%cached-get-or-assign%
              (lambda (id) (declare (ignore id)) worker)))
       (declare (ignorable cl-mcp/src/proxy::%cached-get-or-assign%))
       (unwind-protect
            (progn
              (setf (cl-mcp/src/worker-client:worker-session-id worker) session
                    (cl-mcp/src/worker-client:worker-state worker) :bound
                    (gethash "code" params)
                    "(let ((s (sb-sys:make-fd-stream 2 :output t :auto-close nil)))
                       (write-line \"old-marker\" s)
                       (dotimes (i 30) (format s \"diagnostic line ~D~%\" i))
                       (write-line \"Authorization: Bearer secret-value\" s)
                       (write-line \"API_KEY=bad-value\" s)
                       (write-line \"Component \\\"runtime-only\\\" not found\" s)
                       (write-line (uiop:getenv \"MCP_WORKER_SECRET\") s)
                       (write-string \"GX10-REPRO-WORKER-STDERR-20261019-RohTgWI5\" s)
                       (finish-output s)
                       (sb-ext:exit :code 73 :abort t))")
              (let* ((reply (cl-mcp/src/proxy:proxy-to-worker "stderr" "worker/eval" params))
                     (content (gethash "content" reply))
                     (text (gethash "text" (aref content 0)))
                     (tail (and (= 2 (length content)) (gethash "text" (aref content 1)))))
                (ok (gethash "isError" reply))
                (ok (equal "execution-unknown" (gethash "execution_status" reply)))
                (ok (search "exit code 73" text) text)
                (ok (search "load-system" text))
                (ok (not (search "GX10" text)))
                (ok (and tail (search "GX10-REPRO-WORKER-STDERR-20261019-RohTgWI5" tail)))
                (ok (and tail (search "diagnostic line 29" tail)))
                (when tail
                  (ok (< (length tail) 4200))
                  (dolist (excluded '("startup-only" "old-marker" "secret-value" "bad-value"
                                      "runtime-only"))
                    (ok (not (search excluded tail))))
                  (ok (not (cl-ppcre:scan "[a-fA-F0-9]{64}" tail)))))
              (ok (null (cl-mcp/src/worker-client:worker-crash-stderr worker "other-session")))
              ;; A direct crash must consume the saved excerpt as well.
              (let ((event (cl-mcp/src/reset-events:worker-termination worker)))
                (ok (null (cl-mcp/src/worker-client:take-monitor-stderr (list event) session))))
              (ok (null (cl-mcp/src/reset-events:claim-session-resets session))))
         (cl-mcp/src/worker-client:kill-worker worker)
         (cl-mcp/src/reset-events:discard-session-resets session))))))

(deftest failed-worker-startup-drains-once
  (dolist (mode '(:exit :timeout :cancel))
    (let ((cl-mcp/src/worker-client::*worker-startup-timeout* (if (eq mode :cancel) 5 1))
          (before (bt:all-threads)))
      (let ((output
              (%call-with-worker-launcher
               (format nil "echo startup-diagnostic $$ >&2~%echo API_KEY=bad-value >&2~%~A"
                       (if (eq mode :exit) "exit 1" "exec sleep 10"))
               (lambda ()
                 (if (eq mode :cancel)
                     (let ((timer (sb-ext:make-timer (lambda () (throw 'cancel :cancelled))
                                                     :thread (bt:current-thread))))
                       (ok (eq :cancelled
                               (catch 'cancel
                                 (unwind-protect
                                      (progn
                                        (sb-ext:schedule-timer timer 1)
                                        (cl-mcp/src/worker-client:spawn-worker))
                                   (sb-ext:unschedule-timer timer))))))
                     (let ((message
                             (handler-case (cl-mcp/src/worker-client:spawn-worker)
                               (worker-spawn-failed (c) (princ-to-string c)))))
                       (ok (search "startup-diagnostic" message))
                       (ok (not (search "bad-value" message)))
                       (ok (search (if (eq mode :timeout) "timed out" "closed stdout")
                                   message))))))))
        (ok (= 1 (%occurrences "startup-diagnostic" output)))
        (ok (not (search "bad-value" output)))
        (let* ((marker "startup-diagnostic ")
               (pos (search marker output))
               (pid (and pos (parse-integer output :start (+ pos (length marker))
                                                   :junk-allowed t))))
          (ok (and pid (handler-case (progn (sb-posix:kill pid 0) nil)
                         (sb-posix:syscall-error (e)
                           (= sb-posix:esrch (sb-posix:syscall-errno e)))))))
        (ok (not (find-if (lambda (thread)
                            (uiop:string-prefix-p "worker-stderr-" (or (bt:thread-name thread) "")))
                          (set-difference (bt:all-threads) before))))))))

(deftest worker-stderr-excerpt-skips-oversize-lines-and-credentials
  (let* ((worker (cl-mcp/src/worker-client:make-worker))
         (log (make-string-output-stream))
         (cl-mcp/src/log:*log-stream* log)
         (input (format nil "~5000@A~%~A~%~A~%~A~%~A~%~A~%last line"
                        "oversize-fragment"
                        "Authorization: Bearer example" "password: example"
                        "https://user:example@host" "sk-example12345678901234567890"
                        (make-string 4096 :initial-element #\!))))
    (cl-mcp/src/worker-client::%drain-worker-stderr worker (make-string-input-stream input))
    (ok (equal "last line" (cl-mcp/src/worker-client::%stderr-excerpt worker)))
    (let ((output (get-output-stream-string log)))
      (ok (not (search "oversize-fragment" output)))
      (ok (not (search "example" output)))
      (ok (= 1 (%occurrences "last line" output))))))

(defun %failed-startup-message (script)
  "Return the startup error and the captured server log for SCRIPT."
  (let* ((message nil)
         (log (%call-with-worker-launcher
               script
               (lambda ()
                 (handler-case
                     (cl-mcp/src/worker-client:kill-worker (cl-mcp/src/worker-client:spawn-worker))
                   (worker-spawn-failed (c)
                     (setf message (cl-mcp/src/worker-client::worker-spawn-failed-message c))))))))
    (values (or message (error "Expected worker startup to fail")) log)))

(deftest worker-startup-reports-missing-asdf-component
  (let* ((name (format nil "cl-mcp-missing-startup-~D" (random #xffffffff)))
         (message
           (%failed-startup-message
            (format nil "exec ~A --noinform --no-sysinit --no-userinit --non-interactive ~
                         --eval '(require :asdf)' --eval '(asdf:load-system ~S)'"
                    (uiop:escape-sh-token (uiop:native-namestring sb-ext:*runtime-pathname*))
                    name))))
    (ok (search "MISSING-COMPONENT" message :test #'char-equal) message)
    (ok (search (format nil "Component ~S not found" name) message :test #'char-equal)
        message)))

(deftest worker-startup-keeps-the-cause-through-noisy-output
  (dolist (cause '("Unhandled CONDITION in thread #<THREAD {123}>:
Component \"missing\" not found"
                   "{\"event\":\"worker.fatal\",\"error\":\"missing definition\"}"))
    (let* ((noise "i=0; while [ $i -lt 100 ]; do
  echo \"frame $i of a long backtrace filling the diagnostic buffer\" >&2
  i=$((i+1))
done")
           (message
             (%failed-startup-message
              (format nil "~A~%printf '%s\\n' ~A >&2~%echo 'API_KEY=bad-value' >&2~%~A~%exit 1"
                      noise (uiop:escape-sh-token cause) noise)))
           (prefix "child stderr: ")
           (start (search prefix message)))
      (ok (search cause message))
      (ok (not (search "bad-value" message)))
      (ok (and start (<= (- (length message) start (length prefix)) 4096))))))

(deftest worker-fatal-hides-json-escaped-credentials
  (dolist (error-text '("bad {\"password\":\"hidden value\"}"
                        "bad {\"secret_key\":\"hidden; still hidden\"}"
                        "bad {\"Authorization\":\"Basic hidden\"}"))
    (let ((line (format nil "{\"event\":\"worker.fatal\",\"error\":~S}" error-text)))
      ;; A truncated record cannot be decoded. The raw filter still sees
      ;; the escaped quote between the field name and the colon.
      (let ((cut (cl-mcp/src/worker-client::%bounded-stderr-line
                  (subseq line 0 (- (length line) 2)) nil t)))
        (ok (search "[redacted]" cut))
        (ok (not (search "hidden" cut))))
      (multiple-value-bind (message log)
          (%failed-startup-message
           (format nil "printf '%s\\n' ~A >&2~%exit 1" (uiop:escape-sh-token line)))
        (let* ((start (position #\{ message))
               (obj (and start (ignore-errors
                                 (cl-mcp/src/utils/sanitize:decode-json-text
                                  (subseq message start))))))
          (ok (and obj (equal "worker.fatal" (gethash "event" obj))))
          (ok (and obj (search "[redacted]" (gethash "error" obj)))))
        (dolist (text (list message log))
          (ok (search "worker.fatal" text))
          (ok (search "bad" text))
          (ok (search "[redacted]" text))
          (ok (not (search "hidden" text))))))))

(deftest worker-stderr-hides-unquoted-credential-tails
  (multiple-value-bind (message log)
      (%failed-startup-message
       "echo 'password: correct horse battery' >&2
echo 'DB_PASSWORD=abc;def,ghi' >&2
echo 'missing dependency' >&2
exit 1")
    (dolist (text (list message log))
      (ok (search "password: [redacted]" text))
      (ok (search "missing dependency" text))
      (ok (not (search "horse" text)))
      (ok (not (search "battery" text)))
      (ok (not (search ";def" text)))
      (ok (not (search ",ghi" text))))
    (ok (search "DB_PASSWORD=[redacted]" log))))

(deftest worker-startup-redacts-compound-credential-names
  (multiple-value-bind (message log)
      (%failed-startup-message
       "echo 'SECRET_KEY=hidden-plain' >&2
echo 'export SECRET_KEY=hidden-export' >&2
echo '+ SECRET_KEY=hidden-trace' >&2
echo 'secret_key: hidden-yaml' >&2
echo 'config: {\"service_token_value\":\"hidden json\"}' >&2
echo 'Component cl-tokenizer missing' >&2
exit 1")
    (dolist (text (list message log))
      (ok (search "Component cl-tokenizer missing" text))
      (ok (not (search "hidden" text))))
    (ok (not (search "SECRET_KEY=" message)))
    (ok (search "secret_key: [redacted]" message))
    (ok (search "SECRET_KEY=[redacted]" log))))

(deftest worker-stderr-redacts-values-and-keeps-component-names
  (let* ((name "Component \"cl-tokenizer\" not found")
         (path "/qlot/dists/0123456789abcdef0123456789abcdef01234567/password-manager")
         (script (format nil "echo '~A' >&2~%echo '~A' >&2~%~
                              echo \"startup prefix $MCP_WORKER_SECRET suffix\" >&2~%~
                              echo 'auth failed: Authorization: Bearer hidden-bearer' >&2~%~
                              echo 'bad setting token=hidden-token' >&2~%~
                              echo 'bad input {\"password\":\"hidden value\"}' >&2~%exit 1"
                         name path)))
    (multiple-value-bind (message output) (%failed-startup-message script)
      (dolist (text (list message output))
        (dolist (expected (list name path "startup prefix [redacted] suffix" "auth failed:"
                                "bad setting" "bad input"))
          (ok (search expected text) expected))
        (ok (not (search "hidden" text)))))))

(deftest worker-stderr-long-fatal-keeps-prefix-without-splitting-a-secret
  (multiple-value-bind (message log)
      (%failed-startup-message
       "printf '{\"event\":\"worker.fatal\",\"error\":\"compile failed: ' >&2
printf '%04020d' 0 >&2
printf '%s end\"}\\n' \"$MCP_WORKER_SECRET\" >&2
exit 1")
    (dolist (text (list message log))
      (ok (search "compile failed:" text))
      (ok (search "[truncated]" text))
      (ok (not (cl-ppcre:scan "0{4020}[a-f0-9]+" text)))))
  (let ((text (%observe-worker-eof
               "printf 'Heap exhausted during garbage collection: %05000d' 0 >&2; exit 1")))
    (ok (search "SBCL reported heap exhaustion" text))))

(deftest oversized-request-keeps-the-stream-and-the-next-answer
  (cl-mcp/src/proxy::%ensure-cached-bindings)
  (let* ((session "oversized-request")
         (output (make-string-output-stream))
         (stream (make-two-way-stream
                  (make-string-input-stream
                   (format nil "{\"id\":1,\"result\":{\"pong\":true}}~%"))
                  output))
         (worker (cl-mcp/src/worker-client:make-worker :id -46 :state :bound
                                                       :session-id session :stream stream))
         (cl-mcp/src/proxy::*current-session-id* session)
         (cl-mcp/src/proxy::%cached-get-or-assign%
           (lambda (id) (declare (ignore id)) worker))
         (cl-mcp/src/proxy::%cached-worker-rpc% #'cl-mcp/src/worker-client:worker-rpc)
         (params (make-hash-table :test 'equal)))
    (declare (ignorable cl-mcp/src/proxy::%cached-get-or-assign%
                        cl-mcp/src/proxy::%cached-worker-rpc%))
    (unwind-protect
         (progn
           ;; Each NUL costs six characters on the wire. Only the envelope
           ;; puts this request over the limit.
           (setf (gethash "code" params)
                 (make-string (floor cl-mcp/src/worker-client:+max-json-line-bytes+ 6)
                              :initial-element (code-char 0)))
           (let* ((reply (cl-mcp/src/proxy:proxy-to-worker 7 "worker/eval" params))
                  (part (and (gethash "content" reply)
                             (aref (gethash "content" reply) 0))))
             (ok (gethash "isError" reply))
             (ok (equal "not-executed" (gethash "execution_status" reply)))
             (ok (and part (search "smaller" (gethash "text" part)))))
           (ok (zerop (length (get-output-stream-string output))))
           (ok (eq :bound (cl-mcp/src/worker-client:worker-state worker)))
           (ok (gethash "pong" (cl-mcp/src/proxy:proxy-to-worker 8 "worker/ping" nil)))
           (ok (search "worker/ping" (get-output-stream-string output))))
      (close stream)
      (cl-mcp/src/reset-events:discard-session-resets session))))

(deftest worker-stderr-between-replies-survives-a-failed-send
  (let* ((session "stderr-between")
         (stream (make-two-way-stream
                  (make-string-input-stream (format nil "{\"id\":1,\"result\":{}}~%"))
                  (make-string-output-stream)))
         (worker (cl-mcp/src/worker-client:make-worker :id -41 :state :bound
                                                       :session-id session :stream stream)))
    (unwind-protect
         (progn
           (cl-mcp/src/worker-client::%remember-stderr-line worker "completed request")
           (cl-mcp/src/worker-client:worker-rpc worker "worker/ping" nil)
           (cl-mcp/src/worker-client::%remember-stderr-line worker "idle failure")
           (handler-case (cl-mcp/src/worker-client:worker-rpc worker "worker/ping" nil)
             (cl-mcp/src/worker-client:worker-crashed () nil))
           (ok (equal "idle failure"
                      (cl-mcp/src/worker-client:worker-crash-stderr worker session)))
           (ok (null (cl-mcp/src/worker-client:worker-crash-stderr worker "someone-else"))))
      (close stream)
      (cl-mcp/src/reset-events:discard-session-resets session))))

(deftest worker-stderr-between-replies-survives-monitor-replacement
  (cl-mcp/src/proxy::%ensure-cached-bindings)
  (let* ((session "stderr-monitor")
         (worker (cl-mcp/src/worker-client:make-worker :id -42 :state :bound :session-id session))
         (replacement (cl-mcp/src/worker-client:make-worker :id -43 :state :bound
                                                            :session-id session))
         (cl-mcp/src/proxy::*current-session-id* session)
         (cl-mcp/src/proxy::%cached-get-or-assign%
           (lambda (id) (declare (ignore id)) replacement)))
    (declare (ignorable cl-mcp/src/proxy::%cached-get-or-assign%))
    (unwind-protect
         (progn
           (cl-mcp/src/worker-client::%remember-stderr-line worker "idle process failure")
           (cl-mcp/src/worker-client:record-worker-termination worker :crashed
                                                               :reason "process-died")
           (let* ((reply (cl-mcp/src/proxy:proxy-to-worker "idle" "worker/ping" nil))
                  (content (gethash "content" reply)))
             (ok (equal "not-executed" (gethash "execution_status" reply)))
             (ok (not (search "idle process failure" (gethash "text" (aref content 0)))))
             (ok (and (= 2 (length content))
                      (search "idle process failure" (gethash "text" (aref content 1))))))
           (ok (null (cl-mcp/src/reset-events:claim-session-resets session))))
      (cl-mcp/src/reset-events:discard-session-resets session))))

(deftest worker-stream-error-waits-for-final-unterminated-line
  (let* ((worker (%make-process-worker -44 "printf 'final diagnostic' >&2; sleep 0.2; exit 1"))
         (session (cl-mcp/src/worker-client:worker-session-id worker)))
    (unwind-protect
         (progn
           (%start-quiet-drain worker)
           (cl-mcp/src/worker-client::%mark-worker-crashed worker "stream-error")
           (ok (equal "final diagnostic"
                      (cl-mcp/src/worker-client:worker-crash-stderr worker session)))
           (let ((events (cl-mcp/src/reset-events:claim-session-resets session)))
             (ok (equal "final diagnostic"
                        (cl-mcp/src/worker-client:take-monitor-stderr events session)))
             (ok (null (cl-mcp/src/worker-client:take-monitor-stderr events session)))))
      (cl-mcp/src/worker-client:kill-worker worker)
      (cl-mcp/src/reset-events:discard-session-resets session))))

(deftest worker-stderr-masking-cannot-pull-a-split-secret-into-view
  (let* ((key (make-string 64 :initial-element #\f))
         (worker (cl-mcp/src/worker-client:make-worker))
         (log (make-string-output-stream))
         (cl-mcp/src/log:*log-stream* log)
         (line (format nil "diagnosis: Bearer ~A ~A~A"
                       (make-string 300 :initial-element #\x)
                       (make-string 3880 :initial-element #\z) key)))
    (cl-mcp/src/worker-client::%drain-worker-stderr worker (make-string-input-stream line) key)
    (let ((text (get-output-stream-string log)))
      (ok (search "diagnosis" text))
      (ok (search "[truncated]" text))
      (ok (not (search "ffff" text)))))
  ;; The first mask shortens the line enough to expose the end of the
  ;; lookahead buffer. Only a few token characters fit in that buffer.
  (let* ((worker (cl-mcp/src/worker-client:make-worker :session-id "cut"))
         (log (make-string-output-stream))
         (cl-mcp/src/log:*log-stream* log)
         (start (format nil "diagnosis: Bearer ~A " (make-string 300 :initial-element #\x)))
         (line (format nil "~A~A ghp_abcdef0123456789"
                       start (make-string (- 4224 (length start) 10) :initial-element #\z))))
    (cl-mcp/src/worker-client::%drain-worker-stderr worker (make-string-input-stream line))
    (dolist (text (list (get-output-stream-string log)
                        (cl-mcp/src/worker-client::%stderr-excerpt worker)))
      (ok (search "diagnosis" text))
      (ok (search "[truncated]" text))
      (ok (not (search "ghp_" text))))))

(deftest monitor-stderr-is-scoped-to-the-claimed-event
  (let ((session "reused-stderr-session"))
    (flet ((crash (id marker)
             (let ((worker (cl-mcp/src/worker-client:make-worker :id id :state :bound
                                                                  :session-id session)))
               (cl-mcp/src/worker-client::%remember-stderr-line worker marker)
               (cl-mcp/src/worker-client:record-worker-termination worker :crashed
                                                                   :reason "process-died"))))
      (unwind-protect
           (progn
             (crash -46 "discarded")
             (let ((discarded (cl-mcp/src/reset-events:discard-session-resets session)))
               (crash -47 "new")
               (let ((claimed (cl-mcp/src/reset-events:claim-session-resets session)))
                 (ok (null (cl-mcp/src/worker-client:take-monitor-stderr discarded session)))
                 (ok (null (cl-mcp/src/worker-client:take-monitor-stderr claimed "different")))
                 (ok (equal "new" (cl-mcp/src/worker-client:take-monitor-stderr claimed session)))
                 (ok (null (cl-mcp/src/worker-client:take-monitor-stderr claimed session))))))
        (cl-mcp/src/reset-events:discard-session-resets session)))))

(deftest spawn-worker-includes-child-stderr-in-error
  (testing "spawn-worker surfaces child stderr in WORKER-SPAWN-FAILED message"
    (let ((rel-path (format nil "tests/tmp/cl-mcp-fake-sbcl-~A.sh"
                            (sb-posix:getpid)))
          (marker "FAKE-SBCL-DIED: simulated load failure here")
          (*project-root* (asdf:system-source-directory :cl-mcp)))
      (let ((script-path (%write-fake-sbcl rel-path marker)))
        (unwind-protect
             (let ((cl-mcp/src/worker-client::*cached-sbcl-path* script-path)
                   (cl-mcp/src/worker-client::*cached-ros-path* script-path)
                   (caught-message nil))
               (handler-case (cl-mcp/src/worker-client:spawn-worker)
                 (worker-spawn-failed (c)
                   (setf caught-message
                         (cl-mcp/src/worker-client::worker-spawn-failed-message c))))
               (ok caught-message
                   "spawn signals WORKER-SPAWN-FAILED")
               (ok (and caught-message (search marker caught-message))
                   "error message includes child stderr marker"))
          (ignore-errors (delete-file script-path)))))))

(deftest worker-build-env-writes-a-root-the-worker-can-parse-back
  (testing "MCP_PROJECT_ROOT survives the parent-to-worker handoff with brackets"
    ;; Exercise both ends of the root handoff. A bracketed directory exposes
    ;; any disagreement between the parent's encoding and the worker's reader.
    (let* ((dir (uiop:parse-native-namestring "/tmp/cl-mcp-envroot[br]/"
                                              :ensure-directory t))
           (cl-mcp/src/project-root:*project-root* dir)
           (env (cl-mcp/src/worker-client::%build-environment "s" 1))
           (entry (find-if (lambda (e) (uiop:string-prefix-p "MCP_PROJECT_ROOT=" e)) env)))
      (ok entry "the variable is set at all")
      (let* ((sent (subseq entry (length "MCP_PROJECT_ROOT=")))
             ;; Exactly what %SETUP-PROJECT-ROOT does with it.
             (parsed (uiop:parse-unix-namestring sent :ensure-directory t)))
        (ok (not (find #\\ sent))
            (format nil "the value must not be reader-escaped, got ~S" sent))
        (ok (equal (uiop:native-namestring parsed) (uiop:native-namestring dir))
            (format nil "the worker must land on the same directory, got ~S"
                    (uiop:native-namestring parsed)))))))

(deftest framing-upgrade-requires-one-source-match
  (let* ((source (asdf:system-relative-pathname "cl-mcp" "src/wire/framing.lisp"))
         (children (asdf:component-children (asdf:find-system "cl-mcp/src/wire/framing")))
         (other (first (asdf:component-children (asdf:find-system "cl-mcp/src/worker-client"))))
         (match (unique-source-component source (cons other children))))
    (ok (uiop:pathname-equal source (asdf:component-pathname match)))
    (dolist (candidates (list (list other) (list other match match)))
      (let ((message (handler-case (progn (unique-source-component source candidates) nil)
                       (error (condition) (princ-to-string condition)))))
        (ok (and message (search (namestring source) message)))
        (ok (and message (search (asdf:component-name other) message)))
        (ok (and message (search (namestring (asdf:component-pathname other)) message)))))))

(deftest line-too-long-retains-reinitialized-limits-on-upgrade
  (multiple-value-bind (output stderr status) (run-framing-upgrade)
    (declare (ignore stderr))
    (ok (eql status 0)
        (if (eql status 0) "saved conditions report their current limits" output))))

(defun %call-with-dynamic-space-env (value thunk)
  "Call THUNK with MCP_WORKER_DYNAMIC_SPACE_SIZE set to VALUE (unset when NIL),
and with the once-per-value registry of ignored values emptied for the call."
  (let ((previous (uiop:getenv "MCP_WORKER_DYNAMIC_SPACE_SIZE"))
        (cl-mcp/src/worker-client::*ignored-dynamic-space-values* (make-hash-table :test #'equal)))
    (unwind-protect
         (progn (%restore-env "MCP_WORKER_DYNAMIC_SPACE_SIZE" value)
                (funcall thunk))
      (%restore-env "MCP_WORKER_DYNAMIC_SPACE_SIZE" previous))))

(deftest worker-launch-arguments-carry-the-heap-setting
  (testing "unset: today's argument lists, no heap option on either path"
    (%call-with-dynamic-space-env
     nil
     (lambda ()
       (let ((sbcl (cl-mcp/src/worker-client::%build-sbcl-args))
             (ros (cl-mcp/src/worker-client::%build-ros-args)))
         (ok (equal "--noinform" (first sbcl)) "bare SBCL still starts with --noinform")
         (ok (not (member "--dynamic-space-size" sbcl :test #'equal)))
         (ok (equal "run" (first ros)) "Roswell still starts with run")
         (ok (not (find "dynamic-space-size=" ros :test #'search)))))))
  (testing "set: the heap is the first runtime argument (bare SBCL) / a ros option before run"
    (%call-with-dynamic-space-env
     "4GB"
     (lambda ()
       (let ((sbcl (cl-mcp/src/worker-client::%build-sbcl-args))
             (ros (cl-mcp/src/worker-client::%build-ros-args)))
         (ok (equal '("--dynamic-space-size" "4GB" "--noinform") (subseq sbcl 0 3)))
         (ok (equal '("dynamic-space-size=4GB" "run") (subseq ros 0 2)))
         (ok (= 1 (count "--dynamic-space-size" sbcl :test #'equal))))))))

(deftest worker-heap-setting-accepts-what-sbcl-accepts
  (dolist (value '("4GB" "4gb" "512MB" "512" "128" "131072KB" "1048576KB" "1TB"))
    (%call-with-dynamic-space-env
     value
     (lambda ()
       (ok (equal value (cl-mcp/src/worker-client::%worker-dynamic-space-size))
           (format nil "~S is passed through" value))))))

(deftest worker-heap-setting-ignores-what-sbcl-rejects-and-says-so-once
  ;; SBCL reads the number with strtoul in base 0, so a leading zero is octal:
  ;; 0128 kills the worker at start-up, 0512 is 330 MB, 010GB is 8 GB.
  (dolist (value '("127" "131071KB" "1048577MB" "2TB" "abc" "4G" "1.5GB" "4 GB" "0" "0MB" "-1"
                   "4GB;rm" "--eval" "4GB --eval"
                   "99999999999999999999GB" "0128" "0512" "00512" "010GB" "0256MB" "0x200"))
    (%call-with-dynamic-space-env
     value
     (lambda ()
       (let* ((log (make-string-output-stream))
              (cl-mcp/src/log:*log-stream* log)
              (sbcl (cl-mcp/src/worker-client::%build-sbcl-args))
              (ros (cl-mcp/src/worker-client::%build-ros-args)))
         (cl-mcp/src/worker-client::%build-sbcl-args)
         (ok (null (cl-mcp/src/worker-client::%worker-dynamic-space-size))
             (format nil "~S is ignored" value))
         (ok (not (member "--dynamic-space-size" sbcl :test #'equal)))
         (ok (equal sbcl (%call-with-dynamic-space-env
                          nil #'cl-mcp/src/worker-client::%build-sbcl-args))
             "the rejected text never reaches the command line")
         (ok (not (find "dynamic-space-size=" ros :test #'search)))
         (let* ((text (get-output-stream-string log))
                (lines (remove "" (uiop:split-string text :separator '(#\Newline))
                               :test #'equal)))
           (ok (= 1 (length lines))
               (format nil "one log line for ~S, not one per launch (got ~D)"
                       value (length lines)))
           (ok (search "MCP_WORKER_DYNAMIC_SPACE_SIZE" text))))))))

(deftest worker-environment-withholds-the-heap-setting
  (testing "like MCP_WORKER_INIT_*, the variable is the parent's alone"
    (%call-with-dynamic-space-env
     "4GB"
     (lambda ()
       (let ((env (cl-mcp/src/worker-client::%build-environment "s" 1)))
         (ok (not (find "MCP_WORKER_DYNAMIC_SPACE_SIZE=" env :test #'search))))))))

(deftest worker-heap-invalid-setting-logs-once-across-launches
  (let ((log (make-string-output-stream))
        (start (sb-thread:make-semaphore))
        (threads nil)
        (seen (make-hash-table :test #'equal))
        (invalid "invalid-size-for-concurrency-test"))
    (%call-with-dynamic-space-env
     invalid
     (lambda ()
       (unwind-protect
            (dotimes (i 8)
              (push (bt:make-thread
                     (lambda ()
                       (let ((cl-mcp/src/log:*log-stream* log)
                             (cl-mcp/src/worker-client::*ignored-dynamic-space-values* seen))
                         (sb-thread:wait-on-semaphore start)
                         (cl-mcp/src/worker-client::%worker-dynamic-space-size))))
                    threads))
         (sb-thread:signal-semaphore start 8)
         (mapc #'bt:join-thread threads))))
    (let ((text (get-output-stream-string log)))
      (ok (= 1 (count #\Newline text)))
      (ok (search "worker.dynamic-space-size.ignored" text))
      (ok (not (search invalid text))))))
