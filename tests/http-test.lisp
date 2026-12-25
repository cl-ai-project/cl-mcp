;;;; tests/http-test.lisp

(defpackage #:cl-mcp/tests/http-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/http
                #:*http-server-port*
                #:*http-auth-token*
                #:http-server-running-p
                #:start-http-server
                #:stop-http-server
                #:*session-timeout-seconds*
                #:*sessions*
                #:*sessions-lock*
                #:get-session
                #:create-session
                #:http-session-id
                #:http-session-last-access
                #:http-session-active-requests
                #:http-session-active-requests-lock)
  (:import-from #:hunchentoot)
  (:import-from #:cl-mcp/src/worker-client #:make-worker)
  (:import-from #:usocket)
  (:import-from #:flexi-streams)
  (:import-from #:bordeaux-threads)
  ;; For the clgrep cancellation test: its region table, the wait, the pool flag.
  (:import-from #:cl-mcp/src/inline-cancel)
  (:import-from #:cl-mcp/src/utils/deadline)
  (:import-from #:cl-mcp/src/proxy)
  (:import-from #:cl-mcp/src/pool #:find-session-worker)
  (:import-from #:cl-mcp/src/request-lifecycle #:find-request #:request-phase)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:import-from #:cl-mcp/src/utils/sanitize #:encode-json-line)
  (:import-from #:cl-mcp/tests/test-helpers #:spawn-available-p)
  (:import-from #:cl-mcp/tests/fixture-directory #:with-fixture-directory)
  (:shadowing-import-from #:cl-mcp/tests/client-json #:parse))

(in-package #:cl-mcp/tests/http-test)

(defun http-port-available-p ()
  "Return T if we can bind an HTTP port on localhost."
  (handler-case
      (let ((sock (usocket:socket-listen "127.0.0.1" 0
                                         :reuse-address t
                                         :element-type 'character)))
        (unwind-protect
             (progn (usocket:get-local-port sock) t)
          (ignore-errors (usocket:socket-close sock))))
    (error () nil)))

(defun send-http-request (port method path &key body headers host-header chunks socket (connection "close"))
  "Send a simple HTTP request and return (status-code header-string body-string).
Reads to connection close unless SOCKET is supplied for reuse. CHUNKS is a list
of octet vectors. HOST-HEADER replaces the
Host header's value, which is 127.0.0.1:PORT otherwise."
  (let* ((sock (or socket (usocket:socket-connect "127.0.0.1" port
                                                  :element-type '(unsigned-byte 8))))
         (stream (flexi-streams:make-flexi-stream (usocket:socket-stream sock)
                                                 :external-format :utf-8))
         (octets (if (stringp body) (sb-ext:string-to-octets body :external-format :utf-8) body)))
    (unwind-protect
         (progn
           ;; Send request
           (format stream "~A ~A HTTP/1.1~C~C" method path #\Return #\Newline)
           (format stream "Host: ~A~C~C"
                   (or host-header (format nil "127.0.0.1:~D" port))
                   #\Return #\Newline)
           (format stream "Connection: ~A~C~C" connection #\Return #\Newline)
           (dolist (h headers)
             (format stream "~A: ~A~C~C" (car h) (cdr h) #\Return #\Newline))
           (cond (chunks (format stream "Transfer-Encoding: chunked~C~C" #\Return #\Newline))
                 (octets (format stream "Content-Length: ~D~C~C" (length octets)
                                 #\Return #\Newline)))
           (format stream "~C~C" #\Return #\Newline)
           (when octets (write-sequence octets stream))
           (when chunks
             (dolist (chunk chunks)
               (format stream "~X~C~C" (length chunk) #\Return #\Newline)
               (write-sequence chunk stream)
               (format stream "~C~C" #\Return #\Newline))
             (format stream "0~C~CX-Test: trailer~C~C~C~C"
                     #\Return #\Newline #\Return #\Newline #\Return #\Newline))
           (finish-output stream)

           ;; Read response line by line
           (let* ((status-line (read-line stream nil ""))
                  (status-code (when (> (length status-line) 12)
                                 (parse-integer status-line :start 9 :end 12 :junk-allowed t)))
                  (header-lines (make-string-output-stream)))
             ;; Read headers until empty line
             (loop for line = (read-line stream nil "")
                   until (or (string= line "") (string= line (string #\Return)))
                   do (write-line line header-lines))
             (let* ((headers (get-output-stream-string header-lines))
                    (response
                      (if socket
                          (let* ((size (parse-integer (%header-value headers "Content-Length")))
                                 (data (make-array size :element-type '(unsigned-byte 8))))
                            (assert (= size (read-sequence data stream)))
                            (sb-ext:octets-to-string data :external-format :utf-8))
                          (with-output-to-string (out)
                            (loop for line = (read-line stream nil nil)
                                  while line do (write-line line out))))))
               (values status-code headers response))))
      (unless socket
        (ignore-errors (close stream))
        (ignore-errors (usocket:socket-close sock))))))

(deftest http-server-not-running-initially
  (testing "http-server-running-p returns NIL when server not started"
    (ok (not (http-server-running-p)))))

(deftest http-server-lifecycle
  (testing "start/stop HTTP server"
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (unwind-protect
             (multiple-value-bind (acceptor port)
                 (start-http-server :host "127.0.0.1" :port 0 :token nil)
               (ok acceptor)
               (ok (integerp port))
               (ok (http-server-running-p))
               (ok (eql *http-server-port* port)))
          (stop-http-server)))
    (ok (not (http-server-running-p)))))

(deftest http-server-double-start
  (testing "starting already running server returns existing instance"
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (unwind-protect
             (multiple-value-bind (acceptor1 port1)
                 (start-http-server :host "127.0.0.1" :port 0 :token nil)
               (multiple-value-bind (acceptor2 port2)
                   (start-http-server :host "127.0.0.1" :port 0 :token nil)
                 (ok (eql acceptor1 acceptor2))
                 (ok (eql port1 port2))))
          (stop-http-server)))))

(deftest http-post-initialize
  (testing "POST /mcp with initialize creates session and returns result"
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (unwind-protect
             (multiple-value-bind (acceptor port)
                 (start-http-server :host "127.0.0.1" :port 0 :token nil)
               (declare (ignore acceptor))
               (sleep 0.1d0)
               (multiple-value-bind (status headers body)
                   (handler-case
                       (send-http-request
                        port "POST" "/mcp"
                        :body (concatenate
                               'string
                               "{\"jsonrpc\":\"2.0\",\"id\":1,"
                               "\"method\":\"initialize\",\"params\":{}}")
                        :headers '(("Content-Type" . "application/json")
                                   ("Accept" . "application/json")))
                     (error (e)
                       (declare (ignore e))
                       (values nil nil nil)))
                 (when status
                   (ok (eql status 200))
                   (ok (search "Mcp-Session-Id" headers))
                   (ok (search "\"result\"" body)))))
          (stop-http-server)))))

(deftest http-post-without-session-header
  (testing "POST /mcp non-initialize without session returns 400"
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (unwind-protect
             (multiple-value-bind (acceptor port)
                 (start-http-server :host "127.0.0.1" :port 0 :token nil)
               (declare (ignore acceptor))
               (sleep 0.1d0)
               (let ((status
                       (handler-case
                           (send-http-request
                            port "POST" "/mcp"
                            :body (concatenate
                                   'string
                                   "{\"jsonrpc\":\"2.0\",\"id\":1,"
                                   "\"method\":\"tools/list\",\"params\":{}}")
                            :headers '(("Content-Type" . "application/json")))
                         (error () nil))))
                 (when status
                   (ok (eql status 400)))))
          (stop-http-server)))))

(deftest http-refuses-what-a-browser-page-could-send
  ;; A request that reaches repl-eval is code execution, and a page on a DNS
  ;; rebinding domain resolves to 127.0.0.1: with no Origin, Host or
  ;; Content-Type check it initialized a session and ran repl-eval, sending
  ;; text/plain with its own Host and Origin.
  (if (not (http-port-available-p))
      (ok t "port unavailable")
      (unwind-protect
           (multiple-value-bind (acceptor port)
               (start-http-server :host "127.0.0.1" :port 0 :token nil)
             (declare (ignore acceptor))
             (sleep 0.1d0)
             (let ((init "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}"))
               (flet ((status (&rest args)
                        (handler-case (apply #'send-http-request port "POST" "/mcp"
                                             :body init args)
                          (error () nil))))
                 (testing "a foreign Origin is refused"
                   (ok (eql 403 (status :headers '(("Content-Type" . "application/json")
                                                   ("Origin" . "http://rebind.evil.example:3000")))))
                   (ok (eql 403 (status :headers '(("Content-Type" . "application/json")
                                                   ("Origin" . "null"))))
                       "an opaque origin too"))
                 (testing "a foreign Host is refused while the server listens on loopback"
                   (ok (eql 403 (status :headers '(("Content-Type" . "application/json"))
                                        :host-header "rebind.evil.example:3000"))))
                 (testing "a POST that is not application/json is refused"
                   (ok (eql 415 (status :headers '(("Content-Type" . "text/plain")))))
                   (ok (eql 415 (status :headers '()))
                       "and one with no Content-Type")
                   ;; From review: the media type was searched for, so a header
                   ;; merely containing it passed.
                   (ok (eql 415 (status :headers '(("Content-Type" . "text/plain; x=application/json"))))
                       "a parameter spelling application/json is not the media type")
                   (ok (eql 415 (status :headers '(("Content-Type" . "application/jsonp"))))
                       "nor is a longer media type that starts with it"))
                 (testing "a loopback client is still served"
                   (ok (eql 200 (status :headers '(("Content-Type" . "application/json; charset=utf-8")
                                                   ("Origin" . "http://localhost:3000")))))
                   (ok (eql 200 (status :headers '(("Content-Type" . "application/json"))
                                        :host-header (format nil "localhost:~D" port))))))))
        (stop-http-server))))

(deftest http-answers-a-deeply-nested-body
  ;; A body nested past the parser's stack signalled STORAGE-CONDITION, which
  ;; the parse's ERROR clause does not catch, and the request's thread stopped.
  (if (not (http-port-available-p))
      (ok t "port unavailable")
      (unwind-protect
           (multiple-value-bind (acceptor port)
               (start-http-server :host "127.0.0.1" :port 0 :token nil)
             (declare (ignore acceptor))
             (sleep 0.1d0)
             (let ((deep (concatenate 'string
                                      "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":"
                                      (make-string 200000 :initial-element #\[)
                                      (make-string 200000 :initial-element #\])
                                      "}"))
                   (init "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}")
                   (json '(("Content-Type" . "application/json"))))
               (testing "the deep body gets an HTTP answer"
                 (let ((status (handler-case (send-http-request port "POST" "/mcp"
                                                                :body deep :headers json)
                                 (error () nil))))
                   (ok (and status (<= 400 status 499)) "a client error, not a dropped connection")))
               (testing "the server still serves the next request"
                 (ok (eql 200 (send-http-request port "POST" "/mcp" :body init :headers json))))))
        (stop-http-server))))

(deftest http-post-body-byte-limit
  (let* ((init "{\"jsonrpc\":\"2.0\",\"id\":\"雪\",\"method\":\"initialize\",\"params\":{}}")
         (body (sb-ext:string-to-octets init :external-format :utf-8))
         (extra (sb-ext:string-to-octets " "))
         (headers '(("Content-Type" . "application/json"))))
    (let ((cl-mcp/src/http::*max-http-body-bytes* (length body)))
      (unwind-protect
           (multiple-value-bind (acceptor port)
               (start-http-server :host "127.0.0.1" :port 0 :token nil :worker-pool nil)
             (declare (ignore acceptor))
             (flet ((check (expected &rest args)
                      (multiple-value-bind (status response-headers response)
                          (apply #'send-http-request port "POST" "/mcp" :headers headers args)
                        (declare (ignore response-headers))
                        (ok (eql status expected))
                        (let ((reply (ignore-errors (parse response))))
                          (if (= expected 200)
                              (ok (and reply (equal "雪" (gethash "id" reply))
                                       (gethash "result" reply)))
                              (ok (and reply (gethash "error" reply)
                                       (null (gethash "id" reply)))))))))
               (testing "a declared body of exactly the byte limit is accepted"
                 (check 200 :body body))
               (testing "an extra byte is rejected before JSON parsing"
                 (check 413 :body (concatenate '(vector (unsigned-byte 8)) body extra)))
               (testing "chunk boundaries may split a UTF-8 code point"
                 (let ((split (1+ (position #xe9 body))))
                   (check 200 :chunks (list (subseq body 0 split) (subseq body split)))))
               (testing "the byte limit spans chunks"
                 (check 413 :chunks (list body extra)))))
        (stop-http-server)))))

(deftest http-post-refuses-before-reading
  (let ((cl-mcp/src/http::*max-http-body-bytes* 8))
    (unwind-protect
         (multiple-value-bind (acceptor port)
             (start-http-server :host "127.0.0.1" :port 0 :token "test" :worker-pool nil)
           (declare (ignore acceptor))
           (flet ((check (expected media-type token)
                    ;; Only headers have been sent. The answer must arrive and the
                    ;; connection close without buffering or waiting for a body.
                    (multiple-value-bind (status headers response)
                        (sb-ext:with-timeout 3
                          (send-http-request port "POST" "/mcp" :connection "keep-alive"
                                             :headers (list (cons "Content-Length" "9")
                                                            (cons "Content-Type" media-type)
                                                            (cons "Authorization" token))))
                      (ok (eql status expected))
                      (ok (search "Connection: Close" headers :test #'char-equal))
                      (let ((reply (parse response)))
                        (ok (gethash "error" reply))
                        (ok (nth-value 1 (gethash "id" reply)))))))
             (check 413 "application/json" "Bearer test")
             (check 401 "application/json" "Bearer wrong")
             (check 415 "text/plain" "Bearer test")))
      (stop-http-server))))

(deftest http-non-post-body-framing
  (unwind-protect
       (multiple-value-bind (acceptor port)
           (start-http-server :port 0 :worker-pool nil)
         (declare (ignore acceptor))
         (flet ((reply-and-close (method expected &rest arguments)
                  (multiple-value-bind (status headers)
                      (handler-case
                          (sb-ext:with-timeout 1
                            (apply #'send-http-request port method "/mcp"
                                   :connection "keep-alive" arguments))
                        (sb-ext:timeout () (values :timeout "")))
                    (ok (eql expected status))
                    (ok (equalp "close" (%header-value headers "Connection"))))))
           (testing "methods with unread data keep their status and close immediately"
             (reply-and-close "GET" 405 :headers '(("Content-Length" . "1")))
             (reply-and-close "OPTIONS" 204 :chunks (list (sb-ext:string-to-octets "x"))))
           (testing "invalid framing is a client error"
             (reply-and-close "OPTIONS" 400 :headers '(("Content-Length" . "-1")))
             (reply-and-close "POST" 400 :headers '(("Content-Length" . "1x")
                                                    ("Content-Type" . "application/json")))))
         (testing "unframed and explicitly empty methods reuse the same socket"
           (let ((socket (usocket:socket-connect "127.0.0.1" port :element-type '(unsigned-byte 8))))
             (unwind-protect
                  (sb-ext:with-timeout 3
                    (dolist (headers '(nil (("Content-Length" . "00"))))
                      (ok (eql 204 (send-http-request port "OPTIONS" "/mcp" :headers headers
                                                      :connection "keep-alive" :socket socket))))
                    (ok (eql 405 (send-http-request port "GET" "/mcp" :socket socket))))
               (usocket:socket-close socket)))))
    (stop-http-server)))

(deftest http-reuses-connection-after-chunk-trailers
  (unwind-protect
       (multiple-value-bind (acceptor port)
           (start-http-server :host "127.0.0.1" :port 0 :token nil :worker-pool nil)
         (declare (ignore acceptor))
         (let ((socket (usocket:socket-connect "127.0.0.1" port :element-type '(unsigned-byte 8)))
               (init "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}")
               (ping "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"ping\"}")
               (headers '(("Content-Type" . "application/json"))))
           (unwind-protect
                (sb-ext:with-timeout 3
                  (multiple-value-bind (status response-headers response)
                      (send-http-request port "POST" "/mcp" :socket socket :connection "keep-alive"
                                         :headers headers
                                         :chunks (list (sb-ext:string-to-octets init)))
                    (ok (eql status 200))
                    (ok (gethash "result" (parse response)))
                    (let ((session (%header-value response-headers "Mcp-Session-Id")))
                      (multiple-value-bind (status final-headers response)
                          (send-http-request port "POST" "/mcp" :socket socket :body ping
                                             :headers (acons "Mcp-Session-Id" session headers))
                        (declare (ignore final-headers))
                        (ok (eql status 200))
                        (let ((reply (parse response)))
                          (ok (eql 2 (gethash "id" reply)))
                          (ok (gethash "result" reply)))))))
             (usocket:socket-close socket))))
    (stop-http-server)))

(deftest http-chunk-metadata-syntax
  (flet ((read-body (size-line &optional trailer)
           (let* ((crlf (coerce '(#\Return #\Newline) 'string))
                  (wire (format nil "~A~A~@[~A~A~]~A" size-line crlf trailer crlf crlf))
                  (stream (flexi-streams:make-in-memory-input-stream
                           (sb-ext:string-to-octets wire :external-format :ascii))))
             (handler-case (cl-mcp/src/http::%read-chunked-body stream 8)
               (cl-mcp/src/http::http-body-error (e)
                 (cl-mcp/src/http::body-error-status e))))))
    (ok (equalp #() (read-body "0;flag; value=\"a; \\\"b\\\"\"" "Example: ok")))
    (dolist (size-line '("0;" "0;=x" "0;name=;" "0;name=\"unfinished"))
      (ok (eql 400 (read-body size-line))))
    (dolist (trailer '("missing-colon" "bad name: value" ": unnamed"))
      (ok (eql 400 (read-body "0" trailer))))))

(deftest http-chunked-body-checks-the-size-before-payload
  (flet ((stream-for (wire)
           (flexi-streams:make-in-memory-input-stream
            (sb-ext:string-to-octets wire :external-format :ascii))))
    (let ((stream (stream-for (format nil "9~C~C" #\Return #\Newline))))
      (ok (eql 413 (handler-case (cl-mcp/src/http::%read-chunked-body stream 8)
                     (cl-mcp/src/http::http-body-error (e)
                       (cl-mcp/src/http::body-error-status e))))))
    (let* ((crlf (coerce '(#\Return #\Newline) 'string))
           (stream (stream-for (format nil "1;name=value~Ax~A0~ATrailer: ok~A~A!"
                                       crlf crlf crlf crlf crlf))))
      (ok (equalp #(120) (cl-mcp/src/http::%read-chunked-body stream 1)))
      (ok (= (char-code #\!) (read-byte stream))))))

(deftest http-post-malformed-utf-8
  (unwind-protect
       (multiple-value-bind (acceptor port)
           (start-http-server :host "127.0.0.1" :port 0 :token nil :worker-pool nil)
         (declare (ignore acceptor))
         (let* ((init "{\"jsonrpc\":\"2.0\",\"id\":\"x\",\"method\":\"initialize\",\"params\":{}}")
                (bad (sb-ext:string-to-octets init))
                (headers '(("Content-Type" . "application/json"))))
           (setf (aref bad (position (char-code #\x) bad)) #xff)
           (multiple-value-bind (status response-headers response)
               (send-http-request port "POST" "/mcp" :headers headers :body bad)
             (declare (ignore response-headers))
             (ok (eql status 400))
             (let ((error (ignore-errors (gethash "error" (parse response)))))
               (ok (and error (eql -32700 (gethash "code" error))))))
           (ok (eql 200 (send-http-request port "POST" "/mcp" :headers headers :body init)))))
    (stop-http-server)))

(deftest http-post-rejects-trailing-json-text
  (if (not (http-port-available-p))
      (ok t "port unavailable")
      (unwind-protect
           (multiple-value-bind (acceptor port)
               (start-http-server :host "127.0.0.1" :port 0 :token nil :worker-pool nil)
             (declare (ignore acceptor))
             (let ((init "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}")
                   (headers '(("Content-Type" . "application/json"))))
               (multiple-value-bind (status response-headers body)
                   (send-http-request port "POST" "/mcp" :headers headers
                                                        :body (concatenate 'string init " extra"))
                 (declare (ignore response-headers))
                 (let ((reply (yason:parse body)))
                   (ok (eql 400 status))
                   (ok (and (nth-value 1 (gethash "id" reply)) (null (gethash "id" reply))))
                   (ok (eql -32700 (and (gethash "error" reply)
                                       (gethash "code" (gethash "error" reply)))))))
               (ok (eql 200 (send-http-request port "POST" "/mcp" :headers headers :body init)))))
        (stop-http-server))))

(deftest loopback-host-recognizes-this-machine
  (let ((host-p #'cl-mcp/src/http::%loopback-host-p))
    (ok (funcall host-p "127.0.0.1:3000"))
    (ok (funcall host-p "localhost"))
    (ok (funcall host-p "LOCALHOST:80"))
    (ok (funcall host-p "[::1]:3000"))
    (ok (not (funcall host-p "localhost.evil.example")))
    (ok (not (funcall host-p "127.0.0.1.evil.example:3000")))
    (ok (not (funcall host-p "")))
    (ok (not (funcall host-p nil)))))

(deftest json-media-type-is-compared-whole
  (let ((json-p #'cl-mcp/src/http::%json-media-type-p))
    (ok (funcall json-p "application/json"))
    (ok (funcall json-p "Application/JSON"))
    (ok (funcall json-p "application/json; charset=utf-8"))
    (ok (funcall json-p " application/json ;charset=utf-8"))
    (ok (not (funcall json-p "text/plain; x=application/json")))
    (ok (not (funcall json-p "application/jsonp")))
    (ok (not (funcall json-p "application/json-seq")))
    (ok (not (funcall json-p "")))
    (ok (not (funcall json-p nil)))))

;;; Session timeout tests

(defun clear-all-sessions ()
  "Clear all sessions for test isolation."
  (bordeaux-threads:with-lock-held (*sessions-lock*)
    (clrhash *sessions*)))

(deftest session-timeout-default-is-24-hours
  (testing "*session-timeout-seconds* defaults to 86400 (24 hours)"
    (ok (eql *session-timeout-seconds* 86400))))

(deftest session-no-expiry-when-timeout-disabled
  (testing "Sessions do not expire when *session-timeout-seconds* is NIL"
    (let ((*session-timeout-seconds* nil))
      (unwind-protect
           (let* ((session (create-session))
                  (session-id (http-session-id session)))
             ;; Simulate old last-access time (1 hour ago)
             (setf (http-session-last-access session)
                   (- (get-universal-time) 3600))
             ;; Session should still be valid
             (ok (get-session session-id) "Session should not expire when timeout is NIL"))
        (clear-all-sessions)))))

(deftest session-expires-when-timeout-enabled
  (testing "Sessions expire after *session-timeout-seconds*"
    (let ((*session-timeout-seconds* 1))  ; 1 second timeout
      (unwind-protect
           (let* ((session (create-session))
                  (session-id (http-session-id session)))
             ;; Simulate old last-access time (2 seconds ago)
             (setf (http-session-last-access session)
                   (- (get-universal-time) 2))
             ;; Session should be expired
             (ok (null (get-session session-id))
                 "Session should expire when idle time exceeds timeout"))
        (clear-all-sessions)))))

(deftest session-valid-within-timeout
  (testing "Sessions remain valid within timeout period"
    (let ((*session-timeout-seconds* 60))  ; 60 second timeout
      (unwind-protect
           (let* ((session (create-session))
                  (session-id (http-session-id session)))
             ;; Session was just created, should be valid
             (ok (get-session session-id)
                 "Session should be valid within timeout period"))
        (clear-all-sessions)))))

(deftest get-session-updates-last-access
  (testing "get-session updates last-access timestamp"
    (let ((*session-timeout-seconds* nil))
      (unwind-protect
           (let* ((session (create-session))
                  (session-id (http-session-id session))
                  (old-time (- (get-universal-time) 100)))
             ;; Set old last-access time
             (setf (http-session-last-access session) old-time)
             ;; Call get-session
             (get-session session-id)
             ;; Last-access should be updated
             (ok (> (http-session-last-access session) old-time)
                 "get-session should update last-access timestamp"))
        (clear-all-sessions)))))

;;; ------------------------------------------------------------
;;; M4: HTTP Authentication Tests
;;; ------------------------------------------------------------

(deftest auth-token-generated-by-default
  (testing "start-http-server defaults to no auth token"
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (unwind-protect
             (progn
               (start-http-server :host "127.0.0.1" :port 0)
               (ok (null *http-auth-token*)
                   "Auth token should be NIL by default"))
          (stop-http-server)))))

(deftest auth-token-nil-disables-auth
  (testing "start-http-server with :token nil disables auth"
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (unwind-protect
             (progn
               (start-http-server :host "127.0.0.1" :port 0 :token nil)
               (ok (null *http-auth-token*)
                   "Auth token should be NIL when disabled"))
          (stop-http-server)))))

(deftest auth-token-custom-string
  (testing "start-http-server with :token string uses that string"
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (unwind-protect
             (progn
               (start-http-server :host "127.0.0.1" :port 0
                                  :token "my-secret-token")
               (ok (string= *http-auth-token* "my-secret-token")
                   "Auth token should match provided string"))
          (stop-http-server)))))

(deftest auth-token-cleared-on-stop
  (testing "stop-http-server clears the auth token"
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (progn
          (start-http-server :host "127.0.0.1" :port 0 :token "test-token")
          (ok (string= *http-auth-token* "test-token"))
          (stop-http-server)
          (ok (null *http-auth-token*)
              "Auth token should be NIL after stop")))))

(deftest auth-401-without-token-header
  (testing "POST /mcp without Authorization returns 401 when auth enabled"
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (unwind-protect
             (multiple-value-bind (acceptor port)
                 (start-http-server :host "127.0.0.1" :port 0
                                    :token "test-token")
               (declare (ignore acceptor))
               (sleep 0.1d0)
               (multiple-value-bind (status headers)
                   (handler-case
                       (send-http-request
                        port "POST" "/mcp"
                        :body (concatenate
                               'string
                               "{\"jsonrpc\":\"2.0\",\"id\":1,"
                               "\"method\":\"initialize\",\"params\":{}}")
                        :headers '(("Content-Type" . "application/json")
                                   ("Accept" . "application/json")))
                     (error () (values nil nil)))
                 (when status
                   (ok (eql status 401)
                       "Should return 401 without auth header")
                   (ok (search "Www-Authenticate" headers)
                       "Should include WWW-Authenticate header"))))
          (stop-http-server)))))

(deftest auth-401-with-wrong-token
  (testing "POST /mcp with wrong Bearer token returns 401"
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (unwind-protect
             (multiple-value-bind (acceptor port)
                 (start-http-server :host "127.0.0.1" :port 0
                                    :token "correct-token")
               (declare (ignore acceptor))
               (sleep 0.1d0)
               (let ((status
                       (handler-case
                           (send-http-request
                            port "POST" "/mcp"
                            :body (concatenate
                                   'string
                                   "{\"jsonrpc\":\"2.0\",\"id\":1,"
                                   "\"method\":\"initialize\",\"params\":{}}")
                            :headers '(("Content-Type" . "application/json")
                                       ("Accept" . "application/json")
                                       ("Authorization" . "Bearer wrong-token")))
                         (error () nil))))
                 (when status
                   (ok (eql status 401)
                       "Should return 401 with wrong token"))))
          (stop-http-server)))))

(deftest auth-200-with-correct-token
  (testing "POST /mcp with correct Bearer token returns 200"
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (unwind-protect
             (multiple-value-bind (acceptor port)
                 (start-http-server :host "127.0.0.1" :port 0
                                    :token "correct-token")
               (declare (ignore acceptor))
               (sleep 0.1d0)
               (multiple-value-bind (status headers body)
                   (handler-case
                       (send-http-request
                        port "POST" "/mcp"
                        :body (concatenate
                               'string
                               "{\"jsonrpc\":\"2.0\",\"id\":1,"
                               "\"method\":\"initialize\",\"params\":{}}")
                        :headers '(("Content-Type" . "application/json")
                                   ("Accept" . "application/json")
                                   ("Authorization" . "Bearer correct-token")))
                     (error () (values nil nil nil)))
                 (when status
                   (ok (eql status 200)
                       "Should return 200 with correct token")
                   (ok (search "Mcp-Session-Id" headers)
                       "Should include session ID")
                   (ok (search "\"result\"" body)
                       "Should return result"))))
          (stop-http-server)))))

(deftest auth-options-skips-auth
  (testing "OPTIONS /mcp does not require auth"
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (unwind-protect
             (multiple-value-bind (acceptor port)
                 (start-http-server :host "127.0.0.1" :port 0
                                    :token "test-token")
               (declare (ignore acceptor))
               (sleep 0.1d0)
               (let ((status
                       (handler-case
                           (send-http-request
                            port "OPTIONS" "/mcp"
                            :headers '(("Origin" . "http://localhost:8080")))
                         (error () nil))))
                 (when status
                   (ok (eql status 204)
                       "OPTIONS should return 204 without auth"))))
          (stop-http-server)))))

;;; ------------------------------------------------------------
;;; M8: Session Reference Counting Tests
;;; ------------------------------------------------------------

(deftest session-has-active-requests-slot
  (testing "http-session struct has active-requests slot defaulting to 0"
    (unwind-protect
         (let ((session (create-session)))
           (ok (zerop (http-session-active-requests session))
               "active-requests should default to 0"))
      (clear-all-sessions))))

(deftest session-has-active-requests-lock
  (testing "http-session struct has active-requests-lock slot"
    (unwind-protect
         (let ((session (create-session)))
           (ok (http-session-active-requests-lock session)
               "active-requests-lock should be non-NIL"))
      (clear-all-sessions))))

(deftest expired-session-not-removed-with-active-requests
  (testing "get-session does not remove expired session with active requests"
    (let ((*session-timeout-seconds* 1))
      (unwind-protect
           (let* ((session (create-session))
                  (session-id (http-session-id session)))
             ;; Simulate an active request
             (bordeaux-threads:with-lock-held
                 ((http-session-active-requests-lock session))
               (incf (http-session-active-requests session)))
             ;; Simulate old last-access time (expired)
             (setf (http-session-last-access session)
                   (- (get-universal-time) 10))
             ;; get-session should return NIL (expired) but NOT remove it
             (ok (null (get-session session-id))
                 "Should return NIL for expired session")
             ;; Session should still be in the table
             (bordeaux-threads:with-lock-held (*sessions-lock*)
               (ok (gethash session-id *sessions*)
                   "Session should remain in table when active requests > 0")))
        (clear-all-sessions)))))

(deftest expired-session-removed-when-no-active-requests
  (testing "get-session removes expired session when active-requests is 0"
    (let ((*session-timeout-seconds* 1))
      (unwind-protect
           (let* ((session (create-session))
                  (session-id (http-session-id session)))
             ;; No active requests (default 0)
             ;; Simulate old last-access time (expired)
             (setf (http-session-last-access session)
                   (- (get-universal-time) 10))
             ;; get-session should return NIL and remove it
             (ok (null (get-session session-id))
                 "Should return NIL for expired session")
             ;; Session should be removed from the table
             (bordeaux-threads:with-lock-held (*sessions-lock*)
               (ok (null (gethash session-id *sessions*))
                   "Session should be removed when no active requests")))
        (clear-all-sessions)))))

(deftest active-requests-increment-decrement
  (testing "active-requests counter can be safely incremented and decremented"
    (unwind-protect
         (let ((session (create-session)))
           (bordeaux-threads:with-lock-held
               ((http-session-active-requests-lock session))
             (incf (http-session-active-requests session)))
           (ok (= 1 (http-session-active-requests session))
               "Should be 1 after increment")
           (bordeaux-threads:with-lock-held
               ((http-session-active-requests-lock session))
             (incf (http-session-active-requests session)))
           (ok (= 2 (http-session-active-requests session))
               "Should be 2 after second increment")
           (bordeaux-threads:with-lock-held
               ((http-session-active-requests-lock session))
             (decf (http-session-active-requests session)))
           (ok (= 1 (http-session-active-requests session))
               "Should be 1 after decrement"))
      (clear-all-sessions))))

(deftest http-error-json-uses-nil-not-keyword-null
  (testing "%%http-error-json encodes id as JSON null (not :null literal)"
    (let ((json (cl-mcp/src/http::%http-error-json -32600 "Invalid Request")))
      ;; Must contain "id":null (YASON encodes NIL as bare null)
      (ok (search "\"id\":null" json)
          "id field should be JSON null")
      ;; If YASON encoded :null as a string it would produce \":null\" (quoted).
      ;; Verify there is no quoted \":null\" string literal in the output.
      (ok (not (search "\":null\"" json))
          "Should not contain quoted \":null\" string literal")
      ;; Verify it's valid JSON-RPC structure
      (ok (search "\"jsonrpc\":\"2.0\"" json)
          "Should contain jsonrpc version")
      (ok (search "\"error\"" json)
          "Should contain error object"))))

(deftest start-http-server-applies-tool-groups
  (testing "the tool-groups keyword reaches the registry"
    ;; cl-mcp:run is not the only way a server is started, and the optional
    ;; group would otherwise be reachable from the environment alone for
    ;; anyone starting the HTTP transport programmatically.
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (let ((groups-symbol (find-symbol "*ENABLED-TOOL-GROUPS*"
                                          "CL-MCP/SRC/TOOLS/REGISTRY")))
          (let ((previous (symbol-value groups-symbol)))
            (unwind-protect
                 (progn
                   (setf (symbol-value groups-symbol) nil)
                   (unwind-protect
                        (progn
                          (start-http-server :host "127.0.0.1" :port 0 :token nil
                                             :worker-pool nil
                                             :tool-groups (list :cl-spec))
                          (ok (equal '("CL-SPEC") (symbol-value groups-symbol))))
                     (stop-http-server))
                   (testing "and omitting it leaves the setting alone"
                     (setf (symbol-value groups-symbol) (list "SOMETHING"))
                     (unwind-protect
                          (progn
                            (start-http-server :host "127.0.0.1" :port 0
                                               :token nil :worker-pool nil)
                            (ok (equal '("SOMETHING")
                                       (symbol-value groups-symbol))))
                       (stop-http-server))))
              (setf (symbol-value groups-symbol) previous)))))))

(defun %header-value (headers name)
  "Return the value of header NAME in the raw HEADERS string, or NIL."
  (let ((start (search (format nil "~A: " name) headers :test #'char-equal)))
    (when start
      (let* ((from (+ start (length name) 2))
             (end (position-if (lambda (c) (member c '(#\Return #\Newline))) headers
                               :start from)))
        (subseq headers from end)))))

(deftest http-negotiated-session
  (unwind-protect
       (multiple-value-bind (acceptor port)
           (start-http-server :host "127.0.0.1" :port 0 :token nil :worker-pool nil)
         (declare (ignore acceptor))
         (let ((id nil)
               (init "{\"jsonrpc\":\"2.0\",\"method\":\"initialize\"")
               (ping "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"ping\"}")
               (notice "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")
               (response "{\"jsonrpc\":\"2.0\",\"id\":7,\"result\":{}}"))
           (flet ((request (method &optional body version)
                    (send-http-request
                     port method "/mcp" :body body
                     :headers (append '(("Content-Type" . "application/json"))
                                      (when id (list (cons "Mcp-Session-Id" id)))
                                      (when version (list (cons "MCP-Protocol-Version" version)))))))
             (testing "failed initialization never publishes a session"
               (let ((before (hash-table-count *sessions*)))
                 (dolist (body (list (concatenate 'string init "}")
                                     (concatenate 'string init ",\"id\":false}")
                                     (concatenate 'string init ",\"id\":3,\"params\":42}")
                                     "{\"jsonrpc\":\"1.0\",\"method\":\"initialize\",\"id\":3}"))
                   (multiple-value-bind (status headers reply) (request "POST" body)
                     (ok (= 400 status))
                     (ok (null (%header-value headers "Mcp-Session-Id")))
                     (ok (gethash "error" (parse reply)))))
                 (ok (= before (hash-table-count *sessions*)))))
             (multiple-value-bind (status headers reply)
                 (request "POST" (concatenate 'string init
                                              ",\"id\":1,\"params\":{\"protocolVersion\":"
                                              "\"2025-03-26\"}}"))
               (ok (= 200 status))
               (ok (equal "2025-03-26" (gethash "protocolVersion" (gethash "result" (parse reply)))))
               (setf id (%header-value headers "Mcp-Session-Id"))
               (ok id))
             (testing "an established session cannot negotiate a second version"
               (multiple-value-bind (status headers reply)
                   (request "POST" (concatenate 'string init ",\"id\":8}"))
                 (ok (= 400 status))
                 (ok (null (%header-value headers "Mcp-Session-Id")))
                 (ok (gethash "error" (parse reply)))))
             (testing "subsequent methods validate the negotiated version"
               (dolist (method '("POST" "GET" "DELETE"))
                 (dolist (version '("2025-06-18" "unknown"))
                   (ok (= 400 (request method (when (equal "POST" method) ping) version))))))
             (testing "one-way messages have an empty HTTP response"
               (dolist (body (list notice response (format nil "[~A,~A]" notice response)))
                 (multiple-value-bind (status headers reply) (request "POST" body "2025-03-26")
                   (declare (ignore headers))
                   (ok (= 202 status))
                   (ok (equal "" reply)))))
             (testing "batch requests return one answer per request"
               (multiple-value-bind (status headers reply)
                   (request "POST" (format nil "[~A,~A,~A]" notice ping response))
                 (declare (ignore headers))
                 (ok (= 200 status))
                 (let ((answers (parse reply)))
                   (ok (and (vectorp answers) (= 1 (length answers))
                            (eql 2 (gethash "id" (aref answers 0))))))))
             (testing "the wire preserves presence of array arguments in a batch"
               (let ((call "{\"jsonrpc\":\"2.0\",\"method\":\"tools/call\",
                            \"params\":{\"name\":\"run-tests\",\"arguments\":{
                            \"system\":\"cl-mcp/tests/utils/strings-test\",\"tests\":~A}},
                            \"id\":~D}"))
                 (multiple-value-bind (status headers reply)
                     (request "POST" (format nil "[~A,~A,~A]"
                                              (format nil call "false" 20)
                                              (format nil call "null" 21)
                                              (format nil call "[]" 22)))
                   (declare (ignore headers))
                   (ok (= 200 status))
                   (let ((answers (parse reply)))
                     (ok (and (vectorp answers) (= 3 (length answers))))
                     (loop for index from 0 to 1
                           for answer = (aref answers index)
                           for error = (gethash "error" answer)
                           do (ok (eql (+ 20 index) (gethash "id" answer)))
                              (ok (and error (eql -32602 (gethash "code" error))))
                              (ok (and error (equal "tests must be an array"
                                                    (gethash "message" error)))))
                     (let ((result (gethash "result" (aref answers 2))))
                       (ok (and result (equal "unresolved"
                                              (gethash "framework" result)))))))))
             (testing "both ping requests receive their own result"
               (multiple-value-bind (status headers reply)
                   (request "POST" (format nil "[~A,~A]" ping
                                           "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"ping\"}"))
                 (declare (ignore headers))
                 (ok (= 200 status))
                 (let ((answers (parse reply)))
                   (ok (equal '(2 3) (map 'list (lambda (item) (gethash "id" item)) answers)))
                   (ok (every (lambda (item) (hash-table-p (gethash "result" item))) answers)))))
             (multiple-value-bind (status headers) (request "OPTIONS")
               (ok (= 204 status))
               (let ((allowed (%header-value headers "Access-Control-Allow-Headers")))
                 (ok (search "MCP-Protocol-Version" allowed :test #'char-equal))
                 (ok (search "Mcp-Expected-Worker-Generation" allowed :test #'char-equal))))
             (multiple-value-bind (status headers) (request "PUT")
               (ok (= 405 status))
               (ok (%header-value headers "Allow")))
             (ok (= 204 (request "DELETE")))
             (ok (= 404 (request "DELETE")))
             (testing "November 2025 accepts an error response with an omitted id"
               (setf id nil)
               (multiple-value-bind (status headers)
                   (request "POST" (concatenate 'string init ",\"id\":1,\"params\":"
                                                "{\"protocolVersion\":\"2025-11-25\"}}"))
                 (ok (= 200 status))
                 (setf id (%header-value headers "Mcp-Session-Id")))
               (multiple-value-bind (status headers reply)
                   (request "POST" (concatenate 'string "{\"jsonrpc\":\"2.0\",\"error\":"
                                                "{\"code\":-32700,\"message\":\"Parse error\"}}"))
                 (declare (ignore headers))
                 (ok (= 202 status))
                 (ok (equal "" reply)))))))
    (stop-http-server)))

(deftest http-cancellation-stops-a-running-clgrep-search
  (testing "notifications/cancelled, posted while a search runs, ends it (issue #286)"
    (if (not (http-port-available-p))
        (ok t "port unavailable")
        (let* ((root (asdf:system-source-directory :cl-mcp))
               (dir (merge-pathnames "tests/tmp/http-clgrep-cancel/" root))
               (previous-pool cl-mcp/src/proxy:*use-worker-pool*))
          (ensure-directories-exist dir)
          (with-open-file (out (merge-pathnames "runaway.lisp" dir)
                               :direction :output :if-exists :supersede)
            ;; Forty a's and a b: (a*)*[^ab] backtracks on it without end.
            (format out "(defun runaway ()~%  \"~%~Ab~%\")~%"
                    (make-string 40 :initial-element #\a)))
          (unwind-protect
               (multiple-value-bind (acceptor port)
                   (start-http-server :host "127.0.0.1" :port 0 :token nil
                                      :worker-pool nil)
                 (declare (ignore acceptor))
                 (flet ((post (body &optional session)
                          (send-http-request
                           port "POST" "/mcp"
                           :body body
                           :headers (append
                                     '(("Content-Type" . "application/json")
                                       ("Accept" . "application/json, text/event-stream"))
                                     (and session (list (cons "Mcp-Session-Id" session)))))))
                   (let ((session (multiple-value-bind (status headers)
                                      (post (concatenate
                                             'string
                                             "{\"jsonrpc\":\"2.0\",\"id\":1,"
                                             "\"method\":\"initialize\",\"params\":{}}"))
                                    (declare (ignore status))
                                    (%header-value headers "Mcp-Session-Id")))
                         (answer nil)
                         (search nil))
                     (ok session "initialize gave a session id")
                     (post (format nil "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/call\",~
\"params\":{\"name\":\"fs-set-project-root\",\"arguments\":{\"path\":~S}}}"
                                   (uiop:native-namestring root))
                           session)
                     (setf search
                           (bordeaux-threads:make-thread
                            (lambda ()
                              (setf answer
                                    (nth-value
                                     2 (post (format nil "{\"jsonrpc\":\"2.0\",\"id\":5,~
\"method\":\"tools/call\",\"params\":{\"name\":\"clgrep-search\",\"arguments\":~
{\"pattern\":\"(a*)*[^ab]\",\"path\":~S,\"timeout_seconds\":60}}}"
                                                     (uiop:native-namestring dir))
                                             session))))
                            :name "http-test-clgrep-search"))
                     (unwind-protect
                          (progn
                            (ok (cl-mcp/src/utils/deadline:wait-until
                                 (lambda ()
                                   (gethash (cons session 5)
                                            cl-mcp/src/inline-cancel::*regions*))
                                 :timeout 10)
                                "the search is running")
                            (post (concatenate
                                   'string
                                   "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/cancelled\","
                                   "\"params\":{\"requestId\":5}}")
                                  session)
                            (ok (cl-mcp/src/utils/deadline:wait-until
                                 (lambda () (not (bordeaux-threads:thread-alive-p search)))
                                 :timeout 5)
                                "the search's response came within five seconds")
                            (ok (and answer (search "cancelled" answer)
                                     (search "\"isError\":true" answer))
                                (format nil "it says it was cancelled: ~A" answer)))
                       (when (bordeaux-threads:thread-alive-p search)
                         (ignore-errors (bordeaux-threads:destroy-thread search)))))))
            (stop-http-server)
            (setf cl-mcp/src/proxy:*use-worker-pool* previous-pool)
            (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))))

(deftest http-generation-stays-with-the-worker-that-produced-the-report
  ;; CLOS-DESCRIBE may return its first report even when the verification RPC fails.
  (dolist (expected '(nil "1"))
    (let ((hunchentoot:*reply* (make-instance 'hunchentoot:reply))
          (check (cl-mcp/src/http::%http-worker-generation-check expected))
          (original (make-worker :id 1)))
      (ok (funcall check original))
      (ok (funcall check original) "same-worker verification is allowed")
      (ok (not (funcall check (make-worker :id 2))) "verification cannot cross images")
      (ok (equal "1" (hunchentoot:header-out :mcp-worker-generation))))))

(deftest http-generation-guards-state-after-discarded-cancellation
  (if (not (and (http-port-available-p) (spawn-available-p)))
      (ok t "HTTP or SBCL launcher unavailable")
      (let ((previous-pool cl-mcp/src/proxy:*use-worker-pool*)
            (session nil) (running nil) (queued nil))
        (unwind-protect
             (multiple-value-bind (acceptor port)
                 (start-http-server :host "127.0.0.1" :port 0 :token nil :worker-pool t)
               (declare (ignore acceptor))
               (labels ((post (message &optional expected)
                          (send-http-request
                           port "POST" "/mcp" :body (encode-json-line message)
                           :headers (append
                                     '(("Content-Type" . "application/json")
                                       ("Origin" . "http://localhost:8080"))
                                     (when session (list (cons "Mcp-Session-Id" session)))
                                     (when expected
                                       (list (cons "Mcp-Expected-Worker-Generation" expected))))))
                        (call (id code &optional expected)
                          (multiple-value-list
                           (post (make-ht "jsonrpc" "2.0" "id" id "method" "tools/call"
                                          "params" (make-ht "name" "repl-eval"
                                                            "arguments" (make-ht "code" code)))
                                 expected)))
                        (reply (response)
                          ;; Run assertions on the test thread, including for concurrent calls.
                          (destructuring-bind (status headers body) response
                            (ok (= status 200))
                            (ok (equal "http://localhost:8080"
                                       (%header-value headers "Access-Control-Allow-Origin")))
                            (ok (search "Mcp-Worker-Generation"
                                        (%header-value headers "Access-Control-Expose-Headers")
                                        :test #'char-equal))
                            (values (gethash "result" (parse body))
                                    (%header-value headers "Mcp-Worker-Generation"))))
                        (await (id phase)
                          (cl-mcp/src/utils/deadline:wait-until
                           (lambda ()
                             (let ((record (find-request session id)))
                               (and record (eq phase (request-phase record)))))
                           :timeout 10))
                        (cancel (id)
                          (post (make-ht "jsonrpc" "2.0" "method" "notifications/cancelled"
                                         "params" (make-ht "requestId" id)))))
                 (setf session
                       (%header-value
                        (nth-value 1 (post (make-ht "jsonrpc" "2.0" "id" 1
                                                   "method" "initialize" "params" (make-ht))))
                        "Mcp-Session-Id"))
                 (multiple-value-bind (first generation)
                     (reply (call 2 "(defparameter *audit-counter* 41)"))
                   (ok (not (gethash "isError" first)))
                   (ok (and generation (plusp (length generation))))
                   (let ((worker (find-session-worker session)))
                     (setf running (bt:make-thread
                                    (lambda () (call 3 "(sleep 60)" generation))))
                     (ok (await 3 :executing))
                     (setf queued (bt:make-thread
                                   (lambda () (call 4 "(incf *audit-counter*)" generation))))
                     (ok (await 4 :waiting-to-send))
                     (ok (= 202 (cancel 4)))
                     (let ((answer (reply (bt:join-thread queued))))
                       (ok (equal "not-executed" (gethash "execution_status" answer))))
                     (ok (eq worker (find-session-worker session)))
                     (ok (await 3 :executing))
                     (ok (= 202 (cancel 3)))
                     (let ((answer (reply (bt:join-thread running))))
                       (ok (equal "execution-unknown" (gethash "execution_status" answer)))))
                   ;; Only use the generation from before either cancellation.
                   (multiple-value-bind (refused replacement)
                       (reply (call 5 "(defparameter *replayed* t)" generation))
                     (ok (and replacement (not (equal generation replacement))))
                     (ok (equal "not-executed" (gethash "execution_status" refused)))
                     (ok (search "generation" (encode-json-line refused)))
                     (let* ((probe "(or (boundp '*replayed*) (boundp '*audit-counter*))")
                            (answer (reply (call 6 probe replacement)))
                            (text (gethash "text" (aref (gethash "content" answer) 0))))
                       (ok (not (gethash "isError" answer)))
                       (ok (equal "nil" text) "no replay, side effect or repeated reset"))))))
          (stop-http-server)
          (dolist (thread (list queued running))
            (when (and thread (bt:thread-alive-p thread))
              (ignore-errors (bt:destroy-thread thread))))
          (setf cl-mcp/src/proxy:*use-worker-pool* previous-pool)))))

(defun %exercise-repl-queue (port session active sibling)
  "Hold one evaluation until the test releases it. Exercise both REPLs in SESSION."
  (with-fixture-directory (directory)
    (let ((gate (merge-pathnames "released" directory))
          (threads nil))
      (labels ((post (message)
                 (send-http-request
                  port "POST" "/mcp" :body (encode-json-line message)
                  :headers (list (cons "Content-Type" "application/json")
                                 (cons "Mcp-Session-Id" session))))
               (call (id agent code &rest options)
                 (let* ((args (apply #'make-ht "code" code options))
                        (params (make-ht "name" "repl-eval" "arguments" args)))
                   (when agent (setf (gethash "agent_id" args) agent))
                   (gethash "result"
                            (parse (nth-value 2
                                     (post (make-ht "jsonrpc" "2.0" "id" id
                                                    "method" "tools/call" "params" params)))))))
               (start (id phase code &rest options)
                 (let ((thread (bt:make-thread
                                (lambda () (apply #'call id active code options)))))
                   (push thread threads)
                   (unless (cl-mcp/src/utils/deadline:wait-until
                            (lambda ()
                              (let ((record (find-request session id)))
                                (and record (eq phase (request-phase record)))))
                            :timeout 10)
                     (error "Request ~D never reached ~S" id phase))
                   thread))
               (summary (answer)
                 (gethash "summary" (gethash "structuredContent" answer)))
               (timing (answer outcome &optional status)
                 (let ((data (gethash "structuredContent" answer)))
                   (ok (equal outcome (gethash "outcome" data)))
                   (dolist (row (list answer data))
                     (ok (typep (gethash "queue_wait_ms" row) '(integer 0 *)))
                     (ok (equal status (gethash "execution_status" row)))
                     (if (equal status "not-executed")
                         (ok (not (nth-value 1 (gethash "evaluation_ms" row))))
                         (ok (typep (gethash "evaluation_ms" row) '(integer 0 *))))))))
        (unwind-protect
             (progn
               (let* ((code "(progn (defparameter *queue-counter* 11) (sb-posix:getpid))")
                      (left (call 2 active code))
                      (right (call 3 sibling code)))
                 (dolist (answer (list left right))
                   (ok (not (gethash "isError" answer)))
                   (ok (not (nth-value 1 (gethash "queue_wait_ms" answer)))))
                 (ok (not (equal (summary left) (summary right))) "separate worker processes"))
               (let* ((code (format nil "(progn
                           (unless (cl-mcp/src/utils/deadline:wait-until
                                    (lambda () (probe-file ~S)) :timeout 20)
                             (error \"Queue gate timed out\"))
                           (incf *queue-counter*))" gate))
                      (running (start 4 :executing code))
                      (next (start 5 :waiting-to-send "(incf *queue-counter* 10)"
                                   "queue_timeout_seconds" 15 "timeout_seconds" 0.3d0))
                      (cancelled (start 6 :waiting-to-send "(incf *queue-counter* 1000)"
                                        "queue_timeout_seconds" 10)))
                 (ok (= 202 (post (make-ht "jsonrpc" "2.0" "method" "notifications/cancelled"
                                          "params" (make-ht "requestId" 6)))))
                 (let ((answer (bt:join-thread cancelled)))
                   (timing answer "worker-error" "not-executed")
                   (ok (not (gethash "queue_timed_out" answer))))
                 ;; NEXT waits longer than its own evaluation budget.
                 (let ((answer (call 7 active "(incf *queue-counter* 10000)"
                                     "queue_timeout_seconds" 0.45d0 "timeout_seconds" 1)))
                   (timing answer "worker-error" "not-executed")
                   (ok (gethash "isError" answer))
                   (ok (eq t (gethash "queue_timed_out" answer)))
                   (ok (eq t (gethash "queue_timed_out" (gethash "structuredContent" answer)))))
                 (ok (equal "111" (summary (call 8 sibling "(incf *queue-counter* 100)"
                                                "queue_timeout_seconds" 1))))
                 (ok (and (bt:thread-alive-p running) (bt:thread-alive-p next)))
                 (with-open-file (out gate :direction :output) (write-line "go" out))
                 (ok (equal "12" (summary (bt:join-thread running))))
                 (let ((answer (bt:join-thread next)))
                   (timing answer "returned")
                   (ok (equal "22" (summary answer)))
                   (ok (> (gethash "queue_wait_ms" answer) 300))))
               (let* ((code "(progn (sleep 10) (incf *queue-counter*))")
                      (answer (call 9 active code "queue_timeout_seconds" 1
                                    "timeout_seconds" 0.1d0)))
                 (timing answer "timeout" "execution-unknown")
                 (ok (>= (gethash "evaluation_ms" answer) 90))
                 (ok (not (gethash "queue_timed_out" answer))))
               (let ((answer (call 10 active "(list *queue-counter*)"
                                   "queue_timeout_seconds" 1 "retain_result" 'yason:false)))
                 (timing answer "returned")
                 (ok (equal "(22)" (summary answer)))
                 (ok (not (gethash "result_object_id" answer)))
                 (ok (not (gethash "result_preview" answer)))))
          (unless (probe-file gate)
            (with-open-file (out gate :direction :output) (write-line "go" out)))
          (dolist (thread threads)
            (when (bt:thread-alive-p thread)
              (bt:join-thread thread))))))))

(deftest http-repl-queue-deadlines-are-local-to-each-worker
  (if (not (and (http-port-available-p) (spawn-available-p)))
      (ok t "HTTP or SBCL launcher unavailable")
      (let ((previous-pool cl-mcp/src/proxy:*use-worker-pool*))
        (unwind-protect
             (multiple-value-bind (acceptor port)
                 (start-http-server :host "127.0.0.1" :port 0 :token nil :worker-pool t)
               (declare (ignore acceptor))
               (let* ((params (make-ht "protocolVersion" "2025-11-25"))
                      (request (make-ht "jsonrpc" "2.0" "id" 1 "method" "initialize"
                                        "params" params))
                      (headers (nth-value 1
                                 (send-http-request
                                  port "POST" "/mcp" :body (encode-json-line request)
                                  :headers '(("Content-Type" . "application/json")))))
                      (session (%header-value headers "Mcp-Session-Id")))
                 (ok cl-mcp/src/proxy:*use-worker-pool*
                     "initialize preserves the server's explicit pool setting")
                 (%exercise-repl-queue port session nil "dedicated")
                 (%exercise-repl-queue port session "dedicated" nil)))
          (stop-http-server)
          (setf cl-mcp/src/proxy:*use-worker-pool* previous-pool)))))

(deftest idle-http-worker-expires-without-ending-the-session
  (if (not (spawn-available-p))
      (ok t "no worker launcher")
      (let ((cl-mcp/src/proxy:*use-worker-pool* t)
            (cl-mcp/src/pool::*max-pool-size* 1)
            (cl-mcp/src/pool::*http-worker-idle-seconds* 900))
        (cl-mcp/tests/test-helpers:with-pool ()
          (let* ((session (create-session))
                 (id (http-session-id session))
                 (cl-mcp/src/proxy:*current-session-id* id))
            (flet ((eval-on-worker (n)
                     (cl-mcp/src/proxy:proxy-to-worker n "worker/eval"
                                                       (make-ht "code" "42")))
                   (sweep ()
                     (cl-mcp/src/pool::%expire-idle-dedicated-workers
                      (+ (get-internal-real-time) (* 3600 internal-time-units-per-second)))))
              (unwind-protect
                   (progn
                     (get-session id :acquire t)
                     (ok (not (gethash "isError" (eval-on-worker 1))))
                     (cl-mcp/src/http::%release-session-request session)
                     (let ((worker (find-session-worker id))
                           (info (aref (cl-mcp/src/pool:pool-worker-info) 0)))
                       (ok (typep (gethash "idle_seconds" info) '(integer 0)))
                       (get-session id :acquire t)
                       (get-session id :acquire t)
                       (cl-mcp/src/http::%release-session-request session)
                       (sweep)
                       (ok (eq worker (find-session-worker id)) "the last call is still active")
                       (cl-mcp/src/http::%release-session-request session))
                     (sweep)
                     (ok (null (find-session-worker id)))
                     (ok (eq session (get-session id :acquire t)))
                     (let ((reply (eval-on-worker 2)))
                       (ok (equal "not-executed" (gethash "execution_status" reply)))
                       (ok (search "HTTP worker idle timeout" (encode-json-line reply))))
                     (ok (not (gethash "isError" (eval-on-worker 3))))
                     (cl-mcp/src/http::%release-session-request session))
                (cl-mcp/src/http::delete-session id))))))))

(deftest http-cancels-agent-repl-requests-and-releases-workers-on-delete
  (if (not (and (http-port-available-p) (spawn-available-p)))
      (ok t "HTTP or SBCL launcher unavailable")
      (let ((previous-pool cl-mcp/src/proxy:*use-worker-pool*)
            (runner nil))
        (unwind-protect
             (multiple-value-bind (acceptor port)
                 (start-http-server :host "127.0.0.1" :port 0 :token nil :worker-pool t)
               (declare (ignore acceptor))
               (labels ((post (request &optional session)
                          (send-http-request
                           port "POST" "/mcp" :body (encode-json-line request)
                           :headers (append
                                     '(("Content-Type" . "application/json")
                                       ("Accept" . "application/json, text/event-stream"))
                                     (and session (list (cons "Mcp-Session-Id" session))))))
                        (request (id method params)
                          (make-ht "jsonrpc" "2.0" "id" id "method" method "params" params))
                        (tool (id name args session)
                          (parse (nth-value 2
                                   (post (request id "tools/call"
                                                  (make-ht "name" name "arguments" args))
                                         session))))
                        (worker-session-id (state agent-id)
                          (bordeaux-threads:with-lock-held
                              ((cl-mcp/src/state:repl-sessions-lock state))
                            (cl-mcp/src/tools/repl-session::repl-session-id
                             (gethash agent-id (cl-mcp/src/state:repl-sessions state))))))
                 (let* ((headers (nth-value 1 (post (request 1 "initialize" (make-ht)))))
                        (session (%header-value headers "Mcp-Session-Id"))
                        (state (cl-mcp/src/http::http-session-state (get-session session)))
                        (left "review")
                        (right "implementation")
                        (answer nil))
                   (ok (gethash "result" (tool 2 "repl-eval"
                                              (make-ht "agent_id" right "code" "42") session)))
                   (let* ((right-id (worker-session-id state right))
                          (worker (find-session-worker right-id)))
                     (cl-mcp/src/http::delete-session right-id)
                     (ok (and worker (eq worker (find-session-worker right-id)))
                         "an unknown HTTP session cannot release a dedicated worker")
                     (ok (nth-value 1 (cl-mcp/src/project-root:session-project-root right-id))
                         "an unknown HTTP session cannot erase a dedicated REPL's root")
                     (setf runner
                           (bordeaux-threads:make-thread
                            (lambda ()
                              (setf answer (tool 3 "repl-eval"
                                                 (make-ht "agent_id" left "code" "(sleep 30)")
                                                 session)))
                            :name "http-test-dedicated-repl"))
                     (ok (cl-mcp/src/utils/deadline:wait-until
                          (lambda ()
                            (let ((record (find-request session 3)))
                              (and record (eq :executing (request-phase record)))))
                          :timeout 5)
                         "the first call is tracked under the parent MCP session")
                     (let* ((left-id (worker-session-id state left))
                            (closed (tool 4 "repl-close" (make-ht "agent_id" left) session))
                            (result (gethash "result" closed))
                            (data (and result (gethash "structuredContent" result))))
                       (ok (and data (gethash "closed" data)))
                       (ok (find-session-worker left-id)
                           "close preserves the admitted call's worker")
                       (let* ((refused (tool 5 "repl-eval" (make-ht "agent_id" left "code" "nil")
                                            session))
                              (result (gethash "result" refused)))
                         (ok (and result (gethash "isError" result))
                             "close immediately refuses new calls"))
                       (post (make-ht "jsonrpc" "2.0" "method" "notifications/cancelled"
                                      "params" (make-ht "requestId" 3))
                             session)
                       (ok (cl-mcp/src/utils/deadline:wait-until
                            (lambda () (not (bordeaux-threads:thread-alive-p runner))) :timeout 5)
                           "cancelling by request ID stops the dedicated worker")
                       (let ((payload (and answer (gethash "result" answer))))
                         (ok (and payload (gethash "isError" payload))
                             "the cancelled request returns a tool error")
                         (when payload
                           (ok (search "cancelled"
                                       (gethash "text" (aref (gethash "content" payload) 0))))))
                       (ok (null (find-session-worker left-id))
                           "closing releases the worker on exit")
                       (ok (not (nth-value 1 (cl-mcp/src/project-root:session-project-root
                                             left-id)))
                           "closing removes the REPL's root on exit"))
                     (ok (find-session-worker right-id) "the sibling worker is still assigned")
                     (ok (= 204 (send-http-request
                                 port "DELETE" "/mcp"
                                 :headers (list (cons "Mcp-Session-Id" session)))))
                     (ok (null (find-session-worker right-id))
                         "ending the HTTP session releases its dedicated workers")))))
          (when (and runner (bordeaux-threads:thread-alive-p runner))
            (ignore-errors (bordeaux-threads:destroy-thread runner)))
          (stop-http-server)
          (setf cl-mcp/src/proxy:*use-worker-pool* previous-pool)))))
