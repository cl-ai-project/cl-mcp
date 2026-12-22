;;;; src/http.lisp
;;;; MCP Streamable HTTP Transport using Hunchentoot

(defpackage #:cl-mcp/src/http
  (:use #:cl)
  (:import-from #:cl-mcp/src/tools/repl-session #:close-repl-sessions)
  (:import-from #:cl-mcp/src/log #:log-event)
  (:import-from #:cl-mcp/src/protocol #:make-state #:process-json-message
                #:protocol-version)
  (:import-from #:cl-mcp/src/proxy #:*use-worker-pool* #:*worker-generation-check*)
  (:import-from #:cl-mcp/src/worker-client #:worker-id)
  (:import-from #:cl-mcp/src/tools/registry #:set-enabled-tool-groups)
  (:import-from #:cl-mcp/src/pool
                #:initialize-pool #:shutdown-pool #:release-session #:set-http-worker-idle
                #:%warn-if-init-without-pool)
  (:import-from #:cl-mcp/src/project-root #:forget-session-project-root)
  (:import-from #:bordeaux-threads #:make-lock #:with-lock-held)
  (:import-from #:hunchentoot)
  (:import-from #:flexi-streams #:flexi-stream-stream #:flexi-stream-bound)
  (:import-from #:chunga #:chunked-stream-stream)
  (:import-from #:cl-mcp/src/wire/framing #:+max-json-line-bytes+)
  (:import-from #:cl-mcp/src/utils/sanitize #:decode-json-text #:encode-json-line)
  (:import-from #:cl-mcp/src/utils/random #:generate-random-hex-string)
  (:import-from #:cl-mcp/src/utils/nesting #:json-too-deep-p #:+max-json-nesting+)
  (:export
   #:*http-server*
   #:*http-server-port*
   #:*http-auth-token*
   #:http-server-running-p
   #:start-http-server
   #:stop-http-server))

(in-package #:cl-mcp/src/http)

;;; ------------------------------------------------------------
;;; Server State
;;; ------------------------------------------------------------

(defparameter *http-server* nil
  "The Hunchentoot acceptor instance.")

(defparameter *http-server-port* nil
  "Port number of the currently running HTTP server.")

(defparameter *http-auth-token* nil
  "Bearer token for HTTP authentication.
When non-NIL, all requests (except OPTIONS) must include an
Authorization: Bearer <token> header matching this value.
Set automatically by START-HTTP-SERVER.")

;;; ------------------------------------------------------------
;;; Session Management
;;; ------------------------------------------------------------

(defvar *sessions* (make-hash-table :test #'equal)
  "Hash table mapping session-id to server-state.")

(defvar *sessions-lock* (bordeaux-threads:make-lock "sessions-lock")
  "Lock for thread-safe session access.")

(defparameter *session-timeout-seconds*
  86400
  "Session expiration time in seconds.  Default is 86400 (24 hours).
When a session has been idle longer than this, the next access
evicts it and releases the associated worker process.  Set to NIL
to disable timeout (not recommended — leaked sessions consume
100-500MB each via their worker process).")

(defstruct http-session
  "HTTP session containing MCP state and metadata."
  (id "" :type string)
  (state nil)
  (created-at (get-universal-time) :type integer)
  (last-access (get-universal-time) :type integer)
  (active-requests 0 :type integer)
  (active-requests-lock (bordeaux-threads:make-lock "active-requests")))

(defun generate-session-id ()
  "Generate a random session ID as a 64-character hex string."
  (generate-random-hex-string 32))

(defun %generate-auth-token ()
  "Generate a random auth token as a 64-character hex string."
  (generate-random-hex-string 32))

(defun %check-auth ()
  "Validate the Authorization: Bearer header against *http-auth-token*.
Returns T if auth passes (token matches or auth is disabled).
When auth fails, sets 401 status with WWW-Authenticate header and
returns NIL."
  (when (null *http-auth-token*)
    (return-from %check-auth t))
  (let* ((auth-header (get-header :authorization))
         (prefix "Bearer ")
         (prefix-len (length prefix)))
    (cond
      ((null auth-header)
       (setf (hunchentoot:return-code*) 401)
       (set-header :www-authenticate "Bearer")
       nil)
      ((and (> (length auth-header) prefix-len)
            (string= auth-header prefix :end1 prefix-len)
            (string= (subseq auth-header prefix-len) *http-auth-token*))
       t)
      (t
       (setf (hunchentoot:return-code*) 401)
       (set-header :www-authenticate "Bearer")
       nil))))

(defun get-session (session-id &key acquire)
  "Get session by ID, returning NIL if not found or expired.
When *session-timeout-seconds* is NIL, sessions never expire.
Expired sessions with active requests are NOT removed from the table;
they will be cleaned up once all in-flight requests complete.

With ACQUIRE, a session returned is counted as having one more request in
flight, in the same critical section that found it, so a DELETE-SESSION after
this call sees the request (see %RELEASE-SESSION-REQUEST)."
  (let ((result nil)
        (expired-session nil))
    (bordeaux-threads:with-lock-held (*sessions-lock*)
      (let ((session (gethash session-id *sessions*)))
        (when session
          (let ((now (get-universal-time)))
            (cond
              ((null *session-timeout-seconds*)
               (setf (http-session-last-access session) now)
               (setf result session))
              ((> (- now (http-session-last-access session))
                  *session-timeout-seconds*)
               ;; Expired — but do not remove if requests are in flight
               (let ((active
                       (bordeaux-threads:with-lock-held
                           ((http-session-active-requests-lock session))
                         (http-session-active-requests session))))
                 (when (zerop active)
                   (remhash session-id *sessions*)
                   (setf expired-session session))))
              (t
               (setf (http-session-last-access session) now)
               (setf result session)))))
        (when (and result acquire)
          (bordeaux-threads:with-lock-held
              ((http-session-active-requests-lock result))
            (when (and *use-worker-pool* (zerop (http-session-active-requests result)))
              (set-http-worker-idle session-id nil))
            (incf (http-session-active-requests result))))))
    (when expired-session
      (close-repl-sessions (http-session-state expired-session))
      (forget-session-project-root session-id)
      (when *use-worker-pool*
        (ignore-errors (release-session session-id))))
    result))

(defun create-session (&optional (session (make-http-session :id (generate-session-id)
                                                           :state (make-state))))
  "Publish SESSION in the session table and return it."
  (bordeaux-threads:with-lock-held (*sessions-lock*)
    (setf (gethash (http-session-id session) *sessions*) session))
  session)

(defun delete-session (session-id)
  "Delete a registered HTTP session by ID and release its worker assignment.
Unknown and already deleted session IDs are ignored.
The session's project root is forgotten now when no request of it is in
flight, and otherwise by the last of them to finish
(%RELEASE-SESSION-REQUEST): a request already accepted runs under the root it
was sent for, never the server default."
  (let ((idle t)
        (session nil))
    (bordeaux-threads:with-lock-held (*sessions-lock*)
      (setf session (gethash session-id *sessions*))
      (remhash session-id *sessions*)
      (when session
        (setf idle (bordeaux-threads:with-lock-held
                       ((http-session-active-requests-lock session))
                     (zerop (http-session-active-requests session))))))
    (when session
      (unwind-protect
           (close-repl-sessions (http-session-state session))
        (when idle
          (forget-session-project-root session-id))
        (when *use-worker-pool*
          (release-session session-id)))
      t)))

(defun %release-session-request (session)
  "Count one request of SESSION as finished.  The last one to finish after the
session was deleted forgets its project root, which DELETE-SESSION left while
the request was in flight."
  ;; Use the same lock order as GET-SESSION. A new admission cannot disarm
  ;; the timer between observing the last completion and arming it.
  (let ((id (http-session-id session)) (forget nil))
    (with-lock-held (*sessions-lock*)
      (with-lock-held ((http-session-active-requests-lock session))
        (when (zerop (decf (http-session-active-requests session)))
          (cond ((not (eq session (gethash id *sessions*))) (setf forget t))
                (*use-worker-pool* (set-http-worker-idle id t))))))
    (when forget (forget-session-project-root id))))

;;; ------------------------------------------------------------
;;; Session Cleanup
;;; ------------------------------------------------------------

(defvar *cleanup-thread* nil
  "Background thread for periodic session cleanup.")

(defvar *cleanup-running* nil
  "Flag controlling the session cleanup loop.")

(defparameter *cleanup-interval-seconds* 300
  "Interval in seconds between session cleanup sweeps.  Default is
300 (5 minutes).")

(defun %session-cleanup-loop ()
  "Periodically sweep expired sessions and release their workers.
Runs until *cleanup-running* becomes NIL.  Uses short sleep intervals
for responsive shutdown (at most 1 second delay).
Sessions with active in-flight requests are skipped even when expired."
  (loop while *cleanup-running*
        do (loop repeat (ceiling *cleanup-interval-seconds*)
                 while *cleanup-running*
                 do (sleep 1))
           (when *cleanup-running*
             (handler-case
                 (let ((expired nil)
                       (skipped 0)
                       (now (get-universal-time)))
                   (bordeaux-threads:with-lock-held (*sessions-lock*)
                     (when *session-timeout-seconds*
                       (maphash
                        (lambda (id session)
                          (declare (ignore id))
                          (when (> (- now (http-session-last-access session))
                                   *session-timeout-seconds*)
                            (let ((active
                                    (bordeaux-threads:with-lock-held
                                        ((http-session-active-requests-lock session))
                                      (http-session-active-requests session))))
                              (if (zerop active)
                                  (push session expired)
                                  (incf skipped)))))
                        *sessions*)
                       (dolist (session expired)
                         (remhash (http-session-id session) *sessions*))))
                   (when expired
                     (log-event :info "http.session.cleanup"
                                "expired_count" (length expired))
                      (dolist (session expired)
                        (let ((id (http-session-id session)))
                          (close-repl-sessions (http-session-state session))
                          (forget-session-project-root id)
                          (when *use-worker-pool*
                            (ignore-errors (release-session id))))))
                   (when (plusp skipped)
                     (log-event :debug "http.session.cleanup.skipped"
                                "skipped_count" skipped)))
               (error (e)
                 (log-event :error "http.session.cleanup.error"
                            "error" (princ-to-string e)))))))

(defun %start-session-cleanup ()
  "Start the background session cleanup thread."
  (setf *cleanup-running* t
        *cleanup-thread*
        (bordeaux-threads:make-thread #'%session-cleanup-loop
                                      :name "session-cleanup")))

(defun %stop-session-cleanup ()
  "Stop the background session cleanup thread."
  (setf *cleanup-running* nil)
  (when (and *cleanup-thread*
             (bordeaux-threads:threadp *cleanup-thread*)
             (bordeaux-threads:thread-alive-p *cleanup-thread*))
    (ignore-errors (bordeaux-threads:join-thread *cleanup-thread*)))
  (setf *cleanup-thread* nil))

;;; ------------------------------------------------------------
;;; HTTP Handlers
;;; ------------------------------------------------------------

(defun get-header (name)
  "Get HTTP request header value."
  (hunchentoot:header-in name hunchentoot:*request*))

(defun set-header (name value)
  "Set HTTP response header."
  (setf (hunchentoot:header-out name) value))

(defun json-response (content &key (status 200))
  "Send a JSON response."
  (setf (hunchentoot:return-code*) status)
  (setf (hunchentoot:content-type*) "application/json")
  content)

(defun initialize-request-p (body)
  "Check if the request body is an initialize request."
  (and (hash-table-p body)
       (equal (gethash "method" body) "initialize")))

(defvar *max-http-body-bytes* +max-json-line-bytes+
  "Maximum decoded transfer payload in octets, captured when the HTTP server starts.")

(defvar *request-body-stream* nil
  "Claimed request stream until the complete HTTP body has been consumed.")

(defclass mcp-request (hunchentoot:request) ())

(defvar *request-body-framing* nil
  "Framing of the current HTTP request, independent of the request method.")

(defun %request-body-framing (request)
  "Classify the framing before any method reads a request body."
  (let ((content-length (hunchentoot:header-in :content-length request))
        (transfer (hunchentoot:header-in :transfer-encoding request)))
    (cond
      (transfer (if (and (null content-length) (string-equal transfer "chunked")) :chunked :invalid))
      ((null content-length) :empty)
      ((or (zerop (length content-length)) (not (every #'digit-char-p content-length))) :invalid)
      ((every (lambda (ch) (char= ch #\0)) content-length) :empty)
      (t :fixed))))

(defmethod hunchentoot:process-request :around ((request mcp-request))
  ;; SEND-RESPONSE otherwise fetches and buffers the body even for a refusal.
  (let* ((*request-body-framing* (%request-body-framing request))
         (*request-body-stream*
          (unless (eq *request-body-framing* :empty)
            (hunchentoot:raw-post-data :request request :want-stream t :force-binary t))))
    (call-next-method)))

(define-condition http-body-error (error)
  ((status :initarg :status :reader body-error-status))
  (:documentation "An HTTP body with invalid framing or a payload over the byte limit."))

(defun %read-framing-line (stream)
  "Read one CRLF-terminated chunk header or trailer with bounded storage."
  (with-output-to-string (out)
    (loop for octet = (read-byte stream)
          for count from 0
          do (cond ((= octet 13)
                    (unless (= 10 (read-byte stream)) (error 'http-body-error :status 400))
                    (return))
                   ((or (= octet 10) (>= count 8192))
                    (error 'http-body-error :status 400))
                   (t (write-char (code-char octet) out))))))

(defun %field-value-char-p (ch)
  ;; HTAB, space, visible ASCII and obs-text are permitted in field values.
  (and ch (or (char= ch #\Tab) (and (char>= ch #\Space) (/= (char-code ch) 127)))))

(defun %check-chunk-extensions (line start)
  "Validate token names and optional token or quoted-string values in bounded LINE."
  (with-input-from-string (in line :start start)
    (labels ((peek () (peek-char nil in nil))
             (skip-spaces () (loop while (member (peek) '(#\Space #\Tab)) do (read-char in)))
             (bad () (error 'http-body-error :status 400))
             (token ()
               (unless (and (peek) (chunga:token-char-p (peek))) (bad))
               (loop while (and (peek) (chunga:token-char-p (peek))) do (read-char in)))
             (quoted-value ()
               (read-char in)
               (loop for ch = (read-char in nil)
                     until (eql ch #\")
                     do (when (eql ch #\\) (setf ch (read-char in nil)))
                        (unless (%field-value-char-p ch) (bad)))))
      (loop do (skip-spaces)
            while (peek)
            do (unless (char= (read-char in) #\;) (bad))
               (skip-spaces)
               (token)
               (skip-spaces)
               (when (eql (peek) #\=)
                 (read-char in)
                 (skip-spaces)
                 (if (eql (peek) #\") (quoted-value) (token)))))))

(defun %check-trailer (line)
  "Validate a trailer field before discarding it."
  (let ((colon (position #\: line)))
    (unless (and colon (plusp colon)
                 (loop for i below colon always (chunga:token-char-p (char line i)))
                 (loop for i from (1+ colon) below (length line)
                       always (%field-value-char-p (char line i))))
      (error 'http-body-error :status 400))))

(defun %chunk-size (line remaining)
  "Read a hexadecimal chunk size, stopping as soon as it exceeds REMAINING."
  (let ((end (or (position-if (lambda (ch) (member ch '(#\; #\Space #\Tab))) line)
                 (length line)))
        (size 0))
    (when (zerop end) (error 'http-body-error :status 400))
    (loop for i below end
          for digit = (digit-char-p (char line i) 16)
          do (unless digit (error 'http-body-error :status 400))
             (setf size (+ (* size 16) digit))
             (when (> size remaining) (error 'http-body-error :status 413)))
    (when (< end (length line)) (%check-chunk-extensions line end))
    size))

(defun %read-chunked-body (stream limit)
  "Read the transfer payload from the binary socket below Chunga's chunk decoder.
Chunga allocates a buffer of the declared chunk size before its first payload read."
  (let ((body (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop for start = (length body)
          for size = (%chunk-size (%read-framing-line stream) (- limit start))
          for end = (+ start size)
          until (zerop size)
          do (when (> end (array-total-size body))
               (adjust-array body (min limit (max end (* 2 (array-total-size body))))))
             (setf (fill-pointer body) end)
             (unless (and (= end (read-sequence body stream :start start))
                          (= 13 (read-byte stream)) (= 10 (read-byte stream)))
               (error 'http-body-error :status 400)))
    ;; Trailers end with an empty line. Consume them before allowing reuse.
    (loop for line = (%read-framing-line stream)
          until (zerop (length line))
          do (%check-trailer line))
    body))

(defun %read-post-text ()
  "Read a complete bounded HTTP body, then decode it as strict UTF-8."
  (let* ((limit (http-body-limit hunchentoot:*acceptor*))
         (octets
           (ecase *request-body-framing*
             (:empty nil)
             (:chunked
              (%read-chunked-body
               (chunked-stream-stream (flexi-stream-stream *request-body-stream*)) limit))
             (:fixed
              (let ((size (flexi-stream-bound *request-body-stream*)))
                (when (> size limit) (error 'http-body-error :status 413))
                (let ((body (make-array size :element-type '(unsigned-byte 8))))
                  (unless (= size (read-sequence body *request-body-stream*))
                    (error 'http-body-error :status 400))
                  body))))))
    (setf *request-body-stream* nil)
    (when octets (sb-ext:octets-to-string octets :external-format :utf-8))))

(defun parse-json-body ()
  "Parse the request body and return its JSON value, success flag and scalar source."
  (let ((body (handler-case (%read-post-text)
                (http-body-error (e)
                  (return-from parse-json-body (values nil nil nil (body-error-status e))))
                ((or sb-int:character-decoding-error end-of-file) () nil)))
        (key-sources (make-hash-table)))
    ;; Counted before parsing: an exhausted stack is not always catchable.
    (when (and body (json-too-deep-p body +max-json-nesting+ key-sources))
      (log-event :warn "http.parse-error" "error" "nested too deeply")
      (return-from parse-json-body nil))
    (when (and body (plusp (length body)))
      (handler-case
          (multiple-value-bind (value scalar-source)
              (decode-json-text body :key-sources key-sources)
            (values value t scalar-source))
        (error (e)
          (log-event :warn "http.parse-error" "error" (princ-to-string e))
          nil)
        ;; A body nested past the parser's stack: not an ERROR, so it would
        ;; otherwise escape the clause above and stop the request's thread.
        (storage-condition ()
          (log-event :warn "http.parse-error" "error" "nested too deeply")
          nil)))))

(defun %http-error-json (code message)
  "Build a JSON-RPC error response string using yason for proper escaping.
Uses NIL (not :NULL) for the id field because YASON encodes NIL as
JSON null across all versions.  The :NULL keyword requires YASON >= 0.8.
Encoded by ENCODE-JSON-LINE, as every line sent is."
  (let ((error-obj (make-hash-table :test #'equal))
        (outer (make-hash-table :test #'equal)))
    (setf (gethash "code" error-obj) code
          (gethash "message" error-obj) message)
    (setf (gethash "jsonrpc" outer) "2.0"
          (gethash "error" outer) error-obj
          (gethash "id" outer) nil)
    (encode-json-line outer)))

(defun %handle-mcp-post-initialize (body)
  ;; Root synchronization needs an ID during initialization. Publish that ID
  ;; only after dispatch produced an InitializeResult for this request.
  (let* ((id (generate-session-id))
         (state (make-state))
         (cl-mcp/src/protocol:*current-session-id* id)
         (published nil))
    (unwind-protect
         (multiple-value-bind (encoded reply) (process-json-message body state)
           (cond
             ((and reply (gethash "result" reply))
              (create-session (make-http-session :id id :state state))
              (setf published t)
              (set-header :mcp-session-id id)
              (log-event :info "http.initialize" "session-id" id)
              (json-response encoded))
             (t (json-response (or encoded (%http-error-json -32600 "Initialize requires an id"))
                               :status 400))))
      (unless published (forget-session-project-root id)))))

(defun %call-with-http-session (function)
  "Run FUNCTION with the live session after checking the client's version."
  (let* ((id (get-header :mcp-session-id))
         (version (get-header :mcp-protocol-version))
         (session (and id (get-session id :acquire t))))
    (cond
      ((null id)
       (json-response (%http-error-json -32600 "Missing Mcp-Session-Id header") :status 400))
      ((null session)
       (json-response (%http-error-json -32600 "Session expired or invalid") :status 404))
      (t
       (unwind-protect
            (if (and version (not (equal version (protocol-version (http-session-state session)))))
                (json-response (%http-error-json -32600 "MCP-Protocol-Version mismatch") :status 400)
                (let ((cl-mcp/src/protocol:*current-session-id* id))
                  (funcall function session)))
         (%release-session-request session))))))

(defun %http-worker-generation-check (expected)
  "Keep the first worker generation for the entire request and enforce EXPECTED.
A later verification RPC must not relabel a report produced by the first worker."
  (let ((selected nil))
    (lambda (worker)
      (let ((generation (write-to-string (worker-id worker) :base 10 :radix nil)))
        (unless selected
          (setf selected generation)
          (set-header :mcp-worker-generation selected))
        (and (equal selected generation)
             (or (null expected) (equal generation expected)))))))

(defun handle-mcp-post ()
  "Handle POST requests to the MCP endpoint."
  (unless (%check-auth)
    (return-from handle-mcp-post
      (json-response (%http-error-json -32600 "Unauthorized") :status 401)))
  (let ((accept (get-header :accept)))
    (unless (or (null accept)
                (search "application/json" accept)
                (search "text/event-stream" accept)
                (search "*/*" accept))
      (return-from handle-mcp-post
        (json-response (%http-error-json -32600 "Invalid Accept header") :status 406))))
  (multiple-value-bind (body parsed-p scalar-source status) (parse-json-body)
    (when (eql status 413)
      (return-from handle-mcp-post
        (json-response (%http-error-json -32600 "Request body too large") :status 413)))
    (unless parsed-p
      (return-from handle-mcp-post
        (json-response (%http-error-json -32700 "Parse error") :status 400)))
    (if (and (initialize-request-p body) (null (get-header :mcp-session-id)))
        (%handle-mcp-post-initialize body)
        (%call-with-http-session
         (lambda (session)
           (let ((*worker-generation-check*
                   (%http-worker-generation-check (get-header :mcp-expected-worker-generation))))
             (let ((response (process-json-message body (http-session-state session)
                                                   :wire-input-p t
                                                   :wire-scalar-source scalar-source)))
               (cond
                 ((initialize-request-p body)
                  (json-response
                   (or response (%http-error-json -32600 "Initialize requires an id"))
                   :status 400))
                 (response (json-response response))
                 (t (setf (hunchentoot:return-code*) 202)
                    "")))))))))

(defun %method-not-allowed (message)
  (set-header :allow "POST, DELETE, OPTIONS")
  (json-response (%http-error-json -32601 message) :status 405))

(defun handle-mcp-get ()
  "Handle GET requests to the MCP endpoint (SSE stream)."
  (unless (%check-auth)
    (return-from handle-mcp-get
      (json-response (%http-error-json -32600 "Unauthorized") :status 401)))
  (flet ((no-stream (&optional session)
           (declare (ignore session))
           (%method-not-allowed "SSE not yet supported. Use POST for request/response.")))
    (if (get-header :mcp-session-id)
        (%call-with-http-session #'no-stream)
        (no-stream))))

(defun handle-mcp-delete ()
  "Handle DELETE requests to terminate a session."
  (unless (%check-auth)
    (return-from handle-mcp-delete
      (json-response (%http-error-json -32600 "Unauthorized") :status 401)))
  (%call-with-http-session
   (lambda (session)
     (if (delete-session (http-session-id session))
         (progn
           (setf (hunchentoot:return-code*) 204)
           "")
         ;; A concurrent DELETE can retire the session after acquisition.
         (json-response (%http-error-json -32600 "Session expired or invalid") :status 404)))))

(defun handle-mcp-options ()
  "Handle OPTIONS requests for CORS preflight."
  (set-header :access-control-allow-methods "GET, POST, DELETE, OPTIONS")
  (set-header :access-control-allow-headers
              (concatenate 'string "Content-Type, Accept, Authorization, Mcp-Session-Id, "
                           "MCP-Protocol-Version, Mcp-Expected-Worker-Generation"))
  (set-header :access-control-max-age "86400")
  (setf (hunchentoot:return-code*) 204)
  "")

;;; ------------------------------------------------------------
;;; Dispatcher
;;; ------------------------------------------------------------

(defun %loopback-origin-p (origin)
  "Return T only if ORIGIN is a loopback address.
Validates the character after the hostname to prevent substring
attacks like localhost.evil.com."
  (flet ((check-prefix (prefix)
           (let ((len (length prefix)))
             (and (>= (length origin) len)
                  (string-equal origin prefix :end1 len)
                  ;; After prefix: end-of-string, colon (port), or slash (path)
                  (or (= (length origin) len)
                      (char= (char origin len) #\:)
                      (char= (char origin len) #\/))))))
    (or (check-prefix "http://localhost")
        (check-prefix "https://localhost")
        (check-prefix "http://127.0.0.1")
        (check-prefix "https://127.0.0.1")
        (check-prefix "http://[::1]")
        (check-prefix "https://[::1]"))))

(defvar *http-server-host* nil
  "The address the running HTTP server was started on, or NIL.")

(defun %loopback-host-p (host)
  "Return T when HOST, a Host header value such as \"127.0.0.1:3000\",
\"localhost\" or \"[::1]:3000\", names this machine's loopback interface."
  (when (and (stringp host) (plusp (length host)))
    (let ((name (if (char= (char host 0) #\[)
                    (subseq host 0 (1+ (or (position #\] host) (1- (length host)))))
                    (subseq host 0 (or (position #\: host) (length host))))))
      (and (member name '("localhost" "127.0.0.1" "[::1]") :test #'string-equal) t))))

(defun %bound-to-loopback-p ()
  "Return T when the HTTP server listens on a loopback address only."
  (and *http-server-host*
       (member *http-server-host* '("127.0.0.1" "localhost" "::1" "[::1]")
               :test #'string-equal)
       t))

(defun %json-media-type-p (content-type)
  "Return T when CONTENT-TYPE's media type, its parameters removed, is exactly
application/json (case-insensitively).  Compared whole, not searched for:
\"text/plain; x=application/json\" and \"application/jsonp\" both contain the
string and are not JSON."
  (when (stringp content-type)
    (let ((media-type (string-trim '(#\Space #\Tab)
                                   (subseq content-type 0 (or (position #\; content-type)
                                                              (length content-type))))))
      (string-equal media-type "application/json"))))

(defun %request-refusal ()
  "Return (values STATUS MESSAGE) when the current request must be refused
before anything else looks at it, or NIL.

cl-mcp answers repl-eval, so a request that reaches it is code execution.  A
browser page may not be allowed to make one: the MCP Streamable HTTP
transport requires validating Origin for exactly this, since a page on a
rebinding domain resolves to 127.0.0.1 and is same-origin to itself.
  - Origin, when sent, must be a loopback origin.  Clients that are not
    browsers send none.  This holds on an exposed server too: an Origin
    matching the Host is exactly what a page rebound to its LAN address
    sends, so it is not taken as proof of anything.
  - Host must name the loopback interface while the server listens only on
    it -- the rebinding page's own name arrives here.  A server started on
    another address was exposed on purpose, and its Host is not checked.
  - A POST must be application/json: text/plain is what a page can send
    without a CORS preflight."
  (let ((origin (get-header :origin))
        (host (get-header :host)))
    (cond
      ((and origin (not (%loopback-origin-p origin)))
       (values 403 (format nil "Forbidden: Origin ~A is not a loopback origin." origin)))
      ((and (%bound-to-loopback-p) (not (%loopback-host-p host)))
       (values 403 (format nil "Forbidden: Host ~A does not name this machine's ~
loopback interface." (or host "(none)"))))
      ((eq *request-body-framing* :invalid)
       (values 400 "Invalid HTTP request body framing."))
      ((and (eq (hunchentoot:request-method hunchentoot:*request*) :post)
            (not (%json-media-type-p (get-header :content-type))))
       (values 415 "Unsupported Media Type: a POST must be Content-Type: application/json.")))))

(defun mcp-dispatcher (request)
  "Dispatch requests to the MCP endpoint."
  (let ((path (hunchentoot:script-name request))
        (method (hunchentoot:request-method request)))
    (when (string= path "/mcp")
      (lambda ()
        ;; Set CORS headers — restrict to loopback origins
        (let ((origin (get-header :origin)))
          (when (and origin (%loopback-origin-p origin))
            (set-header :access-control-allow-origin origin)))
        (set-header :access-control-expose-headers "Mcp-Session-Id, Mcp-Worker-Generation")
        (multiple-value-bind (status message) (%request-refusal)
          (if status
              (progn
                (log-event :warn "http.refused" "status" status "reason" message)
                (json-response (%http-error-json -32600 message) :status status))
              (case method
                (:post (handle-mcp-post))
                (:get (handle-mcp-get))
                (:delete (handle-mcp-delete))
                (:options (handle-mcp-options))
                (otherwise
                 (%method-not-allowed "Method not allowed")))))))))

;;; ------------------------------------------------------------
;;; Server Control
;;; ------------------------------------------------------------

(defclass mcp-acceptor (hunchentoot:acceptor)
  ((body-limit :initform *max-http-body-bytes* :reader http-body-limit))
  (:documentation "Custom acceptor for MCP HTTP server."))

(defmethod hunchentoot:acceptor-persistent-connections-p :around ((acceptor mcp-acceptor))
  ;; An unread or partially read body cannot start the next request.
  (and (null *request-body-stream*) (call-next-method)))

(defmethod hunchentoot:acceptor-dispatch-request ((acceptor mcp-acceptor) request)
  "Dispatch incoming requests."
  (let ((handler (mcp-dispatcher request)))
    (if handler
        (funcall handler)
        (call-next-method))))

(defun http-server-running-p ()
  "Return T when the HTTP server is running."
  (and *http-server*
       (hunchentoot:started-p *http-server*)))

(defun start-http-server (&key (host "127.0.0.1") (port 3000)
                               ;; NOTE: Default is NIL (no auth) by design.
                               ;; cl-mcp is a LOCAL development tool that
                               ;; binds to 127.0.0.1. Network-facing auth
                               ;; is out of scope. Do NOT change this
                               ;; default to :GENERATE or a token string.
                               (token nil)
                               (worker-pool nil worker-pool-supplied-p)
                               (tool-groups nil tool-groups-supplied-p))
  "Start the MCP HTTP server.
TOKEN controls authentication:
  NIL (default)       - no authentication (local development tool)
  :GENERATE           - auto-generate a random Bearer token
  \"<string>\"        - use the given string as the Bearer token
When a token is active, all requests (except OPTIONS) must include
an Authorization: Bearer <token> header.
WORKER-POOL controls process isolation: T enables the worker pool,
NIL runs all tools in-process.  When not supplied, uses *use-worker-pool*.
TOOL-GROUPS switches on optional tool groups, as a list of keywords or
strings, for example (list :cl-spec).  Optional groups are off by default.
When not supplied, uses *enabled-tool-groups*, which comes from
MCP_ENABLE_TOOL_GROUPS.
Returns the acceptor instance and port number."
  (when (http-server-running-p)
    (log-event :info "http.already-running" "port" *http-server-port*)
    (return-from start-http-server (values *http-server* *http-server-port*)))

  (when worker-pool-supplied-p
    (setf *use-worker-pool* worker-pool))
  (when tool-groups-supplied-p
    (set-enabled-tool-groups tool-groups))

  (%warn-if-init-without-pool *use-worker-pool*)

  ;; Configure authentication
  (setf *http-auth-token*
        (cond
          ((eq token :generate) (%generate-auth-token))
          ((stringp token) token)
          (t nil)))

  (when *http-auth-token*
    (format *error-output* "~&MCP Auth Token: ~A~%" *http-auth-token*)
    (force-output *error-output*)
    (log-event :info "http.auth.enabled"))

  (log-event :info "http.starting" "host" host "port" port)

  (setf *http-server*
        (make-instance 'mcp-acceptor
                       :request-class 'mcp-request
                       :address host
                       :port port
                       :access-log-destination nil
                       :message-log-destination nil))

  ;; Initialize pool before accepting connections to avoid race window.
  ;; Wrap in unwind-protect so a failed hunchentoot:start cleans up
  ;; the pool instead of leaving orphan worker processes.
  (when *use-worker-pool*
    (initialize-pool))

  (handler-bind ((error (lambda (c)
                          (declare (ignore c))
                          (when *use-worker-pool*
                            (ignore-errors (shutdown-pool))))))
    (hunchentoot:start *http-server*))
  (setf *http-server-port* (hunchentoot:acceptor-port *http-server*)
        *http-server-host* host)

  ;; Start periodic session cleanup
  (%start-session-cleanup)

  (log-event :info "http.started"
             "host" host
             "port" *http-server-port*
             "url" (format nil "http://~A:~D/mcp" host *http-server-port*))

  (values *http-server* *http-server-port*))

(defun stop-http-server ()
  "Stop the MCP HTTP server."
  (when (http-server-running-p)
    (log-event :info "http.stopping" "port" *http-server-port*)
    (hunchentoot:stop *http-server*)
    (setf *http-server* nil
          *http-server-port* nil
          *http-server-host* nil
          *http-auth-token* nil)
    ;; Stop session cleanup thread
    (%stop-session-cleanup)
    ;; Shut down worker pool before clearing sessions
    (when *use-worker-pool*
      (shutdown-pool))
    (let ((sessions
            (bordeaux-threads:with-lock-held (*sessions-lock*)
              (prog1 (loop for session being the hash-values of *sessions* collect session)
                (clrhash *sessions*)))))
      (dolist (session sessions)
        (close-repl-sessions (http-session-state session))
        (forget-session-project-root (http-session-id session))))
    (log-event :info "http.stopped")
    t))
