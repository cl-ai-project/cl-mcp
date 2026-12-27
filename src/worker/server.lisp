;;;; src/worker/server.lisp
;;;;
;;;; TCP server for worker processes.  Accepts a single connection and
;;;; processes JSON-RPC requests line-by-line with pluggable method
;;;; dispatch.  Designed for child worker processes that serve exactly
;;;; one parent MCP session.

(defpackage #:cl-mcp/src/worker/server
  (:use #:cl)
  (:import-from #:cl-mcp/src/log #:log-event)
  (:import-from #:cl-mcp/src/utils/sanitize
                #:sanitize-error-message #:condition-type-name
                #:decode-json-text #:encode-json-line)
  (:import-from #:cl-mcp/src/utils/nesting #:json-too-deep-p)
  (:import-from #:cl-mcp/src/utils/deadline
                #:leaked-threads
                #:+leaked-thread-exit-code+)
  (:import-from #:cl-mcp/src/utils/request-debugger-boundary
                #:*request-debugger-boundary-active*
                #:call-with-request-debugger-boundary
                #:request-debugger-result-status
                #:request-debugger-result-values
                #:request-debugger-result-error)
  (:import-from #:cl-mcp/src/wire/framing
                #:%read-line-limited
                #:+max-json-line-bytes+)
  (:import-from #:usocket)
  (:export #:worker-server
           #:make-worker-server
           #:server-port
           #:start-accept-loop
           #:stop-server
           #:register-method
           #:*worker-read-timeout*))

(in-package #:cl-mcp/src/worker/server)

(defvar *worker-read-timeout* 300
  "Seconds to wait for a JSON-RPC line from the parent before
treating the connection as dead.  Prevents zombie workers from
lingering when the parent disappears without closing the socket.")

(defstruct (worker-server (:constructor %make-worker-server))
  "A single-connection TCP server for worker processes.
Listens on an ephemeral port and dispatches JSON-RPC requests
to registered method handlers.  Requires authentication with a
shared secret before processing any tool requests."
  (listen-socket nil :type t)
  (port 0 :type integer)
  (methods (make-hash-table :test 'equal) :type hash-table)
  (running-p nil :type boolean)
  (authenticated-p nil :type boolean))

(defun make-worker-server (&key (port 0) (host "127.0.0.1"))
  "Create a worker server bound to HOST:PORT.
When PORT is 0 the OS assigns an ephemeral port.  The built-in
worker/ping method is registered automatically."
  (let* ((listener (usocket:socket-listen host port
                                          :reuse-address t
                                          :element-type 'character))
         (actual-port (usocket:get-local-port listener))
         (server (%make-worker-server :listen-socket listener
                                      :port actual-port
                                      :running-p t)))
    (register-method server "worker/ping"
                     (lambda (params)
                       (declare (ignore params))
                       (let ((ht (make-hash-table :test 'equal)))
                         (setf (gethash "pong" ht) t)
                         ht)))
    (log-event :info "worker.server.created"
               "port" actual-port)
    server))

(defun server-port (server)
  "Return the TCP port the worker SERVER is listening on."
  (worker-server-port server))

(defun register-method (server method-name handler &key (replace t))
  "Register HANDLER for METHOD-NAME on SERVER. When REPLACE is false,
keep any existing method. HANDLER takes the request parameters and returns
the JSON-RPC result payload. Return true when HANDLER was installed."
  (let ((methods (worker-server-methods server)))
    (when (or replace (not (gethash method-name methods)))
      (setf (gethash method-name methods) handler)
      (log-event :debug "worker.method.registered" "method" method-name)
      t)))

(defun %oversized-response (obj length limit)
  "Return OBJ, a response, as an error answer saying its JSON is LENGTH
characters, over LIMIT: its id and every other field kept, its result or error
replaced."
  (let ((ht (make-hash-table :test 'equal))
        (err (make-hash-table :test 'equal)))
    (maphash (lambda (key value)
               (unless (member key '("result" "error") :test #'equal)
                 (setf (gethash key ht) value)))
             obj)
    (setf (gethash "code" err) -32603
          (gethash "message" err)
          (format nil "The worker's answer is ~:D characters of JSON, over the ~:D a ~
line between the worker and the server may hold; ask for a smaller result (a lower ~
print_length, print_level or max_chars, or fewer items)."
                  length limit)
          (gethash "error" ht) err)
    ht))

(defun %encode-response (obj &optional (limit +max-json-line-bytes+))
  "Encode OBJ as a single-line JSON string by ENCODE-JSON-LINE: a lone surrogate
written raw killed the worker, and on yason 0.7.x a raw control character broke
the line for the parent.  A line over LIMIT characters, which the parent would
refuse in the middle of reading it and so take the worker for broken, becomes an
error answer saying so (#344): escaping makes a control character six, so a
result can outgrow the limit in encoding alone."
  (let ((line (encode-json-line obj)))
    (if (and (hash-table-p obj) (> (length line) limit))
        (encode-json-line (%oversized-response obj (length line) limit))
        line)))

(defparameter *retire-action*
  (lambda (leaked)
    (declare (ignore leaked))
    ;; :ABORT T, because unwinding would run cleanups belonging to the very
    ;; threads this is retiring for.
    (sb-ext:exit :code +leaked-thread-exit-code+ :abort t))
  "What a worker does when it finds it is carrying a leaked thread.
Called with the list of them.  Indirected so the decision to retire can be
tested without taking the test process down: exiting is the behaviour under
test, and a test that could only assert it by dying could not assert it.")

(defparameter *methods-exempt-from-retirement*
  '("worker/ping" "worker/init-status")
  "Methods that observe the worker rather than ask it to do anything.

The rule is to retire rather than *serve* a request, and these serve nothing.
It matters for worker/init-status in particular: the pool polls it every
fraction of a second while an init runs, so retiring on one would throw away
a load that can take minutes -- and the poll is how the pool was going to find
out about the retirement anyway.  Retirement still happens the moment real
work is asked for.")

(defun %retire-if-carrying-leaked-threads (method)
  "Retire this worker when a deadline left a thread running that is still alive.
METHOD is logged so the request that found the condition is identifiable.
Returns normally, and cheaply, when there is nothing to retire for."
  (let ((leaked (unless (and (stringp method)
                             (member method *methods-exempt-from-retirement*
                                     :test #'string=))
                  (leaked-threads))))
    (when leaked
      (ignore-errors
       (log-event :error "worker.retiring.leaked-threads"
                  "method" method
                  "threads" (length leaked)
                  "names" (format nil "~{~A~^,~}"
                                  (mapcar (lambda (thread)
                                            (or (ignore-errors
                                                 (bt:thread-name thread))
                                                "unnamed"))
                                          leaked))))
      (ignore-errors (finish-output *error-output*))
      (funcall *retire-action* leaked))))

(defun %note-leaked-threads (ht &optional (authenticated t))
  "Add the count of threads this worker could not stop, when there are any.

Withheld from an unauthenticated peer: the retirement gate is placed after the
auth check on purpose, and telling a peer about this worker's internal state
before it has authenticated gives away exactly what that placement withholds.
It has to be a parameter rather than a special case at one call site -- a
parse error, an invalid request and a failed authentication are all answered
before or during the gate, and singling out one of them protects nothing.

Reported alongside every response so the parent can show the condition in
pool-status during the window between a deadline giving up on a thread and the
next request, which is exactly when someone is likely to be asking what went
wrong.  Absent from ordinary responses rather than reported as zero, so the
common case is unchanged on the wire."
  (when authenticated
    (let ((leaked (length (leaked-threads))))
      (when (plusp leaked)
        (setf (gethash "leaked_threads" ht) leaked))))
  ht)

(defun %make-result (id payload &optional (authenticated t))
  "Build a JSON-RPC 2.0 success response hash-table."
  (let ((ht (make-hash-table :test 'equal)))
    (setf (gethash "jsonrpc" ht) "2.0"
          (gethash "id" ht) id
          (gethash "result" ht) payload)
    (%note-leaked-threads ht authenticated)))

(defun %make-error (id code message &optional (authenticated t))
  "Build a JSON-RPC 2.0 error response hash-table."
  (let ((err (make-hash-table :test 'equal))
        (ht (make-hash-table :test 'equal)))
    (setf (gethash "code" err) code
          (gethash "message" err) message)
    (setf (gethash "jsonrpc" ht) "2.0"
          (gethash "id" ht) id
          (gethash "error" ht) err)
    ;; Noted on failures as well as successes.  A handler can leak its
    ;; deadline's thread and then return an error, and a parent updating only
    ;; on success would keep reporting the count it last saw -- stale in both
    ;; directions, missing a leak that just happened and holding on to one
    ;; that has since ended.
    (%note-leaked-threads ht authenticated)))

(defun %dispatch-request (server id method params)
  "Dispatch a JSON-RPC request to the registered handler.
Returns a JSON string to send back.  Rejects all requests except
worker/authenticate until the connection is authenticated with
the shared secret."
  ;; Auth gate: reject non-authentication requests before handshake.
  ;; Only enforce when MCP_WORKER_SECRET is configured (pool mode).
  (unless (or (worker-server-authenticated-p server)
              (equal method "worker/authenticate")
              (null (uiop/os:getenv "MCP_WORKER_SECRET")))
    (return-from %dispatch-request
      (%encode-response
       (%make-error id -32600 "Not authenticated" nil))))
  ;; Handle authentication as a built-in method
  (when (equal method "worker/authenticate")
    (let ((expected (uiop/os:getenv "MCP_WORKER_SECRET"))
           (provided (and params (gethash "secret" params))))
      (cond
        ((null expected)
         ;; No secret configured, auto-authenticate
         (setf (worker-server-authenticated-p server) t)
         (return-from %dispatch-request
           (%encode-response
            (%make-result id
              (let ((ht (make-hash-table :test 'equal)))
                (setf (gethash "authenticated" ht) t)
                ht)))))
        ((and provided (string= provided expected))
         (setf (worker-server-authenticated-p server) t)
         (return-from %dispatch-request
           (%encode-response
            (%make-result id
              (let ((ht (make-hash-table :test 'equal)))
                (setf (gethash "authenticated" ht) t)
                ht)))))
        (t
         (log-event :warn "worker.auth.failed")
         (return-from %dispatch-request
           (%encode-response
            (%make-error id -32600 "Authentication failed" nil)))))))
  ;; A deadline that could not stop its thread leaves that thread running in
  ;; this image: holding locks it took, mutating the state later work reads,
  ;; and competing for the CPU.  The caller that hit the deadline was answered
  ;; and told so; every request after it would be served by a process that is
  ;; quietly wrong.  Retire before serving one.
  ;;
  ;; Checked here rather than remembered from when it happened, because the
  ;; thread may since have finished on its own -- LEAKED-THREADS prunes -- and
  ;; a worker that recovered should keep the session state it still holds.
  ;;
  ;; Exiting rather than answering with an error: the parent's crash handling
  ;; already replaces a worker that stops answering and tells the caller its
  ;; state was reset, whereas an error would leave this image in the pool to
  ;; fail the same way on every later request.  See *RETIRE-ACTION*.
  (%retire-if-carrying-leaked-threads method)
  ;; Normal dispatch for authenticated connections
  (let ((handler (gethash method (worker-server-methods server))))
    (if (null handler)
        (%encode-response
         (%make-error id -32601
                      (format nil "Method not found: ~A" method)))
        (handler-case
            (let ((*request-debugger-boundary-active* t))
              (let ((outcome
                      (call-with-request-debugger-boundary
                       (lambda ()
                         (%encode-response
                          (%make-result id (funcall handler params)))))))
                (ecase (request-debugger-result-status outcome)
                  (:ok (first (request-debugger-result-values outcome)))
                  (:debugger
                   (error (request-debugger-result-error outcome))))))
          (serious-condition (e)
            ;; The report belongs in the reply. It can include the caller's data.
            (log-event :warn "worker.handler.error"
                       "method" method
                       "error" (condition-type-name e))
            (%encode-response
             (%make-error id -32603
                          (format nil "Internal error: ~A"
                                  (sanitize-error-message e)))))))))

(defun %process-line (server line)
  "Parse a JSON-RPC line and dispatch to the appropriate handler.
Returns a JSON string response, or NIL for notifications."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) line)))
    (when (string= trimmed "")
      (return-from %process-line nil))
    ;; Counted before parsing: an exhausted stack is not always catchable,
    ;; and one that is not ends the worker.
    (when (json-too-deep-p trimmed)
      (log-event :warn "worker.parse.error" "error" "nested too deeply")
      (return-from %process-line
        (%encode-response
         (%make-error nil -32700 "Parse error: nested too deeply"
                      (worker-server-authenticated-p server)))))
    (let ((msg (handler-case
                   (decode-json-text trimmed)
                 (error (e)
                   (log-event :warn "worker.parse.error"
                              "error" (princ-to-string e))
                   (return-from %process-line
                     (%encode-response
                      (%make-error nil -32700 "Parse error"
                                  (worker-server-authenticated-p server))))))))
      (unless (hash-table-p msg)
        (return-from %process-line
          (%encode-response
           (%make-error nil -32600 "Invalid Request"
                        (worker-server-authenticated-p server)))))
      (let ((id (gethash "id" msg))
            (method (gethash "method" msg))
            (params (gethash "params" msg)))
        (cond
          ((and method id)
           (%dispatch-request server id method params))
          (method
           ;; Notification — no response
           nil)
          (t
           (%encode-response
            (%make-error id -32600 "Invalid Request"
                         (worker-server-authenticated-p server)))))))))

(defun %handle-connection (server stream)
  "Read JSON-RPC lines from STREAM and write responses until EOF.
Rejects all requests except worker/authenticate until the connection
is authenticated with the shared secret."
  (loop while (worker-server-running-p server)
        for line = (handler-case
                       (sb-ext:with-timeout *worker-read-timeout*
                         (%read-line-limited stream :eof +max-json-line-bytes+))
                     (sb-ext:timeout ()
                       (log-event :debug "worker.read.idle"
                                  "seconds" *worker-read-timeout*)
                       ;; Idle timeout — keep waiting rather than closing.
                       ;; The parent manages worker lifecycle via kill-worker
                       ;; or shutdown-pool, so we just loop.
                       :idle)
                     (error (e)
                       (log-event :warn "worker.read.error"
                                  "error" (princ-to-string e))
                       :eof))
        when (eq line :eof) do (return)
        when (stringp line)
        do (let ((resp (%process-line server line)))
             (when resp
               (handler-case
                   (progn
                     (write-line resp stream)
                     (force-output stream))
                 (stream-error (e)
                   (log-event :warn "worker.write.error"
                              "error" (princ-to-string e))
                   (return)))))))

(defun start-accept-loop (server)
  "Accept a single connection on SERVER and process requests.
Blocks until the client disconnects or STOP-SERVER is called.
Designed to be run in a dedicated thread."
  (let ((listener (worker-server-listen-socket server)))
    (log-event :info "worker.accept.waiting"
               "port" (worker-server-port server))
    (let ((client (handler-case
                      (usocket:socket-accept listener
                                            :element-type 'character)
                    (error (e)
                      (unless (not (worker-server-running-p server))
                        (log-event :warn "worker.accept.error"
                                   "error" (princ-to-string e)))
                      nil))))
      (when client
        ;; Close the listener socket — worker only serves one connection.
        ;; Prevents the port from remaining open while serving.
        (ignore-errors (usocket:socket-close listener))
        (setf (worker-server-listen-socket server) nil)
        (log-event :info "worker.accept.connected"
                   "port" (worker-server-port server))
        (unwind-protect
             (%handle-connection server (usocket:socket-stream client))
          (ignore-errors (usocket:socket-close client))
          (log-event :info "worker.connection.closed"
                     "port" (worker-server-port server)))))))

(defun stop-server (server)
  "Stop the worker SERVER.  Closes the listener socket and signals
the accept/read loop to exit."
  (setf (worker-server-running-p server) nil)
  (let ((sock (worker-server-listen-socket server)))
    (when sock
      (ignore-errors (usocket:socket-close sock))
      (setf (worker-server-listen-socket server) nil)))
  (log-event :info "worker.server.stopped"
             "port" (worker-server-port server)))
