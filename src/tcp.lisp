;;;; src/tcp.lisp

(defpackage #:cl-mcp/src/tcp
  (:use #:cl)
  (:import-from #:cl-mcp/src/log #:log-event)
  (:import-from #:cl-mcp/src/protocol #:make-state #:process-json-line)
  (:import-from #:cl-mcp/src/utils/system
                #:fd-count)
  (:import-from #:cl-mcp/src/proxy
                #:*use-worker-pool*)
  (:import-from #:cl-mcp/src/tools/registry
                #:set-enabled-tool-groups)
  (:import-from #:cl-mcp/src/pool
                #:initialize-pool #:shutdown-pool #:release-session)
  (:import-from #:cl-mcp/src/project-root #:forget-session-project-root)
  (:import-from #:cl-mcp/src/tools/repl-session #:close-repl-sessions)
  (:import-from #:bordeaux-threads #:thread-alive-p #:make-thread #:destroy-thread #:join-thread)
  (:shadowing-import-from #:cl-mcp/src/wire/framing
                         #:%read-line-limited #:+max-json-line-bytes+
                         #:line-too-long)
  (:import-from #:usocket)
  (:import-from #:cl-mcp/src/utils/sanitize #:encode-json-line)
  (:import-from #:cl-mcp/src/tools/helpers #:rpc-error)
  (:export
   #:*tcp-server-thread*
   #:*tcp-server-port*
   #:*tcp-read-timeout*
   #:*tcp-accept-timeout*
   #:tcp-server-running-p
   #:start-tcp-server-thread
   #:ensure-tcp-server-thread
   #:stop-tcp-server-thread
   #:serve-tcp))

(in-package #:cl-mcp/src/tcp)

(defparameter *tcp-server-thread* nil
  "Background TCP server thread created by START-TCP-SERVER-THREAD.")

(defparameter *tcp-server-port* nil
  "Port number of the currently running background TCP server.")

(defparameter *tcp-read-timeout* 10.0d0
  "Seconds to wait for data before checking the stop flag.
Does not disconnect on timeout to allow idle clients (e.g. AI agents thinking).")

(defparameter *tcp-accept-timeout* 5.0d0
  "Seconds to wait for an incoming connection before re-checking stop flags.")

(defparameter *tcp-listener* nil
  "Current listener socket, if any.")

(defparameter *tcp-stop-flag* nil
  "Flag set to request the TCP server loop to stop gracefully.")

(defparameter *tcp-conn-counter* 0
  "Monotonic counter used to tag connections in logs.")

(defun tcp-server-running-p ()
  "Return T when a background TCP server thread is alive."
  (and *tcp-server-thread*
       (bordeaux-threads:thread-alive-p *tcp-server-thread*)))

(declaim (ftype (function (&key (:host string) (:port (or integer null))
                                (:accept-once t) (:on-listening (or null function))
                                (:worker-pool t) (:tool-groups t))
                          (values t (or integer null) &optional))
                start-tcp-server-thread))
(defun start-tcp-server-thread (&key (host "127.0.0.1") (port 0)
                                     (accept-once t) on-listening
                                     (worker-pool nil worker-pool-supplied-p)
                                     (tool-groups nil tool-groups-supplied-p))
  "Start the TCP MCP server on a dedicated thread.
Returns the thread object and the bound PORT once the listener is up.
WORKER-POOL controls process isolation: T enables the worker pool,
NIL runs all tools in-process.  When not supplied, uses *use-worker-pool*.
TOOL-GROUPS switches on optional tool groups, as a list of keywords or strings,
for example (list :cl-spec).  Optional groups are off by default; when not
supplied, uses *enabled-tool-groups*, which comes from MCP_ENABLE_TOOL_GROUPS."
  (when (and *tcp-server-thread*
             (not (bordeaux-threads:thread-alive-p *tcp-server-thread*)))
    (setf *tcp-server-thread* nil
          *tcp-server-port* nil))
  (when (tcp-server-running-p)
    (log-event :info "tcp.thread.already-running" "port" *tcp-server-port*)
    (return-from start-tcp-server-thread (values *tcp-server-thread* *tcp-server-port*)))
  (when worker-pool-supplied-p
    (setf *use-worker-pool* worker-pool))
  (when tool-groups-supplied-p
    (set-enabled-tool-groups tool-groups))
  (let ((actual-port nil))
    (setf *tcp-stop-flag* nil)
    (log-event :info "tcp.thread.start" "host" host "port" port "accept-once" accept-once)
    (setf *tcp-server-thread*
          (bordeaux-threads:make-thread
           (lambda ()
             (serve-tcp :host host
                        :port port
                        :accept-once accept-once
                        :on-listening (lambda (p)
                                        (setf actual-port p)
                                        (setf *tcp-server-port* p)
                                        (when on-listening (funcall on-listening p))))
             (log-event :info "tcp.thread.exit"))
           :name "mcp-tcp-server"))
    (loop repeat 200
          until (or actual-port (not (tcp-server-running-p)))
          do (sleep 0.01d0))
    (values *tcp-server-thread* *tcp-server-port*)))

(declaim (ftype (function (&key (:host string)
                                (:port (or integer null))
                                (:accept-once t)
                                (:on-listening (or null function))
                                (:worker-pool t) (:tool-groups t))
                          (values (member :already-running :started nil) &optional))
                ensure-tcp-server-thread))
(defun ensure-tcp-server-thread (&key (host "127.0.0.1") (port 0)
                                      (accept-once nil) on-listening
                                      (worker-pool nil worker-pool-supplied-p)
                                      (tool-groups nil tool-groups-supplied-p))
  "Ensure a background TCP server thread is running.
Returns :already-running when one is alive, :started when a new one was
successfully started, or NIL if the start attempt failed.
WORKER-POOL controls process isolation: T enables the worker pool,
NIL runs all tools in-process.  When not supplied, uses *use-worker-pool*.
TOOL-GROUPS switches on optional tool groups, as a list of keywords or strings,
for example (list :cl-spec).  Optional groups are off by default; when not
supplied, uses *enabled-tool-groups*, which comes from MCP_ENABLE_TOOL_GROUPS."
  (cond
    ((tcp-server-running-p)
     (when (and on-listening *tcp-server-port*)
       (funcall on-listening *tcp-server-port*))
     :already-running)
    (t
     (when worker-pool-supplied-p
       (setf *use-worker-pool* worker-pool))
     (when tool-groups-supplied-p
       (set-enabled-tool-groups tool-groups))
     (multiple-value-bind (thr started-port)
         (start-tcp-server-thread :host host :port port
                                  :accept-once accept-once
                                  :on-listening on-listening)
       (declare (ignore thr))
       (when started-port :started)))))

(declaim (ftype (function () (values (member nil :stopped) &optional))
                stop-tcp-server-thread))
(defun stop-tcp-server-thread ()
  "Stop the background TCP server thread if it is running."
  (when (tcp-server-running-p)
    (log-event :info "tcp.thread.stop" "port" *tcp-server-port*)
    (setf *tcp-stop-flag* t)
    ;; Nudge the accept loop by making a loopback connection so wait-for-input/accept unblocks.
    (when *tcp-server-port*
      (ignore-errors
       (let ((sock (usocket:socket-connect "127.0.0.1" *tcp-server-port*
                                           :timeout 1.0d0
                                           :element-type 'character)))
         (when sock
           (ignore-errors (usocket:socket-close sock))))))
    (when *tcp-listener*
      (ignore-errors (usocket:socket-close *tcp-listener*)))
    (when *tcp-server-thread*
      (handler-case
          (bordeaux-threads:join-thread *tcp-server-thread*)
        (error () nil))
      (when (bordeaux-threads:thread-alive-p *tcp-server-thread*)
        ;; Fall back to destroy-thread if it refused to stop.
        (bordeaux-threads:destroy-thread *tcp-server-thread*)))
    (setf *tcp-server-thread* nil
          *tcp-server-port* nil
          *tcp-listener* nil)
    :stopped))

(defun %error-response-line (code message)
  "Return the JSON-RPC error response with CODE and MESSAGE and a null id, as
one line of JSON (ENCODE-JSON-LINE): the answer to a line that never became a
request, so there is no id to echo."
  (encode-json-line (rpc-error nil code message)))

(defparameter *too-large-response*
  (%error-response-line -32600 "Request too large")
  "The response line to a request longer than +MAX-JSON-LINE-BYTES+.")

(defparameter *undecodable-response*
  (%error-response-line -32700 "Parse error: the request is not valid UTF-8")
  "The response line to a request line that is not UTF-8.")

(defun %read-request-line (stream conn-id)
  "Read the next request line from STREAM.
Return the line as a string, or one of these keywords:
:EOF when the client closed its side; :TOO-LONG when the line exceeded
+MAX-JSON-LINE-BYTES+ (the rest of it is drained); :UNDECODABLE when the line
held bytes that are not UTF-8 (the whole line is consumed, so the next read
starts at the next request); :IO-ERROR when the stream failed, for instance on
a reset from the client.  No stream condition escapes: this runs on a client
thread, where an unhandled one would stop the thread in the debugger and leave
the session and its worker held."
  (let ((undecodable nil))
    (handler-case
        (handler-bind ((sb-int:stream-decoding-error
                         (lambda (condition)
                           ;; Skip the bad bytes and read on to the end of the
                           ;; line, so the line is consumed whole.
                           (setf undecodable t)
                           (let ((restart (find-restart 'sb-int:attempt-resync
                                                        condition)))
                             (when restart (invoke-restart restart))))))
          (let ((line (handler-case
                          (%read-line-limited stream :eof +max-json-line-bytes+)
                        (line-too-long (e)
                          (log-event :warn "tcp.read.line-too-long"
                                     "conn" conn-id
                                     "error" (princ-to-string e))
                          ;; Drain remaining bytes on the current line
                          ;; so the next read starts fresh.
                          (loop for ch = (read-char stream nil nil)
                                while (and ch (not (char= ch #\Newline))))
                          :too-long))))
            (if (and undecodable (stringp line))
                (progn
                  (log-event :warn "tcp.read.undecodable" "conn" conn-id)
                  :undecodable)
                line)))
      (stream-error (e)
        (log-event :warn "tcp.read.error"
                   "conn" conn-id
                   "error" (princ-to-string e))
        :io-error))))

(defun %write-response-line (line stream conn-id)
  "Write LINE and a newline to STREAM and flush it.
Return T, or NIL when the stream failed (the client is gone)."
  (handler-case
      (progn
        (write-line line stream)
        (finish-output stream)
        (log-event :debug "tcp.flushed" "conn" conn-id)
        t)
    (stream-error (e)
      (log-event :warn "tcp.write.error"
                 "conn" conn-id
                 "error" (princ-to-string e))
      nil)))

(defun %process-stream (stream socket conn-id remote state)
  (let ((log-context (list "conn" conn-id "remote" remote)))
    (let ((cl-mcp/src/log:*log-context* log-context)
          (cl-mcp/src/protocol:*current-session-id*
            (format nil "tcp-~A" conn-id)))
      (loop
        ;; Use timeout as a heartbeat to check for the stop flag
        ;; WAIT-FOR-INPUT calls LISTEN, which reads, so a reset that arrived
        ;; since the last read is met here as often as in the read itself.
        for ready = (handler-case
                        (usocket:wait-for-input (list socket)
                                                :timeout *tcp-read-timeout*)
                      (stream-error (e)
                        (log-event :warn "tcp.read.error"
                                   "conn" conn-id
                                   "error" (princ-to-string e))
                        (return)))
        do (cond
             ((null ready)
              ;; Timeout occurred. Do not close the connection immediately.
              ;; Keep the connection alive to allow for client idle time (e.g. agent thinking).
              ;; Only exit the loop if a server stop was requested.
              (when *tcp-stop-flag*
                (log-event :info "tcp.stop.requested" "conn" conn-id)
                (return)))
             (t
              ;; Data available, proceed to read
              (let ((line (%read-request-line stream conn-id)))
                (case line
                  (:eof
                   (log-event :info "tcp.read.eof" "conn" conn-id)
                   (return))
                  (:io-error
                   (return))
                  (:too-long
                   ;; Return JSON-RPC error and continue the connection
                   (unless (%write-response-line *too-large-response*
                                                 stream conn-id)
                     (return)))
                  (:undecodable
                   ;; JSON text is UTF-8 (RFC 8259), so a line that is not
                   ;; is not JSON: a parse error, and the connection goes on.
                   ;; stdio differs: SBCL decodes stdin with a replacement
                   ;; character, so there the same bytes arrive as U+FFFD.
                   (unless (%write-response-line *undecodable-response*
                                                 stream conn-id)
                     (return)))
                  (t
                   (log-event :debug "tcp.read" "conn" conn-id "line" line)
                   (let ((resp (process-json-line line state)))
                     (log-event :debug "tcp.response"
                                "conn" conn-id
                                "resp-nil" (null resp))
                     (when resp
                       (log-event :debug "tcp.write"
                                  "conn" conn-id
                                  "resp" resp)
                       (unless (%write-response-line resp stream conn-id)
                         (return)))))))))))))

(defun %tcp-accept-client (listener)
  (handler-case
      (usocket:socket-accept listener :element-type 'character)
    (error (e)
      (log-event :warn "tcp.accept.fail" "error" (princ-to-string e))
      nil)))

(defun %tcp-handle-client (client conn-id)
  (let ((stream nil)
        (state (make-state)))
    (unwind-protect
         (progn
           (when client
             (let ((remote (ignore-errors (usocket:get-peer-address client))))
               (log-event :info "tcp.accept" "conn" conn-id "remote" remote)
               (setf stream (usocket:socket-stream client))
               ;; This is a thread of its own: a condition left unhandled
               ;; here would stop it in the debugger before the cleanup
               ;; below, holding the session and its worker for good.  So
               ;; every serious condition (a STORAGE-CONDITION or an
               ;; SB-EXT:TIMEOUT is not an ERROR) ends the connection, and
               ;; nothing the report signals can escape the handler.
               (handler-case (%process-stream stream client conn-id remote state)
                 (serious-condition (e)
                   (handler-case
                       (log-event :warn "tcp.conn.error"
                                  "conn" conn-id
                                  "error" (princ-to-string e))
                     (serious-condition () nil))))))
           t)
      (when stream (ignore-errors (close stream)))
      (when client (ignore-errors (usocket:socket-close client)))
      (close-repl-sessions state)
      (forget-session-project-root (format nil "tcp-~A" conn-id))
      (when *use-worker-pool*
        (ignore-errors
         (release-session (format nil "tcp-~A" conn-id))))
      (log-event :info "tcp.conn.closed"
                 "conn" conn-id
                 "fd" (fd-count)))))

(defun %tcp-accept-loop (listener accept-once)
  (loop while (not *tcp-stop-flag*)
        do (let ((ready
                   (handler-case
                       (usocket:wait-for-input (list listener) :timeout
                                               *tcp-accept-timeout*)
                     ;; Socket closed during shutdown - exit gracefully
                     (usocket:bad-file-descriptor-error ()
                       (log-event :debug "tcp.accept.shutdown" "reason" "socket-closed")
                       (return)))))
             (cond
               ((null ready)
                (log-event :debug "tcp.accept.timeout" "timeout"
                           *tcp-accept-timeout*))
               (accept-once
                (let ((client (%tcp-accept-client listener)))
                  (when client (%tcp-handle-client client 0))
                  (return)))
               (t
                (handler-case
                    (let ((conn-id (incf *tcp-conn-counter*))
                          (client (%tcp-accept-client listener)))
                      (when client
                        (bordeaux-threads:make-thread
                         (lambda () (%tcp-handle-client client conn-id)) :name
                         (format nil "mcp-client-~A" conn-id))))
                  (error (e)
                    (log-event :warn "tcp.accept.error" "error"
                               (princ-to-string e)))))))))

(defun serve-tcp (&key (host "127.0.0.1") (port 0) (accept-once t) on-listening
                       (worker-pool nil worker-pool-supplied-p)
                       (tool-groups nil tool-groups-supplied-p))
  "Serve MCP over TCP. If PORT is 0, an ephemeral port is chosen.
Calls ON-LISTENING with the actual port when ready. If ACCEPT-ONCE is T,
accepts a single connection and returns T after the client closes.
WORKER-POOL controls process isolation: T enables the worker pool,
NIL runs all tools in-process.  When not supplied, uses *use-worker-pool*.
TOOL-GROUPS switches on optional tool groups, as a list of keywords or strings,
for example (list :cl-spec).  Optional groups are off by default; when not
supplied, uses *enabled-tool-groups*, which comes from MCP_ENABLE_TOOL_GROUPS."
  (when worker-pool-supplied-p
    (setf *use-worker-pool* worker-pool))
  (when tool-groups-supplied-p
    (set-enabled-tool-groups tool-groups))
  (let ((listener nil)
        (pool-initialized nil))
    (setf *tcp-stop-flag* nil)
    (when *use-worker-pool*
      (initialize-pool)
      (setf pool-initialized t))
    ;; Early exit if socket creation is not permitted (e.g., sandboxed CI).
    (handler-case
        (setf listener (usocket:socket-listen host port
                                              :reuse-address t
                                              :element-type 'character))
      (error (e)
        (when pool-initialized (ignore-errors (shutdown-pool)))
        (log-event :warn "tcp.listen.error" "error" (princ-to-string e))
        (return-from serve-tcp nil)))
    (unwind-protect
         (progn
           (setf *tcp-listener* listener)
           (let ((actual (usocket:get-local-port listener)))
             (when on-listening (funcall on-listening actual)))
           (%tcp-accept-loop listener accept-once))
      (when listener (ignore-errors (usocket:socket-close listener)))
      (setf *tcp-listener* nil)
      (when pool-initialized (ignore-errors (shutdown-pool))))))
