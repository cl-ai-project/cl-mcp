;;;; src/worker-client.lisp
;;;;
;;;; Parent-side module for spawning worker child processes,
;;;; communicating with them via JSON-RPC over TCP, and managing
;;;; their lifecycle (kill, restart).
;;;;
;;;; Workers are SBCL child processes launched via sb-ext:run-program.
;;;; Each worker outputs a JSON handshake on stdout containing
;;;; tcp_port, swank_port, and pid.  The parent connects to the
;;;; worker's TCP port and sends JSON-RPC requests line-by-line.

(defpackage #:cl-mcp/src/worker-client
  (:use #:cl)
  (:import-from #:alexandria #:alist-hash-table)
  (:import-from #:cl-mcp/extensions #:worker-method-systems)
  (:import-from #:bordeaux-threads
                #:make-lock #:with-lock-held)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/log #:log-event #:*log-stream* #:*log-lock*)
  (:import-from #:usocket)
  (:import-from #:cl-mcp/src/utils/random #:generate-random-hex-string)
  (:import-from #:cl-mcp/src/utils/nesting #:json-too-deep-p #:+max-json-nesting+)
  (:import-from #:cl-mcp/src/wire/framing
                #:%read-line-limited #:+max-json-line-bytes+ #:line-too-long)
  (:import-from #:cl-mcp/src/utils/sanitize
                #:decode-json-text #:encode-json-line #:sanitize-for-json)
  (:import-from #:cl-mcp/src/utils/deadline
                #:*retired-leaked-thread-reason*
                #:+leaked-thread-exit-code+)
  (:import-from #:cl-mcp/src/reset-events
                #:record-termination
                #:amend-termination-output)
  (:export #:worker
           #:make-worker
           #:spawn-worker
           #:worker-rpc
           #:worker-rpc-error
           #:rpc-not-sent
           #:rpc-not-sent-reason
           #:rpc-answer-withdrawn
           #:worker-tcp-port
           #:worker-swank-port
           #:worker-pid
           #:worker-state
           #:worker-session-id
           #:worker-init-state #:worker-init-error
           #:worker-id
           #:worker-leaked-threads
           #:worker-stream-lock
           #:record-worker-termination
           #:worker-process-info
           #:worker-output-tail
           #:kill-worker
           #:worker-crashed
           #:worker-crashed-reason
           #:worker-spawn-failed
           #:+max-json-line-bytes+
           #:%read-line-limited
           #:line-too-long
           #:worker-crash-history-pushed-p
           #:*reaper-threads*
           #:*reaper-threads-lock*
           #:*defer-reaper-joins*
           #:signal-worker-terminate
           #:worker-last-crash-reason
           #:worker-last-exit-status
           #:worker-last-exit-code
           #:worker-retired-p
           #:worker-retirement-recorded
           #:exit-code-says-retired-p))

(in-package #:cl-mcp/src/worker-client)

;;; ---------------------------------------------------------------------------
;;; Configuration
;;; ---------------------------------------------------------------------------

(defconstant +worker-protocol-version+ 1
  "Expected worker protocol version.  Logs a warning on mismatch
but does not hard-fail for forward compatibility.")

(defparameter *worker-startup-timeout* 30
  "Maximum seconds to wait for a worker handshake after launch.")

(defvar *worker-id-counter* 0
  "Monotonically increasing worker ID counter.")

(defvar *worker-id-lock* (bt:make-lock "worker-id-lock")
  "Lock protecting *worker-id-counter*.")

(defvar *reaper-threads* nil
  "List of active reaper threads spawned by %mark-worker-crashed.
Each thread terminates and self-removes after reaping its process.")

(defvar *reaper-threads-lock* (bt:make-lock "reaper-threads-lock")
  "Lock protecting *reaper-threads*.")

(defvar *defer-reaper-joins* nil
  "When true, KILL-WORKER leaves joining crash reapers to its caller.
Pool shutdown waits for them together under one deadline.")

;;; ---------------------------------------------------------------------------
;;; Conditions
;;; ---------------------------------------------------------------------------

(define-condition worker-crashed (error)
  ((worker :initarg :worker :reader worker-crashed-worker)
   (reason :initarg :reason :reader worker-crashed-reason
           :initform "unknown"))
  (:report (lambda (c s)
             (format s "Worker ~A (PID ~A) ~A"
                     (worker-id (worker-crashed-worker c))
                     (worker-pid (worker-crashed-worker c))
                     (let ((r (worker-crashed-reason c)))
                       (if (string= r "timeout")
                           "timed out"
                           (format nil "crashed (~A)" r)))))))

(define-condition worker-spawn-failed (error)
  ((message :initarg :message :reader worker-spawn-failed-message))
  (:report (lambda (c s)
             (format s "Failed to spawn worker: ~A"
                     (worker-spawn-failed-message c)))))

(define-condition worker-rpc-error (error)
  ((code :initarg :code :reader worker-rpc-error-code)
   (message :initarg :message :reader worker-rpc-error-message)
   ;; Carried on the condition because the count rides the same envelope as
   ;; the error, and the reader signals before it can return anything.  Its
   ;; only consumer is WORKER-RPC, which records it before re-signalling.
   (leaked-threads :initarg :leaked-threads :initform nil
                   :reader worker-rpc-error-leaked-threads))
  (:report (lambda (c s)
             (format s "JSON-RPC error ~A: ~A"
                     (worker-rpc-error-code c)
                     (worker-rpc-error-message c))))
  (:documentation "Legitimate JSON-RPC error response from a worker handler.
Distinct from protocol errors (parse failure, ID mismatch) which
indicate stream corruption and require marking the worker crashed."))

(define-condition rpc-not-sent (error)
  ((worker :initarg :worker :reader rpc-not-sent-worker)
   (reason :initarg :reason :reader rpc-not-sent-reason))
  (:report (lambda (condition stream)
             (format stream "The request was not sent to worker ~A: ~(~A~)."
                     (ignore-errors (worker-id (rpc-not-sent-worker condition)))
                     (rpc-not-sent-reason condition))))
  (:documentation "Signalled by WORKER-RPC when its BEFORE-SEND hook withheld
the request.  Nothing reached the worker, whose stream and state are as they
were: the request did not run."))

(define-condition rpc-answer-withdrawn (error)
  ((worker :initarg :worker :reader rpc-answer-withdrawn-worker))
  (:report (lambda (condition stream)
             (format stream "Worker ~A answered, and the answer was withdrawn."
                     (ignore-errors
                      (worker-id (rpc-answer-withdrawn-worker condition))))))
  (:documentation "Signalled by WORKER-RPC when its AFTER-RECEIVE hook declined
to publish an answer the worker gave -- because a cancellation stopped the
worker first.  The request reached the worker; the answer is not delivered,
and the cancellation stands."))

;;; ---------------------------------------------------------------------------
;;; Worker struct
;;; ---------------------------------------------------------------------------

(defstruct worker
  "Represents a child worker process and its communication channel.
The pool lock protects INIT-STATE and INIT-ERROR. INIT-STATE is NIL until the
per-worker hook starts, then :INITIALIZING until it reaches :RUNNING or :FAILED.
INIT-ERROR holds the failure message in :FAILED state and is NIL otherwise."
  (id nil)
  (state :dead :type keyword)
  (process-info nil)
  ;; Set under the stream lock when crash cleanup takes ownership of PROCESS-INFO.
  (reaper-thread nil)
  (stream nil)
  (socket nil)
  (stream-lock (make-lock "worker-stream-lock"))
  (tcp-port nil)
  (swank-port nil)
  (pid nil)
  (session-id nil)
  ;; Parent-side per-worker readiness, protected by the pool lock.
  (init-state nil)
  (init-error nil)
  (request-counter 0 :type integer)
  (stderr-thread nil)
  ;; The last lines the worker wrote to stderr, oldest first, at most
  ;; +STDERR-TAIL-LINES+ (see %NOTE-STDERR-LINE).  Written by the drain thread
  ;; and read by whoever explains the worker's death, each under its own lock
  ;; held for no longer than a push or a copy.
  (stderr-tail nil)
  (stderr-tail-lock (make-lock "worker-stderr-tail-lock"))
  ;; Count of threads the worker last reported a deadline could not stop.
  ;; Shown by pool-status, and load-bearing besides: it is the corroborating
  ;; witness in %RETIRED-FOR-LEAKED-THREAD-P, without which an exit code any
  ;; evaluated form can produce would be taken as proof of a retirement.
  (leaked-threads 0 :type integer)
  ;; Whether this worker's *own* death was a deliberate retirement.  Recorded
  ;; by whoever classified it -- the RPC that saw the EOF, or the pool's
  ;; health monitor -- and kept apart from LAST-CRASH-REASON, which records
  ;; how the transport failed rather than why the worker ended.  The answer
  ;; disables the session's circuit breaker for this death, so it must be
  ;; about this worker's own death and nothing else.
  ;;
  ;; Read through WORKER-RETIRED-P rather than directly: the writer and the
  ;; readers hold different locks, so the pairing that makes this visible is
  ;; a barrier rather than a lock.
  (retirement-recorded nil :type boolean)
  (crash-history-pushed-p nil :type boolean)
  (last-crash-reason nil)
  (last-exit-status nil)
  (last-exit-code nil))

;;; ---------------------------------------------------------------------------
;;; Internal helpers — ID generation
;;; ---------------------------------------------------------------------------

(defun %next-worker-id ()
  "Return the next monotonically increasing worker ID."
  (bt:with-lock-held (*worker-id-lock*)
    (incf *worker-id-counter*)))

;;; ---------------------------------------------------------------------------
;;; Internal helpers — environment
;;; ---------------------------------------------------------------------------

(defparameter *worker-env-denylist*
  '("MCP_WORKER_SECRET" "MCP_WORKER_ID" "MCP_PARENT_PID" "MCP_LOG_FILE"
    "MCP_WORKER_METHOD_SYSTEMS"
    ;; The parent is the sole reader of these; the worker receives init
    ;; params via RPC.  Denylisting prevents init forms that embed secrets
    ;; from leaking into every worker's environment.
    "MCP_WORKER_INIT_SYSTEM" "MCP_WORKER_INIT_ENTRY" "MCP_WORKER_INIT_EVAL"
    "MCP_WORKER_INIT_PACKAGE" "MCP_WORKER_INIT_MAX_FAILURES"
    "MCP_WORKER_INIT_MODE" "MCP_WORKER_INIT_DEPENDENCY_WARNINGS"
    ;; Read only where the parent builds a worker's command line.
    "MCP_WORKER_DYNAMIC_SPACE_SIZE")
  "Environment variables that must NOT be inherited from the parent.
MCP_WORKER_SECRET/ID/PARENT_PID are set explicitly per-worker.
MCP_LOG_FILE is excluded so workers don't write to the parent's log file.
MCP_WORKER_INIT_* are read only by the parent and passed as RPC params.
MCP_WORKER_DYNAMIC_SPACE_SIZE is read only by the parent, for the command line.")

(defun %build-environment (secret id)
  "Build the environment for worker processes.
Inherits the parent's full environment (this is a local-only dev tool),
adding MCP-specific variables and excluding only those that would
conflict with per-worker overrides."
  (let ((env (list (format nil "MCP_WORKER_SECRET=~A" secret)
                   (format nil "MCP_WORKER_ID=~A" id)
                   (format nil "MCP_PARENT_PID=~A" (sb-posix:getpid))
                   (format nil "MCP_WORKER_METHOD_SYSTEMS=~A"
                           (encode-json-line
                            (alist-hash-table (worker-method-systems) :test #'equal)))
                   "MCP_NO_WORKER_POOL=1")))
    (when *project-root*
      ;; NATIVE-NAMESTRING, paired with the worker's PARSE-UNIX-NAMESTRING in
      ;; %SETUP-PROJECT-ROOT. NAMESTRING escapes [ and ] for the pathname
      ;; reader, which only cancelled out while the worker read it back with
      ;; that same reader; against native parsing it leaves the backslash in
      ;; the directory name. Change either side and the other must follow.
      (push (format nil "MCP_PROJECT_ROOT=~A" (uiop:native-namestring *project-root*))
            env))
    ;; Inherit all parent environment variables except those that
    ;; conflict with per-worker overrides set above.
    (dolist (entry (sb-ext:posix-environ))
      (let ((eq-pos (position #\= entry)))
        (when eq-pos
          (let ((name (subseq entry 0 eq-pos)))
            (unless (or (member name *worker-env-denylist* :test #'string=)
                        ;; Also skip variables we set explicitly above
                        (string= name "MCP_NO_WORKER_POOL")
                        (string= name "MCP_PROJECT_ROOT"))
              (push entry env))))))
    env))

;;; ---------------------------------------------------------------------------
;;; Internal helpers — process launch
;;; ---------------------------------------------------------------------------

(defun %roswell-p ()
  "Return T when running under Roswell."
  (and (member :ros.init *features*) t))

(defvar *cached-ros-path* nil
  "Cached result of %find-ros-path to avoid repeated subprocess forks.")

(defun %find-ros-path ()
  "Locate the ros executable.  Returns the absolute path as a string,
or \"ros\" if not found (relying on PATH).  Caches the result after
the first successful lookup."
  (or *cached-ros-path*
      (setf *cached-ros-path*
            (handler-case
                (let ((path (string-trim '(#\Newline #\Return #\Space)
                                         (uiop:run-program '("which" "ros")
                                                            :output :string))))
                  (if (and path (plusp (length path)))
                      path
                      "ros"))
              (error () "ros")))))

(defvar *cached-sbcl-path* nil
  "Cached result of %find-sbcl-path.")

(defun %find-sbcl-path ()
  "Locate the sbcl executable. Uses argv[0] of the running process first,
falls back to 'which sbcl'."
  (or *cached-sbcl-path*
      (setf *cached-sbcl-path*
            (or (let ((argv0 (first sb-ext:*posix-argv*)))
                  (when (and argv0 (search "sbcl" argv0))
                    argv0))
                (handler-case
                    (let ((path (string-trim '(#\Newline #\Return #\Space)
                                  (uiop:run-program
                                   '("which" "sbcl") :output :string))))
                      (if (and path (plusp (length path))) path "sbcl"))
                  (error () "sbcl"))))))

(defun %quicklisp-setup-path ()
  "Return the absolute path to Quicklisp's setup.lisp if Quicklisp is
loaded in the current image, or NIL otherwise."
  (let ((ql-pkg (find-package :quicklisp)))
    (when ql-pkg
      (let ((sym (find-symbol "*QUICKLISP-HOME*" ql-pkg)))
        (when (and sym (boundp sym))
          (let ((home (symbol-value sym)))
            (when home
              (namestring (merge-pathnames "setup.lisp"
                                           (namestring home))))))))))

(defun %bootstrap-script ()
  "Return the file loaded before workers can compile into their shared ASDF cache."
  (asdf:system-relative-pathname :cl-mcp "scripts/worker-bootstrap.lisp"))

(defvar *ignored-dynamic-space-values* nil
  "Values of MCP_WORKER_DYNAMIC_SPACE_SIZE already reported as unusable, so that
a bad value is logged once rather than at every worker launch.")

(defconstant +min-dynamic-space-megabytes+ 128
  "Least heap MCP_WORKER_DYNAMIC_SPACE_SIZE may ask for: SBCL's core alone takes
12 MB and a worker has to load systems.")

(defconstant +max-dynamic-space-megabytes+ (* 1024 1024)
  "Most heap MCP_WORKER_DYNAMIC_SPACE_SIZE may ask for (1 TB).  SBCL itself dies
at start-up, on this platform, a little beyond that.")

(defun %dynamic-space-megabytes (text)
  "The size TEXT names in megabytes, or NIL when it is not one of the forms that
SBCL's --dynamic-space-size is known to read the same way.  TEXT is decimal
digits, the first 1 to 9, with an optional KB, MB, GB or TB suffix in either
case; digits alone are megabytes.  Stricter than SBCL, which also reads KiB,
MiB, GiB and TiB, hexadecimal, and octal for a leading 0: those are refused
rather than risk reading them differently."
  (let* ((length (length text))
         (suffix (and (> length 2)
                      (let ((unit (string-upcase (subseq text (- length 2)))))
                        (find unit '("KB" "MB" "GB" "TB") :test #'string=))))
         (digits (if suffix (subseq text 0 (- length 2)) text)))
    ;; The first digit is 1 to 9: SBCL reads the number with strtoul in base 0,
    ;; so a leading 0 is octal ("0128" is fatal, "0512" is 330 MB).
    (when (and (<= 1 (length digits) 12)
               (char<= #\1 (char digits 0) #\9)
               (every (lambda (char) (char<= #\0 char #\9)) digits))
      (let ((number (parse-integer digits)))
        (cond ((null suffix) number)
              ((string= suffix "KB") (/ number 1024))
              ((string= suffix "MB") number)
              ((string= suffix "GB") (* number 1024))
              (t (* number 1024 1024)))))))

(defun %worker-dynamic-space-size ()
  "The heap to launch workers with, as MCP_WORKER_DYNAMIC_SPACE_SIZE gives it,
or NIL to take SBCL's default.

The text is passed on exactly as written, and only when SBCL would read it as
a size between +MIN-DYNAMIC-SPACE-MEGABYTES+ and +MAX-DYNAMIC-SPACE-MEGABYTES+:
a worker that cannot start takes every request down with it, so anything else
is ignored, with one log line per distinct value, and never reaches a command
line."
  (let ((value (uiop:getenv "MCP_WORKER_DYNAMIC_SPACE_SIZE")))
    (when (and value (plusp (length value)))
      (let ((megabytes (%dynamic-space-megabytes value)))
        (cond ((and megabytes
                    (<= +min-dynamic-space-megabytes+ megabytes
                        +max-dynamic-space-megabytes+))
               value)
              (t (unless (member value *ignored-dynamic-space-values* :test #'string=)
                   (push value *ignored-dynamic-space-values*)
                   (log-event :warn "worker.dynamic-space-size.ignored"
                              "variable" "MCP_WORKER_DYNAMIC_SPACE_SIZE"
                              "value" (sanitize-for-json
                                       (subseq value 0 (min (length value) 64)))
                              "reason" (concatenate 'string
                                                    "not a size SBCL accepts (digits, the first "
                                                    "1 to 9, with an optional KB, MB, GB or TB "
                                                    "suffix, 128MB to 1TB); workers keep the "
                                                    "default heap")))
                 nil))))))

(defun %build-ros-args ()
  "Build command-line arguments for spawning a worker via Roswell.
With MCP_WORKER_DYNAMIC_SPACE_SIZE set (see %WORKER-DYNAMIC-SPACE-SIZE), the
first argument is Roswell's `dynamic-space-size=<value>' option.  Roswell reads
-l as a Lisp pathname, where SBCL's --load takes a native filename."
  (append (let ((size (%worker-dynamic-space-size)))
            (and size (list (format nil "dynamic-space-size=~A" size))))
          (list "run" "-l" (namestring (%bootstrap-script))
                "-s" "cl-mcp/worker"
                "-e" "(cl-mcp/scripts/worker-bootstrap:release)"
                "-e" "(cl-mcp/worker:start)")))

(defun %build-sbcl-args ()
  "Build command-line arguments for spawning a worker via bare SBCL.
Configures ASDF source registry to find cl-mcp, optionally loads
Quicklisp setup.lisp if available, loads the worker system via ASDF,
and calls the entry point.

Pre-requires sb-posix because worker FASLs (log.fasl, worker/main.fasl)
embed package-qualified references to sb-posix:getpid etc.  SBCL
resolves those package names at FASL-load time, so the contrib must
be present before any cl-mcp FASL is loaded.  cl-mcp.asd also issues
this require, but doing it here guards against future changes that
might bypass the .asd.

With MCP_WORKER_DYNAMIC_SPACE_SIZE set (see %WORKER-DYNAMIC-SPACE-SIZE), the
first runtime argument is --dynamic-space-size <value>."
  (let ((source-dir (namestring (asdf:system-source-directory :cl-mcp)))
        (ql-setup (%quicklisp-setup-path))
        (heap (%worker-dynamic-space-size)))
    (append
     (when heap
       (list "--dynamic-space-size" heap))
     (list "--noinform" "--non-interactive"
           "--eval" "(require :sb-posix)")
     (when ql-setup
       (list "--load" ql-setup))
     (list
      "--eval" "(require :asdf)"
      "--eval" (format nil "(asdf:initialize-source-registry '(:source-registry :inherit-configuration (:tree ~S)))"
                       source-dir)
      "--load" (uiop:native-namestring (%bootstrap-script))
      "--eval" "(asdf:load-system :cl-mcp/worker)"
      "--eval" "(cl-mcp/scripts/worker-bootstrap:release)"
      "--eval" "(cl-mcp/worker:start)"))))

(defun %launch-worker-process (secret id)
  "Launch a worker child process via sb-ext:run-program.
Returns the sb-ext:process object with stdout and stderr as streams.
Uses ros-run when running under Roswell, bare sbcl otherwise."
  (let ((env (%build-environment secret id)))
    (if (%roswell-p)
        (let ((ros-path (%find-ros-path)))
          (sb-ext:run-program ros-path
                              (%build-ros-args)
                              :output :stream :error :stream :wait nil
                              :search t :environment env))
        (let ((sbcl-path (%find-sbcl-path)))
          (sb-ext:run-program sbcl-path
                              (%build-sbcl-args)
                              :output :stream :error :stream :wait nil
                              :search t :environment env)))))

;;; ---------------------------------------------------------------------------
;;; Internal helpers — handshake
;;; ---------------------------------------------------------------------------

(defun %parse-handshake-from-stream (stdout)
  "Read lines from STDOUT until a valid handshake JSON line is found.
Skips non-JSON lines.  Returns (values tcp-port swank-port pid).
A JSON null swank_port becomes NIL, as in the rest of the worker's handshake."
  (loop for line = (%read-line-limited stdout nil +max-json-line-bytes+)
        unless line do
          (error 'worker-spawn-failed
                 :message "Worker closed stdout before handshake")
        ;; A line nested too deeply to parse safely is not the handshake.
        do (let ((json (and (not (json-too-deep-p line))
                            (ignore-errors (decode-json-text line)))))
             (when (and (hash-table-p json) (gethash "tcp_port" json))
               (let ((tcp-port (gethash "tcp_port" json))
                     (swank-port (gethash "swank_port" json))
                     (pid (gethash "pid" json)))
                 (unless (integerp tcp-port)
                   (error 'worker-spawn-failed
                          :message "Handshake tcp_port is not an integer"))
                 ;; Check protocol version (warn on mismatch, don't hard-fail)
                 (let ((version (gethash "protocol_version" json)))
                   (when (and version (integerp version)
                              (/= version +worker-protocol-version+))
                     (log-event :warn "worker.handshake.version-mismatch"
                                "expected" +worker-protocol-version+
                                "got" version)))
                 (return (values tcp-port
                                 (when (integerp swank-port) swank-port)
                                 pid)))))))

(defun %read-handshake (process timeout)
  "Read the JSON handshake line from the worker's stdout.
Returns three values: tcp-port, swank-port (or NIL), pid.
Delegates to %PARSE-HANDSHAKE-FROM-STREAM with a timeout wrapper.
Signals WORKER-SPAWN-FAILED on timeout or if stdout is closed
before a valid handshake is found."
  (let ((stdout (sb-ext:process-output process)))
    (handler-case
        (sb-ext:with-timeout timeout
          (%parse-handshake-from-stream stdout))
      (sb-ext:timeout ()
        (error 'worker-spawn-failed
               :message (format nil "Worker handshake timed out after ~Ds"
                                timeout))))))

;;; ---------------------------------------------------------------------------
;;; Internal helpers — TCP connection
;;; ---------------------------------------------------------------------------

(defun %connect-to-worker (host port)
  "Open a TCP connection to the worker at HOST:PORT.
Returns the usocket object.  The stream is accessible via
USOCKET:SOCKET-STREAM.  Uses a 10-second timeout via
SB-EXT:WITH-TIMEOUT to avoid blocking on OS TCP timeout
(60-120s) when the worker listener is not yet ready.

We intentionally avoid usocket's :timeout and :connection-timeout
keyword arguments:
  - :timeout sets SO_RCVTIMEO on the socket, causing
    SB-SYS:IO-TIMEOUT on any worker operation >10s (PR #67 bug).
  - :connection-timeout was added in usocket 0.8.x and is
    unavailable in older versions (e.g. 0.7.x via Qlot).
SB-EXT:WITH-TIMEOUT provides connect-phase timeout without
either issue."
  (handler-case
      (sb-ext:with-timeout 10
        (usocket:socket-connect host port :element-type 'character))
    (sb-ext:timeout ()
      (error "Connection to worker at ~A:~A timed out after 10s"
             host port))))

;;; ---------------------------------------------------------------------------
;;; Internal helpers — JSON-RPC
;;; ---------------------------------------------------------------------------

(defun %send-json-rpc (stream id method params)
  "Write a JSON-RPC 2.0 request to STREAM as a single line, through
ENCODE-JSON-LINE: a client's \\uDFFF decodes to a lone surrogate, yason writes
it raw, and the UTF-8 write failing was taken for the worker crashing."
  (let ((req (make-hash-table :test 'equal)))
    (setf (gethash "jsonrpc" req) "2.0"
          (gethash "id" req) id
          (gethash "method" req) method)
    (when params
      (setf (gethash "params" req) params))
    (let ((json-line (encode-json-line req)))
      (write-line json-line stream)
      (force-output stream))))

(defun %read-json-rpc-response (stream id timeout &key preserve-json-types)
  "Read a JSON-RPC 2.0 response from STREAM matching ID.
When TIMEOUT is non-NIL, signals SB-EXT:TIMEOUT after that many
seconds.  Returns the parsed JSON hash-table on success.

PRESERVE-JSON-TYPES parses the response so that encoding it again writes the
same JSON: false as YASON:FALSE, true as YASON:TRUE, null as :NULL and every
array as a vector.  Without it -- yason's defaults, which the parent's own
callers read with Lisp truth tests -- false and null both arrive as NIL, and
a result relayed to a client says null for both.
Signals WORKER-RPC-ERROR for legitimate JSON-RPC error responses
from the worker handler.  Signals SIMPLE-ERROR for protocol-level
failures (parse errors, ID mismatches) which indicate stream
corruption."
  (flet ((do-read ()
           (let ((line (%read-line-limited stream nil +max-json-line-bytes+)))
             (unless line
               (error 'end-of-file :stream stream))
             ;; The worker encodes what a client asked it to build, and the
             ;; parse below recurses per level; an exhausted stack here is the
             ;; parent's.  The line was read whole, so the stream is still in
             ;; step and the worker keeps serving: an ordinary error answer.
             (when (json-too-deep-p line)
               (error 'worker-rpc-error
                      :code -32603
                      :message (format nil "The worker's answer nests more than ~D levels ~
deep, too deep for this server to read; ask for a shallower result (a lower ~
preview_max_depth or max_depth)."
                                       +max-json-nesting+)))
             (let ((json (decode-json-text line :preserve-json-types preserve-json-types)))
               (unless (hash-table-p json)
                 (error "Invalid JSON-RPC response: not an object"))
               ;; Verify ID matches
               (let ((resp-id (gethash "id" json)))
                 (unless (eql resp-id id)
                   (error "JSON-RPC response ID mismatch: expected ~A, got ~A"
                          id resp-id)))
               ;; Check for error — signal typed condition for worker errors
               (let ((err (gethash "error" json)))
                 (when err
                   (error 'worker-rpc-error
                          :code (gethash "code" err)
                          :message (gethash "message" err)
                          :leaked-threads (gethash "leaked_threads" json))))
               ;; Return the result, and alongside it the count of threads the
               ;; worker says a deadline could not stop.  The worker retires
               ;; itself before serving another request when it is carrying
               ;; one, so this exists to make the condition visible in
               ;; pool-status during the window before that happens.
               (values (gethash "result" json)
                       (gethash "leaked_threads" json))))))
    (if timeout
        (sb-ext:with-timeout timeout
          (do-read))
        (do-read))))

;;; ---------------------------------------------------------------------------
;;; Public API — spawn
;;; ---------------------------------------------------------------------------

(defconstant +stderr-tail-lines+ 20
  "How many of a worker's last stderr lines the parent keeps.")

(defconstant +stderr-tail-line-chars+ 240
  "Longest a kept stderr line is; a longer one is cut and ends in \"...\".")

(defun %runtime-backtrace-frame-p (line)
  "True when LINE is a frame of the backtrace SBCL's runtime prints when it dies
(\"  54: fp=0x7492fe5528b0 pc=0xb800baa819 ASDF/PLAN::TRAVERSE-ACTION\").  There
are about a hundred of them, after the line that says why it died, so kept
they would push that line out of the tail."
  (let* ((text (string-left-trim '(#\Space #\Tab) line))
         (colon (position-if-not #'digit-char-p text)))
    (and colon
         (plusp colon)
         (uiop:string-prefix-p ": fp=0x" (subseq text colon))
         t)))

(defun %note-stderr-line (worker line &optional withhold)
  "Keep LINE, a line WORKER wrote to stderr, as one of its last +STDERR-TAIL-LINES+.

The line is cleaned of terminal controls and cut to +STDERR-TAIL-LINE-CHARS+.
Blank lines and the runtime's backtrace frames (%RUNTIME-BACKTRACE-FRAME-P) are
not kept.  A line containing the non-empty string WITHHOLD -- the worker's
secret -- is not kept either: the tail goes into messages that reach clients.
The worker's stderr lock is held for the push alone."
  (let ((clean (string-trim '(#\Space #\Tab #\Return) (sanitize-for-json line))))
    (unless (or (zerop (length clean))
                (%runtime-backtrace-frame-p clean)
                (and withhold (plusp (length withhold))
                     (or (search withhold line) (search withhold clean))))
      (let ((kept (if (> (length clean) +stderr-tail-line-chars+)
                      (concatenate 'string
                                   (subseq clean 0 (- +stderr-tail-line-chars+ 3))
                                   "...")
                      clean)))
        (bt:with-lock-held ((worker-stderr-tail-lock worker))
          (setf (worker-stderr-tail worker)
                (last (append (worker-stderr-tail worker) (list kept))
                      +stderr-tail-lines+)))))))

(defun worker-output-tail (worker)
  "The last lines WORKER wrote to stderr, oldest first, joined by \" | \", or NIL
when none were kept.  A snapshot: it takes only the lock that guards the lines,
for a copy, so it neither waits for the drain thread nor fails when the process
has died and the drain is still reading what it left."
  (let ((lines (bt:with-lock-held ((worker-stderr-tail-lock worker))
                 (copy-list (worker-stderr-tail worker)))))
    (when lines
      (format nil "~{~A~^ | ~}" lines))))

(defun %start-stderr-drain (worker &key withhold)
  "Start a daemon thread that reads the worker's stderr line by line
and forwards each line to the parent's *log-stream*.
Without this, the child's log output accumulates in an unread OS pipe
buffer.  Once that buffer fills (typically 64 KB on Linux), the child
blocks on every write to stderr, causing worker RPC calls to hang.
The last lines are also kept on the worker (%NOTE-STDERR-LINE, WITHHOLD being
the text no kept line may contain), to explain its death if it dies.
Stores the thread in the worker's stderr-thread slot so kill-worker
can clean it up."
  (let ((process (worker-process-info worker)) (wid (worker-id worker)))
    (when process
      (let ((err (sb-ext:process-error process)))
        (when err
          (setf (worker-stderr-thread worker)
                  (bordeaux-threads:make-thread
                   (lambda ()
                     (unwind-protect
                         (ignore-errors
                          (loop for line = (read-line err nil nil)
                                while line
                                do (ignore-errors
                                    (%note-stderr-line worker line withhold))
                                   (ignore-errors
                                    (bt:with-lock-held (*log-lock*)
                                      (write-string line *log-stream*)
                                      (terpri *log-stream*))
                                    (finish-output *log-stream*))))
                       (ignore-errors (close err))))
                   :name (format nil "worker-stderr-~A" wid))))))))

(defun %generate-worker-secret ()
  "Generate a random shared secret for worker TCP authentication."
  (generate-random-hex-string 32))

(defparameter *spawn-failure-stderr-timeout* 2
  "Seconds to wait while draining a failed worker's stderr before
giving up.  The child is typically already dead (it closed stdout),
so EOF arrives quickly; this bound only matters when the child is
still alive but stuck pre-handshake.")

(defparameter *spawn-failure-stderr-max-chars* 4096
  "Cap on captured stderr bytes included in spawn-failure messages.
Prevents a chatty child from blowing up log lines.")

(defun %drain-stderr-for-failure (process)
  "Read whatever the child has written to stderr without blocking
indefinitely.  Returns a string (possibly empty).  Used only on
the spawn-failure path; the normal-success path starts a long-running
drain thread instead via %START-STDERR-DRAIN.

Bounded by *SPAWN-FAILURE-STDERR-TIMEOUT* (wall clock) and
*SPAWN-FAILURE-STDERR-MAX-CHARS* (output size)."
  (let ((err (and process (ignore-errors (sb-ext:process-error process)))))
    (unless (and err (open-stream-p err))
      (return-from %drain-stderr-for-failure ""))
    (let ((buf (make-array 1024 :element-type 'character
                                :adjustable t :fill-pointer 0)))
      (handler-case
          (sb-ext:with-timeout *spawn-failure-stderr-timeout*
            (loop for ch = (read-char err nil nil)
                  while ch
                  do (vector-push-extend ch buf)
                  when (>= (length buf) *spawn-failure-stderr-max-chars*)
                  do (return)))
        (sb-ext:timeout () nil)
        (error () nil))
      (coerce buf 'simple-string))))

(defun %trim-stderr-for-message (raw)
  "Trim and shorten a stderr capture for inclusion in an error message.
Strips trailing whitespace and truncates with an ellipsis if the
content was capped at *SPAWN-FAILURE-STDERR-MAX-CHARS*."
  (let ((trimmed (string-right-trim '(#\Newline #\Return #\Space #\Tab) raw))
        (truncated-p (>= (length raw) *spawn-failure-stderr-max-chars*)))
    (if truncated-p
        (concatenate 'string trimmed " [...truncated]")
        trimmed)))

(defun spawn-worker ()
  "Launch a worker child process and return a WORKER struct.
The worker is launched via Roswell, reads its JSON handshake to
discover tcp_port/swank_port/pid, connects to its TCP port,
authenticates with a shared secret, and returns the worker in
:standby state.

Signals WORKER-SPAWN-FAILED if the process cannot be started,
the handshake fails, or authentication is rejected.  On failure
the child's stderr is drained (bounded) and appended to the error
message so callers can see what actually went wrong in the child."
  (let ((id (%next-worker-id))
        (secret (%generate-worker-secret))
        (process nil)
        (socket nil))
    (handler-case
        (progn
          (log-event :info "worker.spawning" "id" id)
          (setf process (%launch-worker-process secret id))
          (multiple-value-bind (tcp-port swank-port pid)
              (%read-handshake process *worker-startup-timeout*)
            (log-event :info "worker.handshake.received"
                       "id" id
                       "tcp_port" tcp-port
                       "swank_port" (or swank-port "none")
                       "pid" pid)
            ;; Close stdout pipe - no longer needed after handshake.
            ;; Frees up an FD that would otherwise be held open for
            ;; the entire worker lifetime.
            (ignore-errors
              (close (sb-ext:process-output process)))
            (setf socket (%connect-to-worker "127.0.0.1" tcp-port))
            ;; Authenticate with shared secret
            (let ((auth-stream (usocket:socket-stream socket)))
              (%send-json-rpc auth-stream 0 "worker/authenticate"
                              (let ((ht (make-hash-table :test 'equal)))
                                (setf (gethash "secret" ht) secret)
                                ht))
              (let ((auth-resp (%read-json-rpc-response auth-stream 0 10)))
                (unless (and (hash-table-p auth-resp)
                             (gethash "authenticated" auth-resp))
                  (error 'worker-spawn-failed
                         :message "Worker authentication failed"))))
            (let ((worker (make-worker
                           :id id
                           :state :standby
                           :process-info process
                           :stream (usocket:socket-stream socket)
                           :socket socket
                           :tcp-port tcp-port
                           :swank-port swank-port
                           :pid pid)))
              (%start-stderr-drain worker :withhold secret)
              (log-event :info "worker.spawned"
                         "id" id
                         "tcp_port" tcp-port
                         "pid" pid)
              worker)))
      (error (e)
        ;; Drain stderr BEFORE killing the process so we can report what
        ;; the child actually printed (e.g. SBCL backtrace from a failed
        ;; (asdf:load-system ...) eval).  Without this, callers only see
        ;; the generic "Worker closed stdout before handshake".
        (let* ((raw-stderr (%drain-stderr-for-failure process))
               (child-stderr (%trim-stderr-for-message raw-stderr))
               ;; Use the raw message (not princ-to-string) when E is
               ;; already a worker-spawn-failed so we don't double-prefix
               ;; "Failed to spawn worker: " when re-signaling below.
               (base-message (if (typep e 'worker-spawn-failed)
                                 (worker-spawn-failed-message e)
                                 (princ-to-string e))))
          (when socket
            (ignore-errors (usocket:socket-close socket)))
          (when process
            (ignore-errors
              (when (sb-ext:process-alive-p process)
                (sb-ext:process-kill process 15)
                (sleep 0.5)
                (when (sb-ext:process-alive-p process)
                  (sb-ext:process-kill process 9)))
              (sb-ext:process-close process)))
          (apply #'log-event :warn "worker.spawn.failed"
                 "id" id
                 "error" base-message
                 (when (plusp (length child-stderr))
                   (list "child_stderr" child-stderr)))
          (let ((enriched (if (plusp (length child-stderr))
                              (format nil "~A; child stderr: ~A"
                                      base-message child-stderr)
                              base-message)))
            (error 'worker-spawn-failed :message enriched)))))))

;;; ---------------------------------------------------------------------------
;;; Public API — RPC
;;; ---------------------------------------------------------------------------

(defun %termination-cause-of-reason (reason)
  "Return the termination cause a transport failure REASON stands for:
:RETIRED for a deliberate retirement, :TIMEOUT for an abandoned deadline, and
:CRASHED for anything else."
  (cond ((equal reason *retired-leaked-thread-reason*) :retired)
        ((equal reason "timeout") :timeout)
        (t :crashed)))

(defun record-worker-termination (worker cause &key reason (owed nil owed-p))
  "Record in the reset ledger (src/reset-events.lisp) that WORKER ended for
CAUSE, with its session and exit details, and return the event.  The first
record for a worker is the one kept, so a caller that decides a worker's end
records it before signalling the process.

OWED defaults to whether WORKER is still bound to a session: only a bound
worker held a session's state, and only its end is owed to anyone."
  (record-termination worker cause
                      :worker-id (worker-id worker)
                      :session-id (worker-session-id worker)
                      :owed (if owed-p owed (eq :bound (worker-state worker)))
                      :reason reason
                      :exit-status (worker-last-exit-status worker)
                      :exit-code (worker-last-exit-code worker)
                      :output-tail (worker-output-tail worker)))

(defconstant +eof-exit-wait-seconds+ 1
  "How long %MARK-WORKER-CRASHED waits, on an EOF, for the worker's process to
be seen to have exited.  A process that has closed its connection exits within
milliseconds; the bound is for one that closed it and went on running.")

(defconstant +stderr-drain-join-seconds+ 1
  "How long %MARK-WORKER-CRASHED waits for the stderr drain of a process that
has exited, to read what the process left in the pipe.")

(defun %await-process-exit (process seconds)
  "Wait up to SECONDS for PROCESS to stop running.  Return true once it has;
it has then been reaped as well, because each look goes through
SB-EXT:PROCESS-ALIVE-P, whose status update collects a child that exited.
Return NIL when it is still running, or stopped, at the deadline, or when its
status cannot be read.

Bounded where SB-EXT:PROCESS-WAIT is not: the reaper waits here after its
signals, and a child that outlived them must not hold the thread, which
SHUTDOWN-POOL waits for."
  (loop with deadline = (+ (get-internal-real-time)
                           (round (* seconds internal-time-units-per-second)))
        do (multiple-value-bind (alive failure)
               (ignore-errors (sb-ext:process-alive-p process))
             (cond (failure (return nil))
                   ((not alive) (return t))))
           (when (>= (get-internal-real-time) deadline)
             (return nil))
           (sleep 0.05)))

(defun %reap-worker-process (worker process reason exit-status exit-code)
  "Signal PROCESS, observe its terminal status within the deadline, and close its handle."
  (let ((wid (worker-id worker)))
    (unwind-protect
         (progn
           (ignore-errors
             (when (sb-ext:process-alive-p process)
               (sb-ext:process-kill process 15)
               (unless (%await-process-exit process 2)
                 (log-event :warn "worker.reaper.sigkill" "id" wid)
                 (sb-ext:process-kill process 9))))
           (%await-process-exit process 2)
           ;; The pool and proxy may already have copied the EOF-time snapshot.
           ;; Only the log carries the terminal observation.
           (let ((status (ignore-errors (sb-ext:process-status process))))
             (if (member status '(:exited :signaled))
                 (log-event :info "worker.reaped"
                            "id" wid "pid" (worker-pid worker) "reason" reason
                            "observed_exit_status" exit-status "observed_exit_code" exit-code
                            "final_exit_status" (string-downcase (symbol-name status))
                            "final_exit_code" (sb-ext:process-exit-code process))
                 (log-event :warn "worker.reaper.still-running"
                            "id" wid "pid" (worker-pid worker)))))
      (ignore-errors (sb-ext:process-close process)))))

(defun %mark-worker-crashed (worker reason)
  "Mark WORKER as crashed, record its end in the reset ledger unless it was
already decided, close its stream to prevent further use, and log the event.
Process reaping (waitpid) is deferred to a background thread to
avoid blocking the caller, which typically holds stream-lock.
Returns nothing."
  ;; The reset ledger copies the status, even when process information is
  ;; unavailable. Record both status and reason before publishing the death.
  (let ((process (worker-process-info worker))
        (exit-status nil)
        (exit-code nil))
    ;; An EOF can be seen before the process is: a dying process's descriptors
    ;; are closed before it can be waited for.  Wait for the exit, at most
    ;; +EOF-EXIT-WAIT-SECONDS+, so that its status is read (not "running"), and
    ;; the lines it wrote last are in the pipe for the drain to read.  The
    ;; caller holds this worker's stream lock, and nothing else.  The other
    ;; reasons describe a worker that is still alive and abandoned: no wait.
    (when (and process (equal reason "eof"))
      (%await-process-exit process +eof-exit-wait-seconds+))
    (when process
      (ignore-errors
        (let ((status (sb-ext:process-status process)))
          (setf exit-status (string-downcase (symbol-name status)))
          (when (member status '(:exited :signaled))
            (setf exit-code (sb-ext:process-exit-code process))))))
    (setf (worker-last-exit-status worker) (or exit-status "unknown")
          (worker-last-exit-code worker) (or exit-code "unknown")))
  (setf (worker-last-crash-reason worker) reason
        ;; Recorded as a fact about this worker rather than left to be
        ;; re-derived from the reason later: the reason is copied onto a
        ;; replacement worker, and a question asked of the string would
        ;; then be answered about a death that was not this worker's.
        (worker-retirement-recorded worker) (equal
                                             *retired-leaked-thread-reason*
                                             reason))
  ;; The reset this death owes is recorded before the state that tells
  ;; anyone there was a death, so no reader can see :CRASHED and find no
  ;; event.  Recording is a no-op when the worker's end was already decided:
  ;; a worker stopped to cancel a request, by pool-kill-worker, or with its
  ;; session, meets its EOF here, and that EOF is not a crash.
  (record-worker-termination worker (%termination-cause-of-reason reason)
                             :reason reason)
  ;; The state is the flag that publishes all of the above, and the threads
  ;; that read it hold a different lock than this one -- so the ordering has
  ;; to be asked for.  Without it a pool thread can see :CRASHED while still
  ;; seeing what it replaced, and count a retirement against the session's
  ;; breaker.  WORKER-RETIRED-P pays the reader's half.
  (sb-thread:barrier (:write))
  ;; A worker the pool already let go -- released, or killed -- stays so.
  ;; Marking it :CRASHED would make it read as a death the pool has yet to
  ;; handle, and the request that met the EOF as having met a crash.
  (unless (member (worker-state worker) '(:released :dead))
    (setf (worker-state worker) :crashed))
  ;; Close the stream/socket to prevent stale-response corruption.
  ;; The next RPC attempt will see :crashed state before trying I/O.
  (ignore-errors
    (when (worker-socket worker)
      (usocket:socket-close (worker-socket worker))
      (setf (worker-socket worker) nil
            (worker-stream worker) nil)))
  ;; Wait for the stderr drain thread to finish forwarding remaining
  ;; log output (including worker.fatal crash messages).  When the worker
  ;; process is dead its pipe's write end is closed, so read-line returns
  ;; NIL and the thread exits on its own; the timeout is there in case
  ;; something goes wrong.
  ;;
  ;; Only worth waiting for when the process is actually gone.  Not every
  ;; caller here has lost one: "timeout" and "stream-error" abandon a worker
  ;; that is still running, its pipe still open and its drain thread still
  ;; blocked on read-line, so the wait would run its full second -- with
  ;; WORKER-STREAM-LOCK held, which is what KILL-WORKER and a cancellation
  ;; have to take.
  (let ((th (worker-stderr-thread worker)))
    (when (and th (bt:thread-alive-p th))
      (let ((process (worker-process-info worker)))
        (when (and process
                   (not (ignore-errors (sb-ext:process-alive-p process))))
          (ignore-errors (sb-thread:join-thread th :timeout +stderr-drain-join-seconds+
                                                    :default nil))))
      (when (bt:thread-alive-p th)
        (ignore-errors (bt:destroy-thread th)))
      (setf (worker-stderr-thread worker) nil)))
  ;; Whatever the drain read after the death was recorded completes the
  ;; record: the runtime says why it died in its last lines, which are the
  ;; ones the drain may still have been reading.
  (amend-termination-output worker (worker-output-tail worker))
  ;; Read again for the log line below.  The worker's own record was
  ;; written above, before the death was published, because a reader can be
  ;; copying it the moment it is.
  (let ((process (worker-process-info worker))
        (exit-code (worker-last-exit-code worker))
        (exit-status (worker-last-exit-status worker)))
    (when (and process (null (worker-reaper-thread worker)))
      ;; WORKER-RPC holds the stream lock. Publish the owner before KILL-WORKER
      ;; can take that lock, and register before the thread can remove itself.
      (bt:with-lock-held (*reaper-threads-lock*)
        (let ((thread (bt:make-thread
                       (lambda ()
                         (unwind-protect
                              (%reap-worker-process worker process reason exit-status exit-code)
                           (bt:with-lock-held (*reaper-threads-lock*)
                             (setf *reaper-threads*
                                   (remove (bt:current-thread) *reaper-threads*)))))
                       :name (format nil "reap-worker-~A" (worker-id worker)))))
          (setf (worker-reaper-thread worker) thread)
          (push thread *reaper-threads*))))
    (log-event :warn "worker.crashed"
               "id" (worker-id worker)
               "pid" (worker-pid worker)
               "exit_status" (or exit-status "unknown")
               "exit_code" (or exit-code "unknown")
               "reason" reason)))

(defun %reported-a-leak-p (worker)
  "True when WORKER's last answer said it was still carrying a leaked thread.

A worker retires on the request *after* the one that leaked, so by the time it
exits the parent has already been told: the count rides on every response,
including the one that reported the deadline.  That makes it a witness the
worker cannot produce by accident."
  ;; Behind the same read barrier as the other two slots this publication
  ;; writes: it is written under the worker's stream lock and read under the
  ;; pool's.  A stale read here fails safe -- zero reads as "crash" -- but
  ;; the three are written together and should be read the same way.
  (sb-thread:barrier (:read))
  (let ((count (worker-leaked-threads worker)))
    (and (integerp count) (plusp count))))

(defun %retired-for-leaked-thread-p (worker)
  "True when WORKER's death was a deliberate retirement, not a crash.

Two witnesses have to agree, because neither is sound alone.

The exit code describes the death itself, and it is the one that can say a
death was *not* a retirement: a worker can report a leak, have the thread
finish, and then genuinely crash, and the count alone reads that as a
retirement -- hiding a real crash from the callers that draw conclusions from
one.  But WORKER/EVAL runs whatever the user asks, so any exit code is
reachable from a REPL: (SB-EXT:EXIT :CODE 70) in an otherwise healthy worker
would otherwise be reported to that user as an earlier timeout leaving a
thread behind, and excused from the circuit breaker.

The count is what the exit code cannot be: evidence that this worker was in
the condition the exit code claims.  It is not proof -- it comes from the
previous answer, so a worker that reported a leak, had the thread finish, and
was then told by its user to exit with this very code would still be read as
retiring.  What it rules out is the accident: an exit 70 from a worker that
never reported carrying anything.

Where the two cannot both be had the answer is \"crash\", which is the
direction that loses least: a retirement misfiled as a crash costs a breaker
tick and an init attribution, exactly as it did before any of this existed,
where a crash misfiled as a retirement suppresses both for something that
really was one.

The status is not terminal the instant the parent reads EOF: SBCL updates the
process struct from its SIGCHLD handler, which has not run yet.  Measured, it
settles within a few tens of milliseconds, so this waits briefly for it rather
than falling back to the count on essentially every real retirement."
  ;; Check the reported leak first to avoid waiting under the stream lock,
  ;; which KILL-WORKER and cancellation also need.
  (unless (%reported-a-leak-p worker)
    (return-from %retired-for-leaked-thread-p nil))
  (let ((process (worker-process-info worker)))
    (flet ((terminal-status ()
             (loop repeat 40
                   for status = (ignore-errors (sb-ext:process-status process))
                   when (member status '(:exited :signaled))
                     return status
                   do (sleep 0.01))))
      (let ((status (and process (terminal-status))))
        (cond
          ;; Known: the code answers, whichever way it answers -- but only a
          ;; worker that had said it was carrying one can retire for it.
          ((eq status :exited)
           (and (eql +leaked-thread-exit-code+
                     (ignore-errors (sb-ext:process-exit-code process)))
                (%reported-a-leak-p worker)))
          ;; Killed by a signal, so not a retirement -- a retiring worker
          ;; exits under its own power.
          ((eq status :signaled) nil)
          ;; With no terminal status, count this as a crash. A report can be
          ;; stale if the leaked thread exited before the worker crashed.
          (t nil))))))

(defun worker-retired-p (worker)
  "True when WORKER's own death was recorded as a deliberate retirement.

Reads the slot behind a read barrier, which is the half the reader owes.

The writers publish this under WORKER-STREAM-LOCK, or under the pool's own
lock; the readers that matter are on the other side of a different one --
GET-OR-ASSIGN-WORKER asks it about a worker it found :CRASHED while holding
*POOL-LOCK*, and an RPC blocked behind the stream lock asks what killed the
worker it was holding.  Two threads that never take the same lock have no
ordering between them from the locks alone, and on a weakly ordered machine
-- SBCL runs on several -- a reader can see the :CRASHED that publishes this
answer without yet seeing the answer.  It would then count a deliberate
retirement against the session's circuit breaker, which is the failure this
whole exclusion exists to prevent.

Taking *POOL-LOCK* to close that is not available: the stream lock is held
across the write, and the pool takes its own lock before the stream lock."
  (sb-thread:barrier (:read))
  (worker-retirement-recorded worker))

(defun exit-code-says-retired-p (worker)
  "True when WORKER's recorded exit code and leak count both say it retired.

For the path where nothing has classified the death yet: the pool's health
monitor can reach a dead worker before any RPC has seen the EOF, and there the
exit code it records on its way past is the only witness there is.

Read only by a caller that is looking at a worker's own death, and never as a
standing property of the worker: an exit code is only a fact once the
process has exited."
  (and (eql +leaked-thread-exit-code+ (worker-last-exit-code worker))
       (%reported-a-leak-p worker)))

(defparameter *stream-wait-slice* 0.1d0
  "Seconds a request waiting for a worker's stream waits between looks at
whether it should still wait (%CALL-WITH-STREAM-HELD).")

(defun %call-with-stream-held (worker thunk &key timeout while-waiting)
  "Call THUNK with WORKER's stream lock held, and return its values.

With neither TIMEOUT nor WHILE-WAITING, waits for the lock as long as it
takes.  Otherwise the wait is bounded: after TIMEOUT seconds without the
lock, RPC-NOT-SENT is signalled with reason :BUSY; and WHILE-WAITING, a
function of no arguments, is asked every *STREAM-WAIT-SLICE* seconds -- it
returns :WAIT to go on waiting, or a keyword saying why not, which is
signalled as RPC-NOT-SENT's reason.  Nothing has been sent in either case.

A request waits here while another request of its session runs on the same
worker, which can take as long as that request's own deadline allows."
  (let ((lock (worker-stream-lock worker)))
    (if (not (or timeout while-waiting))
        (bt:with-lock-held (lock) (funcall thunk))
        (let ((deadline (and timeout
                             (+ (get-internal-real-time)
                                (round (* timeout internal-time-units-per-second))))))
          (loop
            (let ((held nil))
              (unwind-protect
                   (progn
                     (setf held (sb-thread:grab-mutex lock :timeout *stream-wait-slice*))
                     (when held
                       (return (funcall thunk))))
                (when held (sb-thread:release-mutex lock))))
            (when while-waiting
              (let ((verdict (funcall while-waiting)))
                (unless (eq :wait verdict)
                  (error 'rpc-not-sent :worker worker :reason verdict))))
            (when (and deadline (>= (get-internal-real-time) deadline))
              (error 'rpc-not-sent :worker worker :reason :busy)))))))

(defun worker-rpc (worker method params &key timeout preserve-json-types
                                             before-send after-receive
                                             lock-timeout while-waiting)
  "Send a JSON-RPC request to WORKER and return the result hash-table.
TIMEOUT, when non-NIL, is the maximum seconds to wait for a response.
PRESERVE-JSON-TYPES keeps false and null apart in the result (see
%READ-JSON-RPC-RESPONSE); a caller relaying the result to a client needs
that, and one reading it with Lisp truth tests must not ask for it.

BEFORE-SEND, when given, is called with the stream held, just before the
request is sent: it returns :SEND to let it go, or a keyword saying why not,
and RPC-NOT-SENT is signalled with that keyword -- the worker untouched.
AFTER-RECEIVE, when given, is called with the stream still held once the
worker's answer has been read, a JSON-RPC error answer included: it returns
:PUBLISH to deliver the answer, or anything else to withhold it, and then
RPC-ANSWER-WITHDRAWN is signalled instead of either the result or the error.
Between the two the worker is running this request and nothing else.

TIMEOUT bounds sending the request and reading its answer together: a
worker that stops reading holds a write as surely as one that stops
answering holds a read.  Waiting for the worker's stream -- held by another
request -- is not part of it, and is bounded only when asked:
LOCK-TIMEOUT, in seconds, and WHILE-WAITING, asked while waiting whether to
go on (%CALL-WITH-STREAM-HELD); either refuses with RPC-NOT-SENT, the worker
untouched.  Without them the wait is as long as the stream is held.

Signals WORKER-CRASHED if the worker process has died (EOF on stream),
timed out (sb-ext:timeout), encountered a stream/socket error, or if
the stream is already NIL (e.g. marked crashed by a concurrent thread).
Also signals WORKER-CRASHED for protocol errors (JSON parse failure,
response ID mismatch) which indicate the stream is desynchronized.

Signals WORKER-RPC-ERROR for legitimate JSON-RPC error responses from
the worker handler (e.g. \"symbol not found\").  These are re-signaled
without marking the worker as crashed."
  (%call-with-stream-held
   worker
   (lambda ()
    (unless (worker-stream worker)
      ;; The init monitor can still poll this worker after the pool sets it
      ;; to :DEAD. Preserve its retirement status so the monitor can tell
      ;; whether a crash warrants disabling initialization. The reset ledger
      ;; records other end causes such as cancellation or release.
      (error 'worker-crashed
             :worker worker
             :reason (cond ((worker-retired-p worker)
                            *retired-leaked-thread-reason*)
                           ((worker-last-crash-reason worker))
                           (t "already-dead"))))
    ;; The last moment the request can be withheld: nothing has been sent,
    ;; and with the stream held nothing else can be running on the worker.
    ;; A refusal touches neither the stream nor the worker's state.
    (when before-send
      (let ((verdict (funcall before-send)))
        (unless (eq :send verdict)
          (error 'rpc-not-sent :worker worker :reason verdict))))
    (let* ((id (incf (worker-request-counter worker)))
           ;; An error the worker returned: an answer, published below like
           ;; a result, and only then re-signalled.
           (answered-error nil)
           (result
             (handler-case
                 (flet ((exchange ()
                          (%send-json-rpc (worker-stream worker) id method params)
                          (%read-json-rpc-response (worker-stream worker) id nil
                                                   :preserve-json-types
                                                   preserve-json-types)))
                   (multiple-value-bind (result leaked)
                       (if timeout
                           (sb-ext:with-timeout timeout (exchange))
                           (exchange))
                     ;; Recorded for pool-status.  Nothing here acts on it: the
                     ;; worker retires itself rather than waiting to be told,
                     ;; since only it can see whether the thread is still
                     ;; running now.
                     (setf (worker-leaked-threads worker)
                           (if (integerp leaked) leaked 0))
                     result))
               (end-of-file ()
                 ;; A worker that retired for carrying a leaked thread exits
                 ;; without answering, which arrives here as EOF like any
                 ;; other death.  The count it reported on its last answer is
                 ;; what tells the two apart, and the distinction matters:
                 ;; %MONITOR-INIT treats a crash by the runtime-init owner as
                 ;; init-attributable and disables initialization for every
                 ;; later worker.  A deliberate retirement is not an init
                 ;; failure.
                 (let ((reason (if (%retired-for-leaked-thread-p worker)
                                   *retired-leaked-thread-reason*
                                   "eof")))
                   (%mark-worker-crashed worker reason)
                   (error 'worker-crashed :worker worker :reason reason)))
               (sb-ext:timeout ()
                 (%mark-worker-crashed worker "timeout")
                 (error 'worker-crashed :worker worker :reason "timeout"))
               (stream-error ()
                 (%mark-worker-crashed worker "stream-error")
                 (error 'worker-crashed :worker worker :reason "stream-error"))
               (worker-rpc-error (e)
                 ;; Legitimate worker-side error (e.g. "symbol not found").
                 ;; Not a crash -- but record the count first: a handler can
                 ;; leak its deadline's thread and then return an error, and
                 ;; updating only on success leaves the parent reporting
                 ;; whatever it last saw, stale in both directions.
                 (let ((leaked (worker-rpc-error-leaked-threads e)))
                   (setf (worker-leaked-threads worker)
                         (if (integerp leaked) leaked 0)))
                 (setf answered-error e)
                 nil)
               (error (e)
                 ;; Protocol error (parse failure, ID mismatch, etc.).
                 ;; Mark worker as crashed since the stream is desynchronized.
                 (%mark-worker-crashed worker
                                       (format nil "protocol-error: ~A" e))
                 (error 'worker-crashed :worker worker
                        :reason (format nil "protocol-error: ~A" e))))))
      ;; The worker answered.  Whether that answer is published is the
      ;; caller's to decide, with the stream still held, and outside the
      ;; HANDLER-CASE above, which would take a refusal for a protocol
      ;; error: a cancellation can have stopped this worker between the read
      ;; and here, and then neither the answer nor the cancellation may be
      ;; reported as having happened alone.
      (when (and after-receive (not (eq :publish (funcall after-receive))))
        (error 'rpc-answer-withdrawn :worker worker))
      (when answered-error (error answered-error))
      result))
   :timeout lock-timeout
   :while-waiting while-waiting))

;;; ---------------------------------------------------------------------------
;;; Public API — kill
;;; ---------------------------------------------------------------------------

(defun signal-worker-terminate (worker)
  "Send SIGTERM to the worker's OS process to break its TCP pipe.
Used by cancel-request before kill-worker: SIGTERM causes the
blocked read in worker-rpc to fail with stream-error, releasing
stream-lock so kill-worker can acquire it without deadlocking.
Returns T if signal was sent, NIL if process was already dead."
  (let ((process (worker-process-info worker)))
    (when (and process (sb-ext:process-alive-p process))
      (ignore-errors (sb-ext:process-kill process 15))
      t)))

(defun kill-worker (worker)
  "Terminate the worker process and clean up resources.
Closes the TCP socket under stream-lock for mutual exclusion with
concurrent worker-rpc calls.  Sends SIGTERM first, waits up to
2 seconds, then SIGKILL if still alive.  Sets state to :dead.

Also destroys the stderr drain thread to prevent leaked file
descriptors from blocking subsequent subprocess launches.

Robust against already-dead processes."
  (let ((process (worker-process-info worker))
        (reaper nil))
    (log-event :info "worker.killing"
               "id" (worker-id worker)
               "pid" (worker-pid worker))
    ;; Close TCP socket under stream-lock first, so any concurrent
    ;; worker-rpc sees the closure as a stream-error rather than
    ;; racing on the file descriptor.
    (bt:with-lock-held ((worker-stream-lock worker))
      (let ((socket (worker-socket worker)))
        (when socket
          (ignore-errors (usocket:socket-close socket))
          (setf (worker-socket worker) nil
                (worker-stream worker) nil)))
      ;; A kill resets the session's Lisp state exactly as a crash does.
      ;; Every caller that decides to kill a bound worker records why first
      ;; -- a cancellation, pool-kill-worker, a release, a shutdown -- so this
      ;; record is a no-op for them; it is here so that a bound worker ended
      ;; by any other path still owes its session a reset rather than none.
      ;; Written before the state, as %MARK-WORKER-CRASHED does.
      (record-worker-termination worker :stopped)
      (sb-thread:barrier (:write))
      (setf reaper (worker-reaper-thread worker)
            (worker-state worker) :dead))
    ;; A single-worker kill waits for the owner outside the stream lock.
    ;; Pool shutdown joins its reapers together after ending all workers.
    (when (and reaper (not *defer-reaper-joins*))
      (sb-thread:join-thread reaper :timeout 5 :default nil))
    (when (and process (null reaper))
      (handler-case
          (when (sb-ext:process-alive-p process)
            ;; SIGTERM
            (sb-ext:process-kill process 15)
            ;; Wait up to 2 seconds
            (loop repeat 20
                  while (sb-ext:process-alive-p process)
                  do (sleep 0.1))
            ;; SIGKILL if still alive
            (when (sb-ext:process-alive-p process)
              (log-event :warn "worker.sigkill"
                         "id" (worker-id worker)
                         "pid" (worker-pid worker))
              (sb-ext:process-kill process 9)
              (sleep 0.2)))
        (error (e)
          (log-event :warn "worker.kill.error"
                     "id" (worker-id worker)
                     "error" (princ-to-string e))))
      ;; Wait for stderr drain thread to finish forwarding remaining
      ;; log output before destroying it.  After SIGTERM/SIGKILL the
      ;; worker's pipe write-end is closed, so read-line returns NIL
      ;; and the thread exits naturally within the timeout.
      (let ((th (worker-stderr-thread worker)))
        (when (and th (bt:thread-alive-p th))
          ;; Waited for only once the process is actually gone, as in
          ;; %MARK-WORKER-CRASHED: the drain thread ends when the pipe's
          ;; write end closes, so with the process still up there is nothing
          ;; to wait for.  %REPLENISH-STANDBYS calls this under *POOL-LOCK*,
          ;; which every session's next request goes through.
          (when (or (null process)
                    (not (ignore-errors (sb-ext:process-alive-p process))))
            (ignore-errors (sb-thread:join-thread th :timeout 1 :default nil)))
          (when (bt:thread-alive-p th)
            (ignore-errors (bt:destroy-thread th)))
          (setf (worker-stderr-thread worker) nil)))
      (ignore-errors (sb-ext:process-close process)))
    (log-event :info "worker.killed"
               "id" (worker-id worker)
               "pid" (worker-pid worker))
    worker))
