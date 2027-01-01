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
  (:import-from #:cl-mcp/src/utils/paths #:worker-asd-directory)
  (:import-from #:cl-mcp/src/log #:log-event #:*log-stream* #:*log-lock*)
  (:import-from #:usocket)
  (:import-from #:yason)
  (:import-from #:cl-ppcre #:scan #:regex-replace-all)
  (:import-from #:cl-mcp/src/utils/random #:generate-random-hex-string)
  (:import-from #:cl-mcp/src/utils/nesting #:json-too-deep-p #:+max-json-nesting+)
  (:import-from #:cl-mcp/src/wire/framing
                #:%read-line-limited #:+max-json-line-bytes+ #:line-too-long)
  (:import-from #:cl-mcp/src/utils/sanitize #:decode-json-text #:encode-json-line)
  (:import-from #:cl-mcp/src/utils/deadline
                #:*retired-leaked-thread-reason*
                #:+leaked-thread-exit-code+)
  (:import-from #:cl-mcp/src/reset-events
                #:record-termination #:termination-cause #:amend-pending-crash-diagnostic)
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
           #:worker-source-directories
           #:worker-init-state #:worker-init-error
           #:worker-id
           #:worker-leaked-threads
           #:worker-idle-since
           #:worker-stream-lock
           #:record-worker-termination
           #:worker-process-info
           #:kill-worker
           #:worker-crashed
           #:worker-crashed-reason
           #:worker-crash-stderr
           #:take-monitor-stderr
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
  (:documentation "Signalled by WORKER-RPC when a request is withheld before
writing, including when its encoded line is too large. The worker is untouched."))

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
QUEUE-LOCK protects STREAM-QUEUE, the FIFO list of RPC tickets for this worker.
Only the first ticket may acquire STREAM-LOCK. Release QUEUE-LOCK before
waiting for the stream or running the RPC.
The pool lock protects INIT-STATE and INIT-ERROR. INIT-STATE is NIL until the
per-worker hook starts, then :INITIALIZING until it reaches :RUNNING or :FAILED.
INIT-ERROR holds the failure message in :FAILED state and is NIL otherwise.
LOADED-SOURCES maps canonical system names to physical ASDF directories for
successful external loads. It is synchronized and local to this worker.
DIAGNOSTIC-LOCK protects DIAGNOSTIC, STARTUP-STDERR and STDERR-LINES.
STARTUP-STDERR holds the start of a failure until authentication succeeds.
STDERR-OWNER identifies the session whose worker produced STDERR-LINES.
DIAGNOSTIC holds the latest recognized runtime failure keyword or NIL.
IDLE-SINCE is the last assignment or RPC reply time in internal real-time
units, or NIL while an exchange is in progress. It is for diagnostics only."
  (id nil)
  (state :dead :type keyword)
  (process-info nil)
  ;; Set under the stream lock when crash cleanup takes ownership of PROCESS-INFO.
  (reaper-thread nil)
  (stream nil)
  (socket nil)
  (stream-lock (make-lock "worker-stream-lock"))
  ;; Shutdown still takes the stream lock directly.
  (queue-lock (make-lock "worker-queue-lock"))
  (stream-queue nil)
  (tcp-port nil)
  (swank-port nil)
  (pid nil)
  (session-id nil)
  ;; This process's explicit loads only. Never transfer them on replacement.
  (loaded-sources (make-hash-table :test 'equal :synchronized t) :read-only t)
  ;; Parent-side per-worker readiness, protected by the pool lock.
  (init-state nil)
  (init-error nil)
  (idle-since (get-internal-real-time))
  (request-counter 0 :type integer)
  (stderr-thread nil)
  ;; Only the classification enters the reset ledger. The tail stays on this worker.
  (startup-stderr nil)
  (stderr-lines nil)
  (stderr-owner nil)
  (diagnostic-lock (make-lock "worker-diagnostic"))
  (diagnostic nil :type (member nil :heap-exhausted :control-stack-exhausted))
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

(setf (documentation 'worker-queue-lock 'function)
      "Return the lock protecting this worker's queue of RPC tickets."
      (documentation 'worker-stream-queue 'function)
      "Return the RPC tickets in FIFO order. Hold WORKER-QUEUE-LOCK while accessing them.")

(setf (documentation 'worker-loaded-sources 'function)
      "Return the worker's synchronized map of loaded system names to external source directories.")

(setf (documentation 'worker-idle-since 'function)
      "Return the internal real time when WORKER became idle, or NIL during an RPC.")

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
    "MCP_WORKER_INIT_WAIT_SECONDS"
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

(defparameter *cl-mcp-source-directory* (asdf:system-source-directory :cl-mcp)
  "Resolve the source directory when ASDF loads this module. Looking it up during
worker launch can reload cl-mcp.asd concurrently with another launch or with
extension loading in the parent.")

(defun %bootstrap-script ()
  "Return the file loaded before workers can compile into their shared ASDF cache."
  (uiop:subpathname *cl-mcp-source-directory* "scripts/worker-bootstrap.lisp"))

(defvar *dynamic-space-warning-lock* (make-lock "worker-heap-warnings")
  "Serialize the check and insertion of invalid heap settings.")

(defvar *ignored-dynamic-space-values* (make-hash-table :test #'equal)
  "Invalid heap settings already reported, guarded by *DYNAMIC-SPACE-WARNING-LOCK*.")

(defconstant +min-dynamic-space-megabytes+ 128
  "Minimum worker heap override in megabytes, allowing room for the core and libraries.")

(defconstant +max-dynamic-space-megabytes+ (* 1024 1024)
  "Maximum worker heap override in megabytes. Platform limits may be lower.")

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
  "Return a valid worker heap override or NIL to keep the launcher's existing settings."
  (let ((value (uiop:getenv "MCP_WORKER_DYNAMIC_SPACE_SIZE")))
    (when (and value (plusp (length value)))
      (let ((megabytes (%dynamic-space-megabytes value)))
        (when (and megabytes
                   (<= +min-dynamic-space-megabytes+ megabytes +max-dynamic-space-megabytes+))
          (return-from %worker-dynamic-space-size value)))
      ;; Claim this warning once across simultaneous launches. Log outside the lock
      ;; and never echo arbitrary environment text.
      (when (with-lock-held (*dynamic-space-warning-lock*)
              (unless (gethash value *ignored-dynamic-space-values*)
                (setf (gethash value *ignored-dynamic-space-values*) t)))
        (log-event :warn "worker.dynamic-space-size.ignored"
                   "variable" "MCP_WORKER_DYNAMIC_SPACE_SIZE"
                   "reason" "Expected 128MB to 1TB in decimal without a leading zero"))
      nil)))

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
  (let ((source-dir (namestring *cl-mcp-source-directory*))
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
                              :external-format '(:utf-8 :replacement #\Replacement_Character)
                              :output :stream :error :stream :wait nil
                              :search t :environment env))
        (let ((sbcl-path (%find-sbcl-path)))
          (sb-ext:run-program sbcl-path
                              (%build-sbcl-args)
                              :external-format '(:utf-8 :replacement #\Replacement_Character)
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

(defun %encode-json-rpc-request (id method params &optional worker)
  "Prepare a single JSON-RPC request line, including the envelope, through
ENCODE-JSON-LINE: a client's \\uDFFF decodes to a lone surrogate, yason writes
it raw, and the UTF-8 write failing was taken for the worker crashing."
  (let ((req (make-hash-table :test 'equal)))
    (setf (gethash "jsonrpc" req) "2.0"
          (gethash "id" req) id
          (gethash "method" req) method)
    (when params
      (setf (gethash "params" req) params))
    (let ((json-line (encode-json-line req)))
      ;; The worker's character reader counts the escaped line, excluding LF.
      (when (> (length json-line) +max-json-line-bytes+)
        (error 'rpc-not-sent :worker worker :reason :too-large))
      json-line)))

(defun %write-request-line (stream line)
  (write-line line stream)
  (force-output stream))

(defun %prepare-request (worker id method params before-send)
  ;; Hold the stream throughout. Check the final size before BEGIN-SEND
  ;; marks this request executing, so a cancellation cannot stop the worker
  ;; for a request withheld here.
  (let ((line (%encode-json-rpc-request id method params worker)))
    (when before-send
      (let ((verdict (funcall before-send)))
        (unless (eq :send verdict)
          (error 'rpc-not-sent :worker worker :reason verdict))))
    (setf (worker-request-counter worker) id)
    line))

(defun %send-json-rpc (stream id method params)
  "Send a request outside the session lifecycle, e.g. worker authentication."
  (%write-request-line stream (%encode-json-rpc-request id method params)))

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

(defun %runtime-backtrace-frame-p (line)
  "Recognize the numbered frames SBCL prints after a fatal diagnostic."
  (let ((colon (position-if-not #'digit-char-p line)))
    (and colon (plusp colon)
         (eql (search ": fp=0x" line :start2 colon) colon))))

(defun %runtime-failure-tag (text)
  "Return the tag for TEXT when it is one of SBCL's fatal runtime messages, else NIL.
TEXT is a line with the blanks around it removed, and the message must start it.
Three control stack messages go on to print addresses, so only their constant
beginnings are compared. The other two are whole lines, printed when a fault near
the end of the stack finds the guard page recorded in the wrong state."
  (flet ((begins (prefix) (uiop:string-prefix-p prefix text)))
    (cond ((or (string= text "Heap exhausted, game over.")
               (begins "Heap exhausted during garbage collection:"))
           :heap-exhausted)
          ((or (begins "Control stack exhausted, fault:")
               (begins "Control stack exhausted with gc_active_p, fault:")
               (begins "Control stack exhausted while pseudo-atomic, fault:")
               (string= text "control_stack_guard_page_protected NIL")
               (string= text "control_stack_guard_page_protected not NIL"))
           :control-stack-exhausted))))

(defun %observe-stderr-line (worker line remaining)
  "Return the number of subsequent lines for which WORKER's diagnostic stays current.
Only constant tags enter the reset ledger. A runtime backtrace can exceed
a hundred lines, so its frames do not age the diagnostic."
  (let* ((text (string-trim '(#\Space #\Tab #\Return) line))
         (tag (%runtime-failure-tag text)))
    (cond
      (tag
       (with-lock-held ((worker-diagnostic-lock worker))
         (setf (worker-diagnostic worker) tag))
       20)
      ((or (zerop remaining) (zerop (length text)) (%runtime-backtrace-frame-p text))
       remaining)
      (t
       (when (= remaining 1)
         (with-lock-held ((worker-diagnostic-lock worker))
           (setf (worker-diagnostic worker) nil)))
       (1- remaining)))))

(defconstant +stderr-max-chars+ 4096
  "Bound both the line under construction and the excerpt returned to a caller.")

(defun %read-stderr-line (stream)
  "Drain one line including a final unterminated line. Retain a bounded
prefix with lookahead so a credential crossing the display limit can be masked."
  (loop with buffer = (make-array 128 :element-type 'character :adjustable t :fill-pointer 0)
        with overflow = nil
        for ch = (read-char stream nil nil)
        do (cond
             ((or (null ch) (char= ch #\Newline))
              (return (values (when (or ch (plusp (length buffer))) buffer) overflow)))
             ((< (length buffer) (+ +stderr-max-chars+ 128)) (vector-push-extend ch buffer))
             (t (setf overflow t)))))

(defparameter *stderr-credential-pattern*
  (cl-ppcre:create-scanner
   (concatenate 'string
                "(?is)((?:authorization|cookie|password|passwd|secret|token|credential|"
                "(?:api|private|access)[-_ ]?key)(?:[-_][a-z0-9]+)*"
                "(?:\\\\*[\"'])?\\s*[:=]\\s*).*"))
  "Match a credential key even when its closing quote is JSON-escaped.
Spaces, commas and semicolons can all be part of a value. Mask to the end.")

(defun %redact-stderr-line (line secret &optional overflow)
  "Mask credential values before either logging or retaining the diagnostic.
SECRET is the worker's generated hex string, never an arbitrary pattern."
  (let ((text (if (and secret (search secret line))
                  (regex-replace-all secret line "[redacted]")
                  line)))
    (setf text (regex-replace-all *stderr-credential-pattern* text "\\1[redacted]"))
    (setf text (regex-replace-all
                "(?i)(bearer\\s+)[^\\s,;\"']+"
                text "\\1[redacted]"))
    (setf text (regex-replace-all "://[^ /]*@" text "://[redacted]@"))
    ;; An earlier mask can pull the end of the lookahead buffer into view.
    ;; At that cut only, a recognizable token may have fewer than 12 characters.
    (regex-replace-all
     (concatenate 'string
                  "(?i)\\b(?:sk-|gh[pousr]_|github_pat_|xox[baprs]-|AKIA)"
                  (if overflow "(?:[a-z0-9_-]{12,}|[a-z0-9_-]*$)" "[a-z0-9_-]{12,}"))
     text "[redacted]")))

(defun %redact-fatal-stderr (line secret)
  "Mask the decoded error of a complete worker.fatal record without cutting
the JSON object short. Return NIL to use the raw line filter on other input."
  (when (and (search "worker.fatal" line) (not (json-too-deep-p line)))
    (ignore-errors
      (let* ((record (decode-json-text line :preserve-json-types t))
             (message (and (hash-table-p record) (gethash "error" record))))
        (when (and (stringp message) (equal "worker.fatal" (gethash "event" record)))
          ;; Never forward unfiltered fields alongside the cleaned message.
          (setf (gethash "error" record) "")
          (let ((envelope (encode-json-line record)))
            (when (equal envelope (%redact-stderr-line envelope secret))
              (setf (gethash "error" record) (%redact-stderr-line message secret))
              (encode-json-line record))))))))

(defun %bounded-stderr-line (line secret overflow)
  "Redact first so truncation cannot publish a prefix of the worker secret."
  ;; Shortening an earlier value could expose the cut end of the read buffer.
  ;; Drop any unfinished secret there before applying length-changing masks.
  (when (and overflow secret)
    (loop for n downfrom (1- (length secret)) to 1
          for start = (- (length line) n)
          when (string= line secret :start1 start :end2 n)
            do (setf line (subseq line 0 start)) (return)))
  (let ((text (or (and (not overflow) (%redact-fatal-stderr line secret))
                  (%redact-stderr-line line secret overflow)))
        (marker " [truncated]"))
    (if (or overflow (> (max (length line) (length text)) +stderr-max-chars+))
        (concatenate 'string
                     (subseq text 0 (min (length text) (- +stderr-max-chars+ (length marker))))
                     marker)
        text)))

(defun %remember-startup-line (buffer text)
  "Keep the start of a failure instead of the end of its backtrace.
A condition or fatal log entry takes precedence over earlier build output.
The reader has already redacted credentials."
  (let ((fatal (and (char= #\{ (char text 0))
                    (scan "\"event\"\\s*:\\s*\"worker\\.fatal\"" text))))
    (when (or fatal (uiop:string-prefix-p "Unhandled " text))
      (setf (fill-pointer buffer) 0))
    (unless (or (and (char= #\{ (char text 0)) (not fatal))
                (scan "[\\x00-\\x08\\x0a-\\x1f]|^[0-9]+: " text)
                (scan "^(?:\\++\\s*)?(?:export\\s+)?[A-Za-z_][A-Za-z_0-9]*=" text))
      (when (plusp (length buffer))
        (vector-push #\Newline buffer))
      (loop for ch across text while (vector-push ch buffer)))))

(defun %remember-stderr-line (worker line)
  "Keep the startup cause or the session worker's twenty most recent plain diagnostics."
  (let ((text (string-trim '(#\Space #\Tab #\Return) line)))
    (unless (zerop (length text))
      (with-lock-held ((worker-diagnostic-lock worker))
        (cond
          ((worker-startup-stderr worker)
           (%remember-startup-line (worker-startup-stderr worker) text))
          ((or (%runtime-backtrace-frame-p text) (%runtime-failure-tag text)
               (scan "[{}=\"\\x00-\\x1f]|0[xX][0-9a-fA-F]+" text)))
          (t
           (unless (equal (worker-session-id worker) (worker-stderr-owner worker))
             (setf (worker-stderr-owner worker) (worker-session-id worker)
                   (worker-stderr-lines worker) nil))
           (push (copy-seq text) (worker-stderr-lines worker))
           (let ((last (nthcdr 19 (worker-stderr-lines worker))))
             (when last (setf (cdr last) nil)))))))))

(defun %stderr-excerpt (worker)
  "Select the newest complete lines that fit. Caller holds the diagnostic lock."
  (loop with left = +stderr-max-chars+
        with lines = nil
        for line in (worker-stderr-lines worker)
        while (<= (length line) left)
        do (push line lines)
           (decf left (1+ (length line)))
        finally (return (when lines (format nil "~{~A~^~%~}" lines)))))

(defun worker-crash-stderr (worker session-id)
  "Return this crashed worker's diagnostics only to its owning session."
  (when (and (stringp session-id) (eq :crashed (termination-cause worker)))
    (with-lock-held ((worker-diagnostic-lock worker))
      (when (and (equal session-id (worker-stderr-owner worker))
                 (equal session-id (worker-session-id worker)))
        (%stderr-excerpt worker)))))

(defun %drain-worker-stderr (worker stream &optional secret)
  "Consume STREAM from process creation through exit, even if logging fails."
  (unwind-protect
       (loop with remaining = 0
             do (multiple-value-bind (line overflow) (%read-stderr-line stream)
                  (unless line (return))
                  (setf remaining (handler-case (%observe-stderr-line worker line remaining)
                                    (error () remaining)))
                  (ignore-errors
                    (let ((text (%bounded-stderr-line line secret overflow)))
                      (%remember-stderr-line worker text)
                      (with-lock-held (*log-lock*)
                        (write-line text *log-stream*)
                        (finish-output *log-stream*))))))
    (ignore-errors (close stream))))

(defun %start-stderr-drain (worker &optional secret)
  "Give stderr a single reader before waiting for the child's stdout handshake."
  (let* ((process (worker-process-info worker))
         (stream (and process (sb-ext:process-error process))))
    (when stream
      (setf (worker-stderr-thread worker)
            (bt:make-thread (lambda ()
                              (ignore-errors (%drain-worker-stderr worker stream secret)))
                            :name (format nil "worker-stderr-~A" (worker-id worker)))))))

(defun %generate-worker-secret ()
  "Generate a random shared secret for worker TCP authentication."
  (generate-random-hex-string 32))

(defun %start-worker (worker secret)
  "Start WORKER, attach its streams and authenticate before making it available."
  (let ((id (worker-id worker)))
    (log-event :info "worker.spawning" "id" id)
    ;; Publish the process handle to the cleanup path before accepting cancellation.
    (sb-sys:without-interrupts
      (setf (worker-process-info worker) (%launch-worker-process secret id)))
    (%start-stderr-drain worker secret)
    (let ((process (worker-process-info worker)))
      (multiple-value-bind (tcp-port swank-port pid)
          (%read-handshake process *worker-startup-timeout*)
        (log-event :info "worker.handshake.received" "id" id "tcp_port" tcp-port
                   "swank_port" (or swank-port "none") "pid" pid)
        (ignore-errors (close (sb-ext:process-output process)))
        (setf (worker-tcp-port worker) tcp-port
              (worker-swank-port worker) swank-port
              (worker-pid worker) pid
              (worker-socket worker) (%connect-to-worker "127.0.0.1" tcp-port)
              (worker-stream worker) (usocket:socket-stream (worker-socket worker)))
        (let ((params (make-hash-table :test 'equal))
              (stream (worker-stream worker)))
          (setf (gethash "secret" params) secret)
          (%send-json-rpc stream 0 "worker/authenticate" params)
          (let ((response (%read-json-rpc-response stream 0 10)))
            (unless (and (hash-table-p response) (gethash "authenticated" response))
              (error 'worker-spawn-failed :message "Worker authentication failed"))))
        (with-lock-held ((worker-diagnostic-lock worker))
          (setf (worker-startup-stderr worker) nil))
        (log-event :info "worker.spawned" "id" id "tcp_port" tcp-port "pid" pid)
        (setf (worker-state worker) :standby)
        worker))))

(defun spawn-worker ()
  "Return an authenticated standby worker or signal WORKER-SPAWN-FAILED.
On any unsuccessful exit, stop the child and its reader before using the
bounded diagnostic excerpt. No other thread ever reads the pipe."
  (let ((worker (make-worker :id (%next-worker-id)
                             :startup-stderr (make-array +stderr-max-chars+
                                                         :element-type 'character
                                                         :fill-pointer 0)))
        (ready nil))
    (handler-case
        (unwind-protect
             (setf ready (%start-worker worker (%generate-worker-secret)))
          (unless ready (kill-worker worker)))
      (error (e)
        (let ((message (if (typep e 'worker-spawn-failed)
                           (worker-spawn-failed-message e)
                           (princ-to-string e)))
              (excerpt (with-lock-held ((worker-diagnostic-lock worker))
                         (let ((buffer (worker-startup-stderr worker)))
                           (when (and buffer (plusp (length buffer)))
                             (copy-seq buffer))))))
          ;; The reader has already forwarded the child's diagnostics once.
          (log-event :warn "worker.spawn.failed" "id" (worker-id worker) "error" message)
          (error 'worker-spawn-failed
                 :message (format nil "~A~@[; child stderr: ~A~]" message excerpt)))))))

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

(defvar *monitor-stderr* (make-hash-table :test 'eq :weakness :key)
  "Bounded excerpts for crashes detected by the monitor or an RPC. Keyed by the
exact reset event so releasing a session also retires its diagnostics, even
when the session id is reused. Neither the worker nor its output enters the notice.")

(defvar *monitor-stderr-lock* (make-lock "worker-monitor-stderr")
  "Publish a crash diagnosis together with its event, before a claimant can read it.")

(defun take-monitor-stderr (events session-id)
  "Take the latest available crash excerpt for this session's claimed EVENTS."
  (with-lock-held (*monitor-stderr-lock*)
    (let ((latest nil))
      (dolist (event events latest)
        (when (and (equal session-id (cl-mcp/src/reset-events:reset-event-session-id event))
                   (eq :delivered (cl-mcp/src/reset-events:reset-event-status event)))
          (let ((text (gethash event *monitor-stderr*)))
            (when text
              (setf latest text)
              (remhash event *monitor-stderr*))))))))

(defun %refresh-monitor-stderr (worker)
  "Attach late stderr to a pending crash after the reader has finished.
Keep raw text out of the ledger and never republish a claimed excerpt."
  (when (eq :crashed (termination-cause worker))
    (with-lock-held (*monitor-stderr-lock*)
      (let* ((tag (with-lock-held ((worker-diagnostic-lock worker))
                    (worker-diagnostic worker)))
             (event (amend-pending-crash-diagnostic worker tag)))
        (when event
          (let ((text (worker-crash-stderr worker (worker-session-id worker))))
            (when text (setf (gethash event *monitor-stderr*) text))))))))

(defun record-worker-termination (worker cause &key reason (owed nil owed-p))
  "Record in the reset ledger (src/reset-events.lisp) that WORKER ended for
CAUSE, with its session and exit details, and return the event.  The first
record for a worker is the one kept, so a caller that decides a worker's end
records it before signalling the process.

OWED defaults to whether WORKER is still bound to a session: only a bound
worker held a session's state, and only its end is owed to anyone."
  (let ((bound (if owed-p owed (eq :bound (worker-state worker))))
        (session (worker-session-id worker)))
    (flet ((record-end ()
             (record-termination worker cause
                                 :worker-id (worker-id worker)
                                 :session-id session :owed bound :reason reason
                                 :diagnostic (when (eq cause :crashed)
                                               (with-lock-held ((worker-diagnostic-lock worker))
                                                 (worker-diagnostic worker)))
                                 :exit-status (worker-last-exit-status worker)
                                 :exit-code (worker-last-exit-code worker))))
      (if (and bound session (eq cause :crashed))
          ;; A pool RPC (root synchronization or init) can observe the same
          ;; transport errors as a tool RPC, but has no tool response of its
          ;; own. Save the excerpt with the event for whichever call claims it.
          (with-lock-held (*monitor-stderr-lock*)
            (multiple-value-bind (event new-p) (record-end)
              (let ((text (and new-p (worker-crash-stderr worker session))))
                (when text (setf (gethash event *monitor-stderr*) text)))
              (values event new-p)))
          (record-end)))))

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

(defun %await-crash-diagnostic (worker reason)
  "Allow one second for exit and stderr on EOF, stream error or a dead process.
An intentional stop ends the wait. A crash recorded by the health monitor
can still have unread stderr when the RPC notices the broken connection."
  (let ((process (worker-process-info worker))
        (drain (worker-stderr-thread worker)))
    (when (and process drain (eq :crashed (%termination-cause-of-reason reason))
               (or (member reason '("eof" "stream-error") :test #'equal)
                   (not (ignore-errors (sb-ext:process-alive-p process)))))
      (loop with deadline = (+ (get-internal-real-time) internal-time-units-per-second)
            until (or (not (member (termination-cause worker) '(nil :crashed)))
                      (and (not (bt:thread-alive-p drain))
                           (not (ignore-errors (sb-ext:process-alive-p process))))
                      (>= (get-internal-real-time) deadline))
            do (sleep 0.01)))))

(defun %mark-worker-crashed (worker reason)
  "Mark WORKER as crashed, record its end in the reset ledger unless it was
already decided, close its stream to prevent further use, and log the event.
Process reaping (waitpid) is deferred to a background thread to
avoid blocking the caller, which typically holds stream-lock.
Returns nothing."
  (%await-crash-diagnostic worker reason)
  ;; The monitor may already have recorded this death. Attach the final
  ;; diagnosis before the RPC replaces its process-died reason and claims
  ;; the reset. Recording the same termination again leaves it unchanged.
  (%refresh-monitor-stderr worker)
  ;; The reset ledger copies the status, even when process information is
  ;; unavailable. Record both status and reason before publishing the death.
  (let ((process (worker-process-info worker))
        (exit-status nil)
        (exit-code nil))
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
  (let ((thread (worker-stderr-thread worker)))
    (when (and thread (bt:thread-alive-p thread))
      (ignore-errors (bt:destroy-thread thread)))
    (setf (worker-stderr-thread worker) nil))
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
  "Call THUNK with WORKER's stream lock held, returning its values.

Only the first caller in this worker's queue may try the stream lock.
Checking for cancellation between waits must not give up a caller's turn.
TIMEOUT bounds both waits together. WHILE-WAITING returns :WAIT or a reason
to refuse the request with RPC-NOT-SENT. Neither refusal sends anything."
  (let ((deadline (and timeout
                       (+ (get-internal-real-time)
                          (ceiling (* timeout internal-time-units-per-second)))))
        (ticket (sb-thread:make-semaphore))
        (queue-lock (worker-queue-lock worker)))
    (flet ((wait-time ()
             (let ((left (when deadline (- deadline (get-internal-real-time)))))
               (when (and left (not (plusp left)))
                 (error 'rpc-not-sent :worker worker :reason :busy))
               (cond (left (min *stream-wait-slice* (/ left internal-time-units-per-second)))
                     (while-waiting *stream-wait-slice*))))
           (check-cancellation ()
             (when while-waiting
               (let ((verdict (funcall while-waiting)))
                 (unless (eq :wait verdict)
                   (error 'rpc-not-sent :worker worker :reason verdict))))))
      (unwind-protect
           (progn
             (when (bt:with-lock-held (queue-lock)
                     (let ((ahead (worker-stream-queue worker)))
                       (setf (worker-stream-queue worker) (nconc ahead (list ticket)))
                       ahead))
               (loop until (sb-thread:wait-on-semaphore ticket :timeout (wait-time))
                     do (check-cancellation)))
             ;; Shutdown can take the stream lock directly. Never hold the
             ;; queue lock across a wait, a callback, or the exchange.
             (loop
               (sb-thread:with-mutex ((worker-stream-lock worker) :timeout (wait-time))
                 ;; The thread may have resumed after its deadline.
                 (wait-time)
                 (return (funcall thunk)))
               (check-cancellation)))
        ;; A cancellation or expiry can remove a ticket from any position.
        (bt:with-lock-held (queue-lock)
          (let ((first-p (eq ticket (first (worker-stream-queue worker)))))
            (setf (worker-stream-queue worker)
                  (delete ticket (worker-stream-queue worker) :count 1))
            (when (and first-p (worker-stream-queue worker))
              (sb-thread:signal-semaphore (first (worker-stream-queue worker))))))))))

(defun %record-load-source (worker params reply)
  "Consume a worker's private ASDF source snapshot before publishing REPLY.
Replace the previous decision for this system, including on a failed reload.
Never search ASDF or evaluate the worker's system definition in this process."
  (let ((requested (and (hash-table-p params) (gethash "system" params)))
        (registered (and (hash-table-p reply) (gethash "_registered_source_directory" reply))))
    (when (hash-table-p reply)
      (remhash "_registered_source_directory" reply))
    (when (stringp requested)
      ;; Match LOAD-SYSTEM's canonical name for grants and revocations alike.
      (let* ((name (string-downcase requested))
             (sources (worker-loaded-sources worker))
             (root (and registered
                        (member (gethash "isError" reply) '(nil yason:false))
                        (equal name (gethash "system" reply))
                        (equal "loaded" (gethash "status" reply))
                        (equal "external" (gethash "asd_location" reply))
                        (worker-asd-directory (gethash "resolved_asd" reply) registered))))
        (if root
            (setf (gethash name sources) root)
            (remhash name sources))))))

(defun worker-source-directories (worker)
  "Return a snapshot of WORKER's external sources without waiting for its RPC stream."
  (let ((sources (worker-loaded-sources worker)))
    (sb-ext:with-locked-hash-table (sources)
      (loop for root being the hash-values of sources collect root))))

(defun worker-rpc (worker method params &key timeout preserve-json-types
                                             before-encode before-send after-receive
                                             lock-timeout while-waiting)
  "Send a JSON-RPC request to WORKER and return the result hash-table.
TIMEOUT, when non-NIL, is the maximum seconds to wait for a response.
PRESERVE-JSON-TYPES keeps false and null apart in the result (see
%READ-JSON-RPC-RESPONSE); a caller relaying the result to a client needs
that, and one reading it with Lisp truth tests must not ask for it.

BEFORE-ENCODE can refresh PARAMS once the stream is held. The final encoded
request is checked against the line limit before BEFORE-SEND runs. An
oversized request signals RPC-NOT-SENT with reason :TOO-LARGE.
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
    ;; A root setter may have waited behind a newer one. Refresh under
    ;; the stream lock before freezing the parameters into a JSON line.
    (when before-encode (funcall before-encode))
    ;; A local refusal must not enter the protocol-error handler below.
    (let* ((id (1+ (worker-request-counter worker)))
           (line (%prepare-request worker id method params before-send))
           ;; An error the worker returned: an answer, published below like
           ;; a result, and only then re-signalled.
           (answered-error nil)
           (result
             (handler-case
                 (flet ((exchange ()
                          (setf (worker-idle-since worker) nil)
                          (%write-request-line (worker-stream worker) line)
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
      (setf (worker-idle-since worker) (get-internal-real-time))
      ;; Retire diagnostics on a reply, including an RPC error. Between replies
      ;; the worker may die while idle, before our next write detects the loss.
      (with-lock-held ((worker-diagnostic-lock worker))
        (setf (worker-stderr-lines worker) nil))
      ;; The worker answered.  Whether that answer is published is the
      ;; caller's to decide, with the stream still held, and outside the
      ;; HANDLER-CASE above, which would take a refusal for a protocol
      ;; error: a cancellation can have stopped this worker between the read
      ;; and here, and then neither the answer nor the cancellation may be
      ;; reported as having happened alone.
      (when (and after-receive (not (eq :publish (funcall after-receive))))
        (error 'rpc-answer-withdrawn :worker worker))
      (when answered-error (error answered-error))
      ;; Only a published reply to this exact request can confer access.
      ;; Record it in RPC order, on this worker, without taking the pool lock.
      (when (equal method "worker/load-system")
        (%record-load-source worker params result))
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
      (%refresh-monitor-stderr worker)
      (ignore-errors (sb-ext:process-close process)))
    (log-event :info "worker.killed"
               "id" (worker-id worker)
               "pid" (worker-pid worker))
    worker))
