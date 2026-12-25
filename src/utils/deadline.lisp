;;;; src/utils/deadline.lisp
;;;;
;;;; Shared thread-deadline handling for repl-eval, load-system and run-tests.

(defpackage #:cl-mcp/src/utils/deadline
  (:use #:cl)
  (:import-from #:bordeaux-threads
                #:make-thread
                #:thread-alive-p
                #:destroy-thread
                #:interrupt-thread
                #:make-lock
                #:with-lock-held)
  (:import-from #:cl-mcp/src/utils/request-debugger-boundary-protocol
                #:*request-debugger-boundary-active*
                #:*request-debugger-config*
                #:call-with-request-debugger-boundary
                #:request-debugger-result-status
                #:request-debugger-result-error
                #:request-debugger-deadline-interrupt)
  (:import-from #:cl-mcp/src/project-root
                #:*project-root*)
  (:export #:call-with-deadline-thread
           #:coerce-timeout-seconds
           #:elapsed-milliseconds
           #:remaining-deadline-seconds
           #:wait-until
           #:leaked-threads
           #:*retired-leaked-thread-reason*
           #:+leaked-thread-exit-code+
           #:forget-leaked-threads
           #:*poll-interval*
           #:*unwind-grace-seconds*
           #:*destroy-grace-seconds*))

(in-package #:cl-mcp/src/utils/deadline)

(declaim (optimize (debug 3) (safety 3)))

(defparameter *poll-interval* 0.05d0
  "Seconds between WAIT-UNTIL checks and the rounding unit for deadline waits.")

(defparameter *unwind-grace-seconds* 0.5d0
  "Seconds allowed for a cooperative unwind before the thread is destroyed.
An unwind releases the locks the run holds and runs its UNWIND-PROTECT
cleanups, so it is always preferable to DESTROY-THREAD.")

(defparameter *destroy-grace-seconds* 1.0d0
  "Seconds allowed for DESTROY-THREAD to take effect before the thread is
reported as leaked.")

(defparameter *retired-leaked-thread-reason* "retired-leaked-thread"
  "Crash reason for a worker that exited rather than serve a request while
carrying a thread a deadline could not stop.

It reaches the parent as EOF like any other death, so this is what the reason
is set to once the parent has established that is what happened.  Callers that
treat a crash as evidence about something else -- the pool's init monitor,
which disables runtime initialization when the init owner crashes, and its
per-session circuit breaker -- check for it rather than blaming an unrelated
subsystem for a deliberate retirement.")

(defconstant +leaked-thread-exit-code+ 70
  "Exit code a worker uses when it retires for carrying a leaked thread.
The parent reads it to tell a deliberate retirement from a crash.

Both of these live here, with the deadline machinery that creates the
condition, rather than with either half of the worker protocol: the parent and
the worker are the two ends of this contract and neither can own it without
the other depending on it.")

(defvar %leaked-threads% ()
  "Threads a deadline could not stop, still running in this image.

Recorded centrally so every deadline call site contributes without plumbing
one through, and so the process can ask whether it is still carrying any.  A
thread stays on this list only while it is alive: LEAKED-THREADS prunes, which
is what lets a run that was given up on but finished later stop counting
against the image.")

(defvar %leaked-lock% (make-lock "deadline-leaked-threads")
  "Protects %LEAKED-THREADS%.  Deadlines can be enforced from several threads
at once -- one per session in a worker, and nested within a run.")

(defun leaked-threads ()
  "Return the threads a deadline could not stop that are still running.

Pruned on every call, so a run that was given up on and then finished on its
own stops being reported.  That is the difference between \"this image was
compromised at some point\" and \"this image is compromised now\": the first
would retire a worker that had recovered, and the state a session loses to
that is the very thing the deadline machinery exists to protect."
  (with-lock-held (%leaked-lock%)
    (setf %leaked-threads% (remove-if-not #'thread-alive-p %leaked-threads%))))

(defun forget-leaked-threads ()
  "Drop the record of leaked threads without stopping them.
For tests, which need to leak a thread deliberately and then leave the image
as they found it."
  (with-lock-held (%leaked-lock%)
    (setf %leaked-threads% ())))

(defun elapsed-milliseconds (start)
  "Return the elapsed milliseconds since START, a GET-INTERNAL-REAL-TIME reading."
  (values (round (* 1000 (- (get-internal-real-time) start)) internal-time-units-per-second)))

(defun wait-until (predicate &key (timeout 5) (interval *poll-interval*))
  "Call PREDICATE until it returns true or TIMEOUT seconds pass, and return its
first true value, or NIL when the time ran out.

PREDICATE is called once at once, then every INTERVAL seconds, and once more at
the deadline, so a state reached just before it is still seen.  The deadline is
read off the clock, never counted in iterations: a SLEEP can return early or
late, and a loop of N sleeps waits for however long those N happened to take.

For waiting on something no notification reaches -- a thread or process
ending, a port opening, a background thread's work landing -- in place of a
fixed sleep sized for the slowest machine, which both waits too long on a fast
one and too little on a loaded one."
  (let ((deadline (+ (get-internal-real-time)
                     (round (* timeout internal-time-units-per-second)))))
    (loop
      (let ((value (funcall predicate)))
        (when value
          (return value)))
      (let ((remaining (/ (- deadline (get-internal-real-time))
                          internal-time-units-per-second)))
        (unless (plusp remaining)
          (return (funcall predicate)))
        (sleep (min interval remaining))))))

(defun %wait-until-dead (thread seconds)
  "Wait for THREAD to exit or the rounded-up time budget to elapse."
  (when (plusp seconds)
    ;; Round up to the next polling interval to preserve the completion budget.
    ;; JOIN-THREAD can return sooner when the thread exits.
    (let ((budget (if (plusp *poll-interval*)
                      (* (ceiling seconds *poll-interval*) *poll-interval*)
                      seconds)))
      ;; DEFAULT handles both a join timeout and an aborted thread. The
      ;; supervisor checks liveness and the separately published outcome.
      (sb-thread:join-thread thread :timeout budget :default nil)
      ;; SBCL can reuse an exited thread's stack with its return guard
      ;; still armed after stack exhaustion. Even a handler inside THUNK
      ;; can leave it this way, invisible to our condition handlers.
      ;; Drop completed stacks before the next deadline thread starts.
      ;; SBCL requires interrupts inhibited while draining this cache.
      (unless (thread-alive-p thread)
        ;; Older SBCLs without the recycle bin have no disposal hook.
        (let ((dispose (find-symbol "%DISPOSE-THREAD-STRUCTS" "SB-THREAD")))
          (when (and dispose (fboundp dispose))
            (sb-sys:without-interrupts
              (funcall dispose))))))))

(defvar *limit-nested-deadline* nil
  "When bound, a function mapping a nested operation's timeout to its remaining share.")

(defun %shared-time-limit (seconds delegated)
  (let ((end (+ (get-internal-real-time) (round (* seconds internal-time-units-per-second)))))
    (lambda (requested &optional (claim t))
      (let ((remaining (/ (- end (get-internal-real-time)) internal-time-units-per-second)))
        (if (<= remaining requested)
            (progn
              (when claim (bt:signal-semaphore delegated))
              (values remaining (and claim delegated)))
            requested)))))

(defun remaining-deadline-seconds (seconds)
  "Return the time left for a positive SECONDS budget in the active shared request.
Outside a shared deadline, or for a nonpositive or invalid argument, return SECONDS."
  (if (and *limit-nested-deadline* (realp seconds) (plusp seconds))
      (max 0 (funcall *limit-nested-deadline* seconds nil))
      seconds))

(defun call-with-deadline-thread (thunk timeout-seconds &key (name "mcp-deadline") share-budget
                                                    (response-grace 0))
  "Run THUNK on a dedicated thread with a TIMEOUT-SECONDS budget.

The wait wakes at thread exit. The budget rounds up to a whole
*POLL-INTERVAL* to preserve the completion window before deadline cleanup.

With SHARE-BUDGET, nested positive deadlines use at most the time left here.
A nested operation limited by this deadline gets a bounded cleanup window
to return its own timeout report. RESPONSE-GRACE additionally allows time to
prepare a provider and render its response, while its nested work still obeys
the original cutoff.

Returns up to four values:
  RESULT  the list of THUNK's values on :OK, TIMEOUT-SECONDS on :TIMEOUT,
          the condition on :ERROR.
  STATUS  :OK, :TIMEOUT or :ERROR.
  LEAKED  true when the run thread was still alive on return, i.e. neither the
          cooperative unwind nor DESTROY-THREAD could stop it.  The caller is
          answered either way, but a leaked thread is still running: it may
          hold locks and it will contend with later work in this image.
          Threads THUNK spawns are not tracked -- only the run thread is.
  UNSTARTED  :NOT-STARTED when a shared cutoff prevented THUNK from running.

Without a usable TIMEOUT-SECONDS the thunk runs inline on the caller's thread
and any condition propagates -- a thread buys nothing when there is no
deadline to enforce, and running inline keeps the caller's own handlers and
backtrace intact.

At the deadline the thread is first asked to unwind cooperatively, by
INTERRUPT-THREAD throwing to a tag private to this call.  The private tag,
rather than SB-EXT:WITH-TIMEOUT, is what makes the outcome unambiguous:
WITH-TIMEOUT signals SB-EXT:TIMEOUT, which the thunk may also signal on its
own -- a test suite exercising timeout behaviour, say -- leaving the two
indistinguishable and reporting the suite's own timeout as a deadline breach.
A throw also cannot be swallowed by a HANDLER-CASE inside the thunk, which a
condition can.  Only when the interrupt goes unobserved -- a blocking foreign
call cannot run it -- is the thread destroyed.

Completed work survives a deadline that expires alongside it, which takes two
guards rather than one.  The thunk runs with interrupts enabled inside a
WITHOUT-INTERRUPTS, so once it returns, delivery of the deadline throw is
deferred until its values have been published -- a naked assignment would let
the throw land after the thunk returned but before its result was stored.  And
the interrupt function re-reads OUTCOME in the interrupted thread before
throwing, where publication cannot be half-done, so a run that finished just
as the deadline expired is left to return normally instead of being unwound
out of its own result.

A thread that dies before the deadline without publishing anything -- THUNK
called SB-THREAD:ABORT-THREAD, say -- is reported as :ERROR rather than
:TIMEOUT, so a deadline that never elapsed is not blamed for it."
  (if (not (and timeout-seconds (realp timeout-seconds) (plusp timeout-seconds)))
      (values (multiple-value-list (funcall thunk)) :ok nil)
      (let* ((enclosing *limit-nested-deadline*)
             (parent-claim nil)
             (budget (if *limit-nested-deadline*
                         (multiple-value-bind (remaining claim)
                             (funcall *limit-nested-deadline* timeout-seconds)
                           (setf parent-claim claim)
                           remaining)
                         timeout-seconds))
             (delegated (and share-budget (bt:make-semaphore)))
             (limit (if delegated (%shared-time-limit budget delegated) *limit-nested-deadline*))
             (tag (list :deadline))
             (deadline-marker (list :deadline-marker))
             (request-active *request-debugger-boundary-active*)
             (debugger-config *request-debugger-config*)
             ;; The request's paths: a new thread sees only global values, and
             ;; a session's root is a binding of the request that set it (#129).
             (project-root *project-root*)
             (pathname-defaults *default-pathname-defaults*)
             (outcome nil)
             (thread nil)
             (answered nil))
        (unless (plusp budget)
          (return-from call-with-deadline-thread
            (values timeout-seconds :timeout nil :not-started)))
        (flet ((run ()
                 ;; A child may first be scheduled after the shared cutoff.
                 (when (and enclosing (not (plusp (funcall enclosing timeout-seconds nil))))
                   (setf outcome (cons :not-started timeout-seconds))
                   (return-from run nil))
                 ;; Only user execution is interruptible. Publishing its
                 ;; values or serious condition remains one short region.
                 (sb-sys:without-interrupts
                   (handler-case
                       (setf outcome
                             (cons :ok
                                   (multiple-value-list
                                    (sb-sys:with-local-interrupts
                                      (funcall thunk)))))
                     (serious-condition (condition)
                       (setf outcome (cons :error condition))))))
               (stop ()
                 ;; Cooperative unwind first: it runs the thread's
                 ;; UNWIND-PROTECT cleanups and releases the locks it holds.
                 (when (and thread (thread-alive-p thread))
                   (ignore-errors
                    (interrupt-thread
                     thread
                     ;; OUTCOME is checked in the interrupted thread, where
                     ;; publication cannot be in progress: it runs under
                     ;; WITHOUT-INTERRUPTS, so an OUTCOME seen here is
                     ;; complete.  A run that finished just as the deadline
                     ;; expired is therefore left to return normally instead
                     ;; of being unwound out of its own result.
                     ;;
                     ;; A request unwind must select a still-live tag: a
                     ;; debugger transfer may already have left the deadline
                     ;; catch. Outside a live request context the selector
                     ;; retains the guarded throw for a thread winding down
                     ;; after its catch has disappeared.
                     (lambda ()
                       (unless outcome
                         (request-debugger-deadline-interrupt
                          tag deadline-marker)))))
                   (%wait-until-dead thread *unwind-grace-seconds*))
                 (when (and thread (thread-alive-p thread))
                   (ignore-errors (destroy-thread thread))
                   (%wait-until-dead thread *destroy-grace-seconds*))
                 ;; Recorded here rather than on the way out, because STOP is
                 ;; also what the UNWIND-PROTECT cleanup runs.  A nested
                 ;; deadline unwound by an outer one never reaches its normal
                 ;; return, and registering only there would let the thread it
                 ;; could not stop go unrecorded -- leaving the image looking
                 ;; clean while still carrying it.
                 (when (and thread (thread-alive-p thread))
                   (with-lock-held (%leaked-lock%)
                     ;; Pruned as well as added, because in this image
                     ;; nothing else may ever ask.  LEAKED-THREADS prunes,
                     ;; and the worker calls it on every request -- but the
                     ;; same deadline machinery runs inline in the parent
                     ;; when the pool is disabled, where there is no gate to
                     ;; ask and finished threads would be held forever.
                     (setf %leaked-threads%
                           (remove-if-not #'thread-alive-p %leaked-threads%))
                     (pushnew thread %leaked-threads%))))
               (finish (timed-out leaked)
                 (let ((settled outcome))
                   ;; Completed children leave no claim on the parent's cleanup window.
                   (when (and parent-claim (not timed-out)
                              (not (member (car settled) '(:timeout :not-started))))
                     (sb-thread:try-semaphore parent-claim))
                   (cond
                     ((eq (car settled) :not-started)
                      (values timeout-seconds :timeout leaked :not-started))
                     (settled (values (cdr settled) (car settled) leaked))
                     (timed-out (values timeout-seconds :timeout leaked))
                     (t (values (make-condition
                                 'simple-error
                                 :format-control
                                 "the ~A thread exited without a result"
                                 :format-arguments (list name))
                                :error leaked))))))
          ;; The whole UNWIND-PROTECT sits under WITHOUT-INTERRUPTS, with only
          ;; the waiting re-enabled: SBCL requires that for a cleanup to be
          ;; safe against an asynchronous unwind.  Nested calls make it
          ;; concrete -- a run thread may itself run a deadline of its own --
          ;; and an outer DESTROY-THREAD landing mid-cleanup would drop the
          ;; inner one, leaving its thread running with nobody tracking it.
          (sb-sys:without-interrupts
            (unwind-protect
                 (progn
                   ;; Spawned with interrupts deferred, so no asynchronous
                   ;; exit can land between the thread existing and THREAD
                   ;; naming it -- the cleanup would then have nothing to stop
                   ;; and the thread would run on unnoticed.
                   (setf thread
                         (make-thread
                          (lambda ()
                            ;; Inherit policy, immutable settings and the
                            ;; request's paths only. Each
                            ;; boundary still owns its context, hook, and tags.
                            (let ((*limit-nested-deadline* limit)
                                  (*request-debugger-boundary-active* request-active)
                                  (*request-debugger-config* debugger-config)
                                  (*project-root* project-root)
                                  (*default-pathname-defaults* pathname-defaults))
                              (if request-active
                                  (sb-sys:without-interrupts
                                    (let ((boundary-result
                                            ;; Permit the boundary to enable
                                            ;; delivery only in its user extent.
                                            (sb-sys:allow-with-interrupts
                                              (call-with-request-debugger-boundary
                                               (lambda () (catch tag (run)))))))
                                      (case (request-debugger-result-status boundary-result)
                                        (:ok nil)
                                        (:debugger
                                         (setf outcome
                                               (cons :error
                                                     (request-debugger-result-error
                                                      boundary-result))))
                                        (:timeout
                                         (setf outcome (cons :timeout timeout-seconds))))))
                                  (catch tag (run)))))
                          :name name))
                   (sb-sys:with-local-interrupts
                     (%wait-until-dead thread (+ budget response-grace))
                     ;; A nested deadline shares the absolute cutoff. Let its stop and
                     ;; reporting finish before interrupting the thread that will answer.
                     (when (and delegated (thread-alive-p thread)
                                (sb-thread:try-semaphore delegated))
                       (%wait-until-dead thread (+ *unwind-grace-seconds*
                                                   *destroy-grace-seconds*
                                                   (* 2 *poll-interval*))))
                     (let ((timed-out (thread-alive-p thread)))
                       (stop)
                       ;; STOP has already recorded the thread if it survived;
                       ;; the caller is told here so it can say so in its own
                       ;; result.
                       (multiple-value-prog1 (finish timed-out
                                                     (thread-alive-p thread))
                         (setf answered t)))))
              ;; A non-local exit from the caller -- an outer deadline, a
              ;; kill -- must not leave the run thread executing unnoticed.
              ;; Guarded so the normal path does not pay for a second
              ;; interrupt-and-destroy cycle it has already completed.
              (unless answered (stop))))))))

(defun %parse-plain-decimal (text)
  "Parse TEXT as a plain decimal number, or return NIL.
Accepts an optional sign, digits, and at most one fractional part: \"60\",
\"+60\", \"1.5\".  Nothing else -- no exponent, no ratio, no trailing unit.

Deliberately avoids READ-FROM-STRING, which an earlier implementation used
behind a character-set filter.  No filter makes the reader safe here: one
permissive enough to admit \"1.5e2\" also admits \"e12\" and \"--\", which the
reader INTERNS as symbols in this package, so a client controlling
timeout_seconds could grow the package without bound in a long-lived process.
The reader also honours the global *READ-BASE*, under which \"60\" reads as 96."
  (let* ((len (length text))
         (signed (and (plusp len) (find (char text 0) "+-")))
         (start (if signed 1 0))
         (dot (position #\. text :start start)))
    (when (and (< start len)
               ;; At most one fractional point.
               (not (find #\. text :start (if dot (1+ dot) len))))
      (let ((int-text (subseq text start (or dot len)))
            (frac-text (if dot (subseq text (1+ dot)) "")))
        (when (and (plusp (+ (length int-text) (length frac-text)))
                   (every #'digit-char-p int-text)
                   (every #'digit-char-p frac-text))
          (let* ((int (if (plusp (length int-text))
                          (parse-integer int-text)
                          0))
                 (frac (if (plusp (length frac-text))
                           (/ (parse-integer frac-text)
                              (expt 10 (length frac-text)))
                           0))
                 (magnitude (+ int frac))
                 (value (if (eql signed #\-) (- magnitude) magnitude)))
            ;; A ratio would print as "3/2" in the timeout messages built from
            ;; this value; a float reads back the way the caller wrote it.
            (if (zerop frac) value (float value 1.0))))))))

(defun coerce-timeout-seconds (value)
  "Coerce VALUE to a positive number of seconds, or NIL when unusable.
Accepts a real number, or a string holding a plain decimal one.

The string case exists for values arriving over raw JSON-RPC, where nothing
has validated them: the worker handlers read timeout_seconds straight out of
the params hash, and a string there fails their (NUMBERP ...) guards, silently
widening a caller's 60 second deadline to the 300 second default.  Tool
arguments are a separate matter and stay strict -- DEFINE-TOOL's :type :number
rejects a string outright, with a message naming the argument, before any of
this runs.

NIL for a non-positive or unparseable value lets callers fall back to their
own default."
  (typecase value
    (real (when (plusp value) value))
    (string
     (let ((parsed (%parse-plain-decimal
                    (string-trim '(#\Space #\Tab #\Newline #\Return) value))))
       (when (and parsed (plusp parsed)) parsed)))
    (t nil)))
