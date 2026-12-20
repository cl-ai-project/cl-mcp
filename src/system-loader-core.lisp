;;;; src/system-loader-core.lisp
;;;;
;;;; Core system loading logic, shared between parent and worker processes.
;;;; Uses only ASDF (no Quicklisp dependency).

(defpackage #:cl-mcp/src/system-loader-core
  (:use #:cl)
  (:import-from #:cl-mcp/src/utils/deadline
                #:call-with-deadline-thread)
  (:import-from #:cl-mcp/src/utils/request-debugger-boundary
                #:request-debugger-escape-error-p
                #:request-debugger-escape-error-display-text)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/utils/project-files
                #:registered-system-source #:add-system-source)
  (:import-from #:cl-mcp/src/log
                #:log-event)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht
                #:transient-error)
  (:import-from #:cl-mcp/src/utils/sanitize
                #:sanitize-for-json)
  (:import-from #:cl-mcp/src/utils/paths
                #:discover-asd-in-project)
  (:import-from #:cl-mcp/src/utils/fasls
                #:registered-project-source-p
                #:delete-project-fasls
                #:delete-same-second-fasls)
  (:import-from #:cl-mcp/src/utils/compilation-unit
                #:call-with-own-compilation-unit)
  (:import-from #:cl-mcp/src/warning-records
                #:load-failure-kind
                #:%redefinition-warning-p
                #:%make-warning-record
                #:%in-project-predicate
                #:%warning-record-tables)
  (:export #:load-system
           #:*system-load-lock-wrapper*))

(in-package #:cl-mcp/src/system-loader-core)

(declaim (ftype (function (function (or number null)) (values t &rest t))
                %load-with-timeout))

(defvar *system-load-lock-wrapper* ()
  "Optional function of one argument (a thunk) wrapping the ASDF work.

Bound by the worker handler to WITH-ASDF-LOAD-LOCK.  It is read on the
caller's thread but applied INSIDE the deadline thread, which is the whole
point: the thread that performs the ASDF work is then the thread that owns the
lock.  A load that outlives its deadline keeps the lock it is still using, so
the next load gets that lock's own timeout error instead of quietly starting a
second ASDF operation alongside the first.  Wrapping outside the deadline
thread would release the lock the moment the caller was answered, while ASDF
was still running.

It also puts the time spent waiting for the lock inside the caller's deadline,
rather than ahead of it.")

(defun %load-with-timeout (thunk timeout-seconds)
  "Execute THUNK under a TIMEOUT-SECONDS deadline on its own thread.
Returns (values result-list timed-out-p errored-p leaked-p).
RESULT-LIST is a list of the thunk's multiple return values on success,
or a single-element list containing the error condition on failure.
TIMED-OUT-P is T if the load was still running when the deadline passed.
ERRORED-P is T if the thunk signaled.
LEAKED-P is T when the load thread outlived both the cooperative unwind and
DESTROY-THREAD.  It matters to the caller: that thread is still inside ASDF,
so the load this call gave up on keeps mutating the image's ASDF, package and
compiler state while later requests run against it.

*SYSTEM-LOAD-LOCK-WRAPPER*, when installed, is applied around THUNK on the
deadline thread rather than around this call, so the lock and the work it
protects share a thread.  See its docstring.

If the load completes while the deadline is being enforced, the result is
returned as a success -- completed work is never discarded as a timeout.
See CALL-WITH-DEADLINE-THREAD for how the deadline is enforced."
  (let* ((wrapper *system-load-lock-wrapper*)
         ;; Read here, on the caller's thread, and applied there, on the
         ;; deadline thread: a dynamic binding made by the caller is not
         ;; visible inside a thread it spawns.
         (wrapped (if wrapper
                      (lambda () (funcall wrapper thunk))
                      thunk)))
    (handler-case
        (multiple-value-bind (result status leaked)
            (call-with-deadline-thread wrapped timeout-seconds
                                       :name "mcp-load-system")
          (when leaked
            (ignore-errors
             (log-event :warn "load.timeout.thread-leaked"
                        "name" "mcp-load-system"
                        "timeout" timeout-seconds)))
          (ecase status
            (:ok (values result nil nil nil))
            (:timeout (values nil t nil leaked))
            (:error (values (list result) nil t nil))))
      ;; Only reachable on the inline path (no deadline), where
      ;; CALL-WITH-DEADLINE-THREAD lets conditions propagate.
      (error (c)
        (values (list c) nil t nil)))))

(defvar *auto-discovered-asd* nil
  "When non-NIL, holds the namestring of the .asd file that was auto-discovered
and registered during the most recent load-system call.  Bound dynamically so
that response builders can include an informational hint.")

(defun %warning-details (tables)
  "Return the messages of TABLES one per line: the text load-system reported
before it reported records, kept for the clients that read it."
  (format nil "~{~A~%~}"
          (mapcar (lambda (table) (gethash "message" table)) tables)))

(defun %dependency-compile-predicate (system-name)
  "Return a predicate for the ASDF compile action currently executing on this thread.
Compare the component and actual compiler input to keep unrelated nested
COMPILE-FILE calls strict.  Consult current registrations because
:DEFSYSTEM-DEPENDS-ON can compile files before their owners are all known."
  (lambda ()
    (let* ((session asdf/session:*asdf-session*)
           (action (and *compile-file-truename* session
                        (first (asdf/session:visiting-action-list session))))
           (component (cdr action)))
      (when (and (typep (car action) 'asdf:compile-op)
                 (typep component 'asdf:cl-source-file))
        (let ((source (asdf:component-pathname component))
              (system (asdf:component-system component)))
          (and (uiop:pathname-equal (truename source) *compile-file-truename*)
               (eq system (asdf:registered-system (asdf:component-name system)))
               (not (registered-project-source-p source system-name))))))))

(defun %call-with-suppressed-output (thunk &key on-unwind in-project warn-on-dependency)
  "Call THUNK with compilation and load output suppressed.
Returns (values thunk-result warning-count warning-details compiler-stderr
warning-records).  IN-PROJECT is passed on to %WARNING-RECORD-TABLES.

When THUNK unwinds there is nothing to return them through, so ON-UNWIND, a
function of the compiler's output so far and the warning records, is called
with them instead: the caller that catches the error can still report what
came before it.  They are handed to that one caller, not kept anywhere a later
call could read: a load refused before it reached this function would
otherwise report the warnings of the load before it.

Every warning is recorded (%MAKE-WARNING-RECORD) but a redefinition notice
(%REDEFINITION-WARNING-P), dropped on a first load and a reload alike because
redefining is ordinary Common Lisp development and a reload exists to do it.
Nothing is merged: two records that read the same may be one warning
signalled twice or two warnings, and class and text cannot tell which.

What is muffled is another matter, settled by what muffling does to the build.
A STYLE-WARNING cannot fail a compile, so it is muffled once it is recorded:
left alone it would be printed, and ASDF would add a warning of its own about
the file.  A full WARNING is left alone unless WARN-ON-DEPENDENCY selects its compile.  COMPILE-FILE offers a warning to
outer handlers before it counts it, and one muffled there is not counted: the
file compiles \"cleanly\", ASDF loads it, and the FASL left behind makes every
later load agree -- where ASDF by itself, and run-tests, refuse the file."
  (let ((records '())
        (stderr (make-string-output-stream)))
    (flet ((handle-warning (w)
             (let ((redefinition-p (%redefinition-warning-p w))
                   (dependency-p (and warn-on-dependency
                                      (ignore-errors (funcall warn-on-dependency)))))
               (unless redefinition-p
                 (let ((record (%make-warning-record w)))
                   (when dependency-p (setf (getf record :permitted-dependency) t))
                   (push record records)))
               (when (and (or redefinition-p (typep w 'style-warning)
                              dependency-p)
                          (find-restart 'muffle-warning))
                 (invoke-restart 'muffle-warning))))
           (finished-records ()
             (%warning-record-tables (reverse records) :in-project in-project))
           (unwound ()
             ;; In a cleanup form, on the way out of an error: nothing here
             ;; may signal over it.
             (when on-unwind
               (ignore-errors
                (funcall on-unwind
                         (ignore-errors (get-output-stream-string stderr))
                         (ignore-errors (%warning-record-tables
                                         (reverse records)
                                         :in-project in-project)))))))
      #+sbcl
      (let ((err-sym (find-symbol "*COMPILER-ERROR-OUTPUT*" "SB-C"))
            (note-sym (find-symbol "*COMPILER-NOTE-STREAM*" "SB-C"))
            (trace-sym (find-symbol "*COMPILER-TRACE-OUTPUT*" "SB-C"))
            (syms nil)
            (vals nil))
        (when err-sym (push err-sym syms) (push stderr vals))
        (when note-sym (push note-sym syms) (push stderr vals))
        (when trace-sym (push trace-sym syms) (push nil vals))
        (let ((result nil)
              (completed-p nil))
          (unwind-protect
              (progn
                (setf result
                      (handler-bind ((warning #'handle-warning))
                        (let* ((interactive
                                 (make-two-way-stream
                                  (make-concatenated-stream) stderr))
                               (*compile-verbose* nil)
                               (*compile-print* nil)
                               (*load-verbose* nil)
                               (*load-print* nil)
                               ;; Discarded rather than collected: these two
                               ;; are bound purely to suppress, and nothing
                               ;; ever reads them back.  A string stream would
                               ;; hold every character a noisy compile emits
                               ;; for output no one will ever see.
                               (*standard-output* (make-broadcast-stream))
                               (*trace-output* (make-broadcast-stream))
                               (*error-output* stderr)
                               ;; log4cl's console appender writes to a synonym
                               ;; stream for *DEBUG-IO*, which in a worker
                               ;; resolves to the original stdout fd whose read
                               ;; end the parent closed after the handshake --
                               ;; any write there raises BROKEN-PIPE and aborts
                               ;; the load.  Rebinding these interactive streams
                               ;; keeps that output captured instead of hitting
                               ;; the dead pipe.  A two-way stream, because ANSI
                               ;; requires these three to be bidirectional: a
                               ;; system whose load-time code asks Y-OR-N-P
                               ;; should read EOF, not fail on "not an input
                               ;; stream".
                               (*debug-io* interactive)
                               (*terminal-io* interactive)
                               (*query-io* interactive))
                          (if syms
                              (progv (nreverse syms) (nreverse vals)
                                (call-with-own-compilation-unit thunk))
                              (call-with-own-compilation-unit thunk)))))
                (setf completed-p t)
                (let ((tables (finished-records)))
                  (values result
                          (length tables)
                          (%warning-details tables)
                          (get-output-stream-string stderr)
                          tables)))
            (unless completed-p
              (unwound)))))
      #-sbcl
      (let ((result nil)
            (completed-p nil))
        (unwind-protect
            (progn
              (setf result
                    (handler-bind ((warning #'handle-warning))
                      (let* ((interactive
                               (make-two-way-stream
                                (make-concatenated-stream) stderr))
                             (*compile-verbose* nil)
                             (*compile-print* nil)
                             (*load-verbose* nil)
                             (*load-print* nil)
                             (*standard-output* (make-broadcast-stream))
                             (*trace-output* (make-broadcast-stream))
                             (*error-output* stderr)
                             (*debug-io* interactive)
                             (*terminal-io* interactive)
                             (*query-io* interactive))
                        (funcall thunk))))
              (setf completed-p t)
              (let ((tables (finished-records)))
                (values result
                        (length tables)
                        (%warning-details tables)
                        (get-output-stream-string stderr)
                        tables)))
          (unless completed-p
            (unwound)))))))

(declaim (ftype (function (string &key (:force boolean)
                                       (:clear-fasls boolean)
                                       (:dependency-warnings (or null string))
                                       (:timeout-seconds (or null (real (0)))))
                          (values hash-table &rest t))
                load-system))

(defun load-system
       (system-name &key (force t) (clear-fasls nil) dependency-warnings (timeout-seconds 120))
  "Load ASDF system SYSTEM-NAME with structured result.

When FORCE is true (default), clears loaded state before loading so
changed files are picked up -- a file written in the same second as its fasl
too, whose fasl is deleted first (DELETE-SAME-SECOND-FASLS), since ASDF's
one-second timestamps would keep it. When CLEAR-FASLS is true, deletes the
project's cached source FASLs before
loading, guaranteeing recompilation from source — including
package-inferred dependency subsystems that :FORCE T alone would not
rebuild. TIMEOUT-SECONDS must be a positive number
or NIL (no timeout). Default is 120 seconds.

Warnings are recorded with their class, severity and place and reported as
\"warning_records\" (%CALL-WITH-SUPPRESSED-OUTPUT).  SBCL's 'redefining X in
DEFUN' notifications are dropped, on a first load and a reload alike, whatever
FORCE is and wherever the old definition came from.  A full WARNING signalled
while a file compiles fails the load, as it does under ASDF itself: the result
is an \"error\" that carries the records made up to then.

With DEPENDENCY-WARNINGS set to \"warn\", record and muffle full warnings
during dependency compilation. Compiler and load errors still fail the operation.

If ASDF signals MISSING-COMPONENT for the requested system, searches
*project-root* for a matching .asd file and retries once after
registering it."
  (unless (member dependency-warnings '(nil "strict" "warn") :test #'equal)
    (error "dependency_warnings must be strict or warn"))
  (check-type system-name string)
  (check-type timeout-seconds (or null (real (0))))
  (let* ((system-name (string-downcase system-name))
         (start-time (get-internal-real-time))
         (in-project (%in-project-predicate system-name))
         ;; Set by the load thread; read after it has been joined.
         (source-file nil)
         (fasls-deleted nil)
         (fasls-cleared-from nil)
         (same-second-deleted nil)
         ;; What the load had printed and recorded when it unwound.  This
         ;; call's own, set by its own load: a load refused before it began
         ;; has nothing here, where a place shared between calls would still
         ;; hold what the load before it left.
         (unwound-stderr nil)
         (unwound-records nil))
    (setf *auto-discovered-asd* nil)
    (log-event :info "load-system" "system" system-name "force" force
               "clear_fasls" clear-fasls "timeout" timeout-seconds)
    (multiple-value-bind (result-list timed-out-p errored-p leaked-p)
        (%load-with-timeout
         (lambda ()
           (flet ((%do-load ()
                    ;; A retry after auto-discovery starts clean.
                    (setf unwound-stderr nil
                          unwound-records nil)
                    (when clear-fasls
                      (multiple-value-bind (count from)
                          (delete-project-fasls system-name)
                        ;; Summed: a retry after auto-discovery clears again.
                        (setf fasls-deleted (+ (or fasls-deleted 0) count)
                              fasls-cleared-from (or from fasls-cleared-from))))
                    ;; A file edited in the second its fasl was written looks
                    ;; current to ASDF, so a reload would run the code from
                    ;; before the edit; that fasl goes.  Before the clearing
                    ;; below, which unregisters what this reads, as run-tests
                    ;; does.  clear_fasls has removed them all already.
                    (when (and force (not clear-fasls))
                      (let ((stale (ignore-errors
                                    (delete-same-second-fasls system-name))))
                        (when (and stale (plusp stale))
                          (setf same-second-deleted
                                (+ (or same-second-deleted 0) stale))
                          (log-event :info "load-system-same-second-fasls"
                                     "system" system-name "deleted" stale))))
                    ;; A surrounding ASDF operation can retain the old
                    ;; definition and plan after this reload mutates them.
                    (asdf/session:with-asdf-session
                        (:override (or force clear-fasls) :override-cache t)
                      (when (and force
                                 (member system-name
                                         (asdf:already-loaded-systems)
                                         :test #'string-equal))
                        (let ((asd-src
                                (ignore-errors
                                 (asdf:system-source-file
                                  (asdf:find-system system-name nil)))))
                          (asdf:clear-system system-name)
                          (when asd-src
                            (ignore-errors
                             (asdf:load-asd asd-src)))))
                      ;; ASDF rebuilds missing project outputs. A forced load
                      ;; would also recompile warm .qlot components.
                      (%call-with-suppressed-output
                       (lambda ()
                         (multiple-value-prog1 (asdf:load-system system-name)
                           (setf source-file (registered-system-source system-name))))
                       :on-unwind (lambda (stderr records)
                                    (setf unwound-stderr stderr
                                          unwound-records records))
                       :in-project in-project
                       :warn-on-dependency
                       (when (equal dependency-warnings "warn")
                         (%dependency-compile-predicate system-name))))))
             (handler-case (%do-load)
               (asdf/find-component:missing-component (c)
                 (let* ((missing (princ-to-string
                                  (asdf/find-component:missing-requires c)))
                        (root-name (subseq system-name
                                           0 (or (position #\/ system-name)
                                                 (length system-name))))
                        (asd-path
                          (when (or (string-equal system-name missing)
                                    (string-equal root-name missing))
                            (discover-asd-in-project system-name))))
                   (unless asd-path
                     (error c))
                   (log-event :info "load-system-auto-discover"
                              "system" system-name
                              "asd_path" (namestring asd-path))
                   (asdf/find-system:load-asd asd-path)
                   (setf *auto-discovered-asd* (namestring asd-path))
                   (%do-load))))))
         timeout-seconds)
      (let ((elapsed-ms
              (round
               (* 1000
                  (/ (- (get-internal-real-time) start-time)
                     internal-time-units-per-second))))
            (ht (make-ht "system" system-name)))
        (cond
          (timed-out-p (setf (gethash "status" ht) "timeout")
           (setf (gethash "duration_ms" ht) elapsed-ms)
           (setf (gethash "message" ht)
                 (if leaked-p
                     (format nil "Load timed out after ~,2F seconds and could ~
                                  not be stopped: it is still running in this ~
                                  worker and may hold the ASDF load lock. Use ~
                                  pool-kill-worker to get a fresh worker."
                             timeout-seconds)
                     (format nil "Load timed out after ~,2F seconds"
                             timeout-seconds)))
           (log-event :warn "load-system-timeout" "system" system-name
                      "timeout" timeout-seconds
                      "thread_leaked" (if leaked-p "true" "false")))
          (errored-p
           (let* ((err (first result-list))
                  (saved-text
                    (when (request-debugger-escape-error-p err)
                      (request-debugger-escape-error-display-text err)))
                  (compiler-stderr unwound-stderr))
             (setf (gethash "status" ht) "error")
             (setf (gethash "duration_ms" ht) elapsed-ms)
             ;; Carried so the response builder can withhold its standing
             ;; advice to replace the worker.  A transient error means this
             ;; load never started -- another load still holds the lock --
             ;; so it changed nothing, and that advice would destroy work
             ;; about to finish.  That is all it says: not that the image is
             ;; sound, which nothing here has checked.  The builder consumes
             ;; the key; it is not part of the response.
             (when (typep err 'transient-error)
               (setf (gethash "load_not_started" ht) t))
             ;; For the builder as well, and consumed by it: the compiler's
             ;; verdict is what stopped the load.  With a full warning among
             ;; the records, that warning is the thing to fix.
             (when (typep err 'uiop:compile-file-error)
               (setf (gethash "compile_failed" ht) t))
             ;; A cause a fresh worker meets again, named so the hint can say
             ;; what to fix rather than to replace the worker.
             (multiple-value-bind (kind detail) (load-failure-kind err)
               (when kind
                 (setf (gethash "failure_kind" ht) (string-downcase kind))
                 (when detail
                   (setf (gethash "failure_detail" ht) detail))))
             ;; What had been recorded when the error struck: for a compile
             ;; that failed on a warning, the cause itself.
             (let ((records unwound-records))
               (when records
                 (setf (gethash "warnings" ht) (length records)
                       (gethash "warning_details" ht)
                       (sanitize-for-json (%warning-details records))
                       (gethash "warning_records" ht) (coerce records 'vector))))
             (setf (gethash "message" ht)
                   (sanitize-for-json
                    (or saved-text
                        (ignore-errors (princ-to-string err))
                        (format nil "~A" (type-of err)))))
             (when (and (stringp compiler-stderr)
                        (plusp (length compiler-stderr)))
               (setf (gethash "compiler_output" ht)
                     (sanitize-for-json compiler-stderr)))
             (log-event :error "load-system-error" "system" system-name
                        "error" (or saved-text
                                    (ignore-errors (princ-to-string err))
                                    "unprintable error"))))
          (t
           (destructuring-bind
               (load-result warning-count warning-details
                &optional compiler-stderr warning-records)
               result-list
             (declare (ignore load-result compiler-stderr))
             (add-system-source ht source-file *project-root*)
             (setf (gethash "status" ht) "loaded")
             (setf (gethash "duration_ms" ht) elapsed-ms)
             (setf (gethash "forced" ht) force)
             (setf (gethash "clear_fasls" ht) clear-fasls)
             (setf (gethash "warnings" ht) warning-count)
             (when (plusp warning-count)
               (setf (gethash "warning_details" ht)
                     (sanitize-for-json warning-details)))
             (when warning-records
               (setf (gethash "warning_records" ht)
                     (coerce warning-records 'vector)))
             (log-event :info "load-system-complete" "system" system-name
                        "duration_ms" elapsed-ms "warnings" warning-count))))
        (when *auto-discovered-asd*
          (setf (gethash "auto_discovered_asd" ht) *auto-discovered-asd*))
        ;; What clear_fasls did, not only that it was asked: a request that
        ;; deleted nothing forced no recompilation, and the caller must be
        ;; able to see that.
        ;; Fasls a same-second edit made look current, deleted: the files this
        ;; load reached among them were compiled from source.
        (when same-second-deleted
          (setf (gethash "same_second_fasls_deleted" ht) same-second-deleted))
        (when (and clear-fasls fasls-deleted)
          (setf (gethash "fasls_deleted" ht) fasls-deleted)
          (when fasls-cleared-from
            (setf (gethash "fasls_cleared_from" ht) fasls-cleared-from)))
        ht))))
