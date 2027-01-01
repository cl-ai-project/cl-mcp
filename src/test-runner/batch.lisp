;;;; src/test-runner/batch.lisp --- One reload and deadline for several test systems.

(defpackage #:cl-mcp/src/test-runner/batch
  (:use #:cl)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/test-runner-core
                #:%resolve-framework #:%run-loaded-tests #:call-with-test-run-deadline
                #:make-load-failure-result #:make-timeout-result)
  (:import-from #:cl-mcp/src/test-runner/result #:make-test-result #:make-failure-detail)
  (:import-from #:cl-mcp/src/utils/sanitize #:sanitize-error-message)
  (:import-from #:cl-mcp/src/test-runner/protocol #:%call-with-framework-hook)
  (:import-from #:cl-mcp/src/test-runner/reload #:load-test-systems #:*load-lock-wrapper*)
  (:import-from #:cl-mcp/src/tools/helpers
                #:arg-validation-error #:make-ht #:text-content)
  (:import-from #:cl-mcp/src/tools/response-builders
                #:build-run-tests-response #:%test-budget-left
                #:%clip-failure-field #:%copy-observation-counts)
  (:import-from #:cl-mcp/src/object-registry #:register-object #:+max-registry-size+)
  (:import-from #:cl-mcp/src/utils/project-files
                #:registered-system-source #:add-system-source)
  (:import-from #:cl-mcp/src/utils/deadline #:elapsed-milliseconds)
  (:import-from #:cl-mcp/src/wire/framing #:+max-json-line-bytes+)
  (:export #:validate-test-targets #:run-test-batch))

(in-package #:cl-mcp/src/test-runner/batch)

(declaim (optimize (debug 3) (safety 3)))

(defun validate-test-targets (args)
  "Require a single system or a batch of distinct whole systems before dispatch."
  (flet ((reject (message)
           (error 'arg-validation-error :arg-name "systems" :message message))
         (present (key)
           (and args (nth-value 1 (gethash key args)))))
    (cond
      ((present "systems")
       (when (or (present "system") (present "test") (present "tests")
                 (gethash "clean" args) (gethash "discover_only" args))
         (reject "Use systems without system, test, tests, clean=true or discover_only=true."))
       (let ((systems (gethash "systems" args)))
         (unless (and (or (listp systems) (and (vectorp systems) (not (stringp systems))))
                      (<= 1 (length systems) 128)
                      (every (lambda (name)
                               (and (stringp name)
                                    (plusp (length (string-trim '(#\Space #\Tab #\Newline
                                                                  #\Return) name)))))
                             systems))
           (reject "systems must contain 1 to 128 nonblank system names."))
         (unless (= (length systems) (length (remove-duplicates systems :test #'equal)))
           (reject "systems must contain distinct system names."))
         (when (> (reduce #'+ systems :key #'length) 65536)
           (reject "systems names must fit in 65536 characters in total."))))
      ((not (and args (gethash "system" args)))
       (error 'arg-validation-error :arg-name "system"
              :message "system is required unless systems is provided.")))))

(defun %clip-batch-summary-p (summary)
  "Long diagnostics keep their first 400 and last 600 characters in text."
  (> (length summary) 1000))

(defun %batch-row (name raw count)
  "Render RAW once. Budget for JSON escaping, structuredContent and the summary.
Keep counts and a handle even when every system produces a huge report."
  ;; A regular report can register 30 indexed failures, ten cut details,
  ;; the remaining failures, auxiliary lists and a report handle. Reserve
  ;; 64 slots each, or keep one handle per row in a large batch. Otherwise
  ;; later reports can evict the very IDs this response is returning.
  (let* ((detail-ids (<= (* 64 count) +max-registry-size+))
         (report (build-run-tests-response raw :retain-objects detail-ids))
         (summary (gethash "text" (aref (gethash "content" report) 0)))
         (row-id (or (gethash "report_object_id" report)
                     (when (or (not detail-ids)
                               (and (not (equal "pass" (gethash "verdict" report)))
                                    (%clip-batch-summary-p summary)))
                       (register-object raw))))
         (budget (floor +max-json-line-bytes+ (* 24 count))))
    (remhash "content" report)
    (remhash "debug_output" report)
    (setf (gethash "system" report) name
          (gethash "summary" report) summary)
    (when row-id (setf (gethash "report_object_id" report) row-id))
    (if (minusp (%test-budget-left report budget))
        (let* ((id (or row-id (register-object report)))
               (small (make-ht "system" name "report_object_id" id
                               "summary" (format nil "~A~%Full report [object-id: ~A]"
                                                 (%clip-failure-field summary 1500) id))))
          (dolist (key '("verdict" "passed" "failed" "pending" "duration_ms" "framework"
                         "success" "counts_available" "asd_location"))
            (multiple-value-bind (value present) (gethash key report)
              (when present (setf (gethash key small) value))))
          (%copy-observation-counts report small)
          small)
        report)))

(defun %batch-report (rows start timed-out)
  "Only an unqualified pass for each requested system makes the batch pass."
  (let* ((verdict (cond (timed-out "timeout")
                        ((every (lambda (row) (equal "pass" (gethash "verdict" row))) rows)
                         "pass")
                        (t "fail")))
         (text (with-output-to-string (stream)
                 (format stream "~:@(~A~) (~D system~:P)~%" verdict (length rows))
                 (loop for row across rows
                       do (format stream "~A  ~A~@[ [object-id: ~A]~]  ~
                                   (~D passed, ~D failed, ~D pending)~%"
                                  (gethash "system" row) (gethash "verdict" row)
                                  (gethash "report_object_id" row)
                                  (gethash "passed" row) (gethash "failed" row)
                                  (gethash "pending" row))
                          (unless (equal "pass" (gethash "verdict" row))
                            (let ((summary (gethash "summary" row)))
                              (if (%clip-batch-summary-p summary)
                                  (format stream "~A~%[See results or inspect the row ID.]~%~A~%"
                                          (subseq summary 0 400)
                                          (subseq summary (- (length summary) 600)))
                                  (write-line summary stream))))))))
    (flet ((total (key) (loop for row across rows sum (gethash key row))))
      (make-ht "content" (text-content text) "results" rows "verdict" verdict
               "passed" (total "passed") "failed" (total "failed") "pending" (total "pending")
               "duration_ms" (elapsed-milliseconds start)))))

(defun %runner-failure (condition)
  "Describe a suite whose runner exited without a regular test report."
  (make-test-result
   :framework :runner-error :passed 0 :failed 1 :pending 0 :duration 0
   :failed-tests
   (vector (make-failure-detail :test-name "TEST-RUNNER"
                                :reason (sanitize-error-message condition)))))

(defun %finish-batch (names finished active phase status value leaked start)
  "Deliver every published result, even after a nonlocal thread exit.
An interrupt between suites belongs to the next unfinished system. If the
last result was already published, the batch won the race with the timer."
  (let* ((count (length names))
         (current (and (< (length finished) count)
                       (if (assoc active finished :test #'equal)
                           (find-if-not (lambda (name) (assoc name finished :test #'equal))
                                        names)
                           active)))
         (timed-out (and current (eq status :timeout))))
    (labels ((interrupted (name)
               (ecase status
                 (:timeout (make-timeout-result value :thread-leaked leaked))
                 (:error
                  (if (eq phase :loading)
                      (make-load-failure-result name value)
                      (%runner-failure value)))))
             (row (name)
               (let ((raw (cdr (assoc name finished :test #'equal))))
                 (cond (raw (%batch-row name raw count))
                       ((equal name current)
                        (%batch-row name (interrupted name) count))
                       (t
                        (make-ht "system" name "verdict" "not-run" "passed" 0 "failed" 0
                                 "pending" 0 "duration_ms" 0
                                 "summary" (if timed-out
                                               "The batch timed out before this suite ran."
                                               "The batch stopped before this suite ran.")))))))
      (%batch-report (map 'vector #'row names) start timed-out))))

(defun %run-prepared-system (name framework session)
  "Reuse the reload only for the framework's load, never for a Rove test
body. Leaving that session active through a suite can hide systems it
defines on disk. Preserve Rove's own dispatch and application methods."
  (let ((backend (%resolve-framework name framework)))
    (flet ((run () (%run-loaded-tests name backend nil nil nil)))
      (case backend
        (:rove
         ;; Rove loads its target again, directly or via Quicklisp. Only
         ;; share the first ordinary load of that target on this thread.
         (%call-with-framework-hook
          'asdf:load-system
          (lambda (next target &rest options)
            (if (and session (equal name target) (not (getf options :force)))
                (let ((asdf/session:*asdf-session* (shiftf session nil)))
                  (apply next target options))
                (apply next target options)))
          #'run))
        ((:fiveam :prove) (run))
        (otherwise
         ;; ASDF:TEST-SYSTEM creates a session of its own. Seed only loads
         ;; so a test-op in one run cannot mark a later suite's test-op done.
         (asdf/session:with-asdf-session (:override t)
           (let ((visited (asdf/session:visited-actions asdf/session:*asdf-session*)))
             (maphash (lambda (action status)
                        (when (and (typep (asdf/action:action-operation action) 'asdf:load-op)
                                   (asdf/plan:status-done-p status))
                          (setf (gethash action visited) status)))
                      (asdf/session:visited-actions session)))
           (run)))))))

(defun run-test-batch (systems framework seconds &key (load-wrapper #'funcall))
  "Reload SYSTEMS together under LOAD-WRAPPER, then run them in caller order.
SECONDS covers all loads and suites. The caller can take the last complete
reports even if the deadline cannot stop the thread running a suite."
  (let* ((names (coerce systems 'list))
         (start (get-internal-real-time))
         (root *project-root*)
         (lock (sb-thread:make-mutex :name "test batch progress"))
         (phase :loading)
         (active (first names))
         (completed nil)
         (stopped nil))
    (labels ((publish (name raw)
               (sb-thread:with-mutex (lock)
                 (push (cons name raw) completed)))
             (failed (name error)
               (publish name (make-load-failure-result name error)))
             (execute ()
               (let ((ready nil)
                     (entered nil))
                 (flet ((starting (name &optional (stage :loading))
                          (sb-thread:with-mutex (lock)
                            (when stopped (return-from execute))
                            (setf active name phase stage)))
                        (loaded (name session)
                          (push (list name (registered-system-source name) session) ready)))
                   (handler-case
                       (funcall load-wrapper
                                (lambda ()
                                  (setf entered t)
                                  (load-test-systems names #'starting #'loaded #'failed)))
                     ;; The wait for the load lock itself can fail.
                     (simple-error (e)
                       (when entered (error e))
                       (dolist (name names) (failed name e))
                       (return-from execute)))
                   ;; A suite can itself call RUN-TESTS. Serialize that load
                   ;; too, without holding the lock across test execution.
                   (let ((*load-lock-wrapper* load-wrapper))
                     (loop for (name source session) in (nreverse ready)
                           do (starting name :testing)
                              ;; Defer the deadline throw between the suite's
                              ;; return and publication, never during the suite.
                              (sb-sys:without-interrupts
                                (publish name
                                         (sb-sys:with-local-interrupts
                                           (handler-case
                                               (add-system-source
                                                (%run-prepared-system name framework session)
                                                source root)
                                             (error (e) (%runner-failure e))))))))))))
      (multiple-value-bind (value status leaked)
          (call-with-test-run-deadline #'execute seconds)
        ;; The list grows only by PUSH. No test code or formatting runs
        ;; under the progress lock and a leaked thread cannot change these rows.
        (multiple-value-bind (finished current stage)
            (sb-thread:with-mutex (lock)
              (setf stopped t)
              (values completed active phase))
          (%finish-batch names finished current stage status value leaked start))))))
