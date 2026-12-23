;;;; src/test-runner/prove.lisp
;;;;
;;;; The prove backend.

(defpackage #:cl-mcp/src/test-runner/prove
  (:use #:cl)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht)
  (:import-from #:cl-mcp/src/log
                #:log-event)
  (:import-from #:cl-mcp/src/utils/bounded-stream
                #:bounded-output-string)
  (:import-from #:cl-mcp/src/test-runner/printing
                #:%printed
                #:%render-framework-report
                #:%source-text)
  (:import-from #:cl-mcp/src/test-runner/result
                #:%make-capture-stream
                #:*test-debug-output*
                #:make-failure-detail
                #:make-test-observations
                #:make-test-result
                #:record-test-observations)
  (:import-from #:cl-mcp/src/test-runner/protocol
                #:%call-with-framework-hook
                #:backend-run-system)
  (:import-from #:cl-mcp/src/test-runner/asdf-fallback
                #:run-asdf-fallback))

(in-package #:cl-mcp/src/test-runner/prove)

;;; ---------------------------------------------------------------------------
;;; Prove
;;;
;;; Resolve Prove symbols only when running its tests. The load-op for a
;;; (:test-file ...) component registers it, and load-source-op runs it.
;;; Run each file with PROVE.SUITE:*SUITE* bound to a suite that collects
;;; the file's assertions and each SUBTEST's composed report.
;;; ---------------------------------------------------------------------------

(defun %prove-symbol (package-name symbol-name)
  "Return prove's symbol SYMBOL-NAME in PACKAGE-NAME, or NIL when absent."
  (let ((package (find-package package-name)))
    (and package (find-symbol symbol-name package))))

(defun %prove-test-files (system-name)
  "Return SYSTEM-NAME's prove-asdf test-file components in declaration order,
or NIL when prove-asdf recorded none."
  (let ((table (%prove-symbol "PROVE.ASDF" "*SYSTEM-TEST-FILES*"))
        (system (asdf:find-system system-name nil)))
    (and table system (boundp table)
         (reverse (gethash system (symbol-value table))))))

(defun %prove-report-kind (report)
  "Classify a prove leaf REPORT as :PASSED, :FAILED, :SKIPPED or NIL (a comment)."
  (flet ((of-class-p (name)
           (let ((class (%prove-symbol "PROVE.REPORT" name)))
             (and class (typep report class)))))
    (cond ((of-class-p "SKIPPED-TEST-REPORT") :skipped)
          ((of-class-p "FAILED-TEST-REPORT") :failed)
          ((of-class-p "PASSED-TEST-REPORT") :passed))))

(defun %prove-leaf-reports (sections)
  "Collect each report vector in SECTIONS in file order. Expand each SUBTEST's
composed report into the assertions it holds."
  (let ((composed (%prove-symbol "PROVE.REPORT" "COMPOSED-TEST-REPORT"))
        (children (%prove-symbol "PROVE.REPORT" "CHILDREN"))
        (leaves '()))
    (labels ((walk (report)
               (if (and composed (typep report composed))
                   (map nil #'walk (slot-value report children))
                   (push report leaves))))
      (dolist (reports sections) (map nil #'walk reports)))
    (nreverse leaves)))

(defun %prove-slot (report name)
  "Return REPORT's prove slot NAME, or NIL when it has none or it is unbound."
  (let ((slot (%prove-symbol "PROVE.REPORT" name)))
    (and slot (slot-exists-p report slot) (slot-boundp report slot)
         (slot-value report slot))))

(defun %prove-failure-detail (report file-name index)
  "Build a failure detail for the failed prove REPORT, the INDEXth assertion of
the test file FILE-NAME."
  (let ((description (%prove-slot report "DESCRIPTION"))
         (got (%prove-slot report "GOT"))
         (expected (%prove-slot report "EXPECTED"))
         (got-form (%prove-slot report "GOT-FORM"))
         (notp (%prove-slot report "NOTP"))
         (errorp (let ((class (%prove-symbol "PROVE.REPORT" "ERROR-TEST-REPORT")))
                   (and class (typep report class)))))
    (make-failure-detail
     :test-name (format nil "~A: ~:[assertion ~D~;~:*~A~*~]" file-name description index)
     :description description
     :form got-form
     :values (list got expected)
     :reason (if (and errorp (typep got 'condition))
                 (format nil "raised ~A: ~A" (type-of got)
                         (or (ignore-errors (%printed got :escape nil)) "(unprintable)"))
                 (format nil "got ~A, expected ~:[~;not ~]~A"
                         (%source-text got) notp (%source-text expected))))))

(defun %prove-plan-mismatch (suite file)
  "Return the mismatch, if any, and whether this section's plan could be checked.
TEST-COUNT counts a SUBTEST once and ignores diagnostic reports. A NIL or
unspecified plan imposes no constraint. Missing counters are unknown."
  (flet ((read-counter (name)
           (let ((reader (%prove-symbol "PROVE.SUITE" name)))
             (if (and reader (fboundp reader))
                 (handler-case (funcall reader suite)
                   (unbound-slot () :unavailable))
                 :unavailable))))
    (let ((plan (read-counter "SUITE-PLAN")))
      (cond ((member plan '(nil :unspecified)) (values nil t))
            ((integerp plan)
             (let ((count (read-counter "TEST-COUNT")))
               (when (integerp count)
                 (values (unless (= plan count)
                           (make-ht "file" file "planned" plan "observed" count))
                         t))))))))

(defun %load-prove-file (file)
  "Run FILE as prove-asdf does, with circular printing only in its reporter."
  ;; ASDF warns that PREPARE-SOURCE-OP wasn't done yet when LOAD-SOURCE-OP
  ;; is performed directly. This warning says nothing about the tests.
  (handler-bind ((warning
                   (lambda (w)
                     (when (search "just-done stamp"
                                   (or (ignore-errors (%printed w :escape nil)) ""))
                       (muffle-warning w)))))
    (%call-with-framework-hook (%prove-symbol "PROVE.REPORTER" "FORMAT-REPORT")
                               #'%render-framework-report
                               (lambda () (asdf:perform 'asdf:load-source-op file)))))

(defun %load-prove-sections (file suite-var finish-section)
  "Call FINISH-SECTION before each top-level PLAN resets the suite and once
at end of FILE, including on error. FINALIZE prints the results but does not
reset them. A SUBTEST binds its own suite and contributes one outer result."
  (let ((suite (symbol-value suite-var)))
    (flet ((start-plan (next count)
             (when (eq suite (symbol-value suite-var))
               (funcall finish-section))
             (funcall next count)))
      (unwind-protect
           (%call-with-framework-hook (%prove-symbol "PROVE.SUITE" "PLAN")
                                      #'start-plan
                                      (lambda () (%load-prove-file file)))
        (funcall finish-section)))))

(defun run-prove-tests (system-name)
  "Run SYSTEM-NAME's prove test files and return structured results: one count
per assertion, SUBTESTs expanded, and a failure detail for each failed one.

Falls back to RUN-ASDF-FALLBACK when prove-asdf recorded no test file for the
system -- a system that runs prove some other way from its test-op."
  (log-event :info "test.runner" "framework" "prove" "system" system-name)
  (let ((files (%prove-test-files system-name))
        (suite-var (%prove-symbol "PROVE.SUITE" "*SUITE*"))
        (suite-class (%prove-symbol "PROVE.SUITE" "SUITE"))
        (reports-fn (%prove-symbol "PROVE.SUITE" "REPORTS"))
        (output-var (%prove-symbol "PROVE.OUTPUT" "*TEST-RESULT-OUTPUT*"))
        (color-var (%prove-symbol "PROVE.COLOR" "*ENABLE-COLORS*")))
    (unless (and files suite-var suite-class reports-fn output-var)
      (log-event :warn "test.runner" "message"
                 "No prove-asdf test files recorded; using ASDF fallback"
                 "system" system-name)
      (return-from run-prove-tests (run-asdf-fallback system-name)))
    (let ((output (%make-capture-stream))
          (error-output (%make-capture-stream))
          (debug-stream (%make-capture-stream))
          (start-time (get-internal-real-time))
          (passed 0) (failed 0) (pending 0)
          (observations (make-test-observations :bodies nil))
          (plans-known-p t)
          (mismatches '())
          (failures '()))
      (dolist (file files)
        (let ((suite (make-instance suite-class))
              (file-name (enough-namestring
                          (asdf:component-pathname file)
                          (asdf:system-source-directory (asdf:component-system file))))
              (failed-before failed)
              (sections nil)
              (checks 0)
              (reasons nil))
          (handler-case
              (progv (list* suite-var output-var (when color-var (list color-var)))
                  (list suite output nil)
                (let ((*standard-output* output)
                      (*error-output* error-output)
                      (*test-debug-output* debug-stream))
                  (%load-prove-sections
                   file suite-var
                   (lambda ()
                     ;; PLAN replaces the reports vector. Keep the old one for
                     ;; file-wide assertion numbering and partial skips.
                     (push (funcall reports-fn suite) sections)
                     (multiple-value-bind (mismatch known-p)
                         (%prove-plan-mismatch suite file-name)
                       (unless known-p (setf plans-known-p nil))
                       (when mismatch (push mismatch mismatches)))))))
            ;; The file itself failed -- a reader error, an error between
            ;; assertions.  What ran before it still counts.
            (error (c)
              (incf failed)
              (push (make-failure-detail
                     :test-name file-name
                     :reason (format nil "the test file signalled ~A: ~A" (type-of c)
                                     (or (ignore-errors (%printed c :escape nil))
                                         "(unprintable)")))
                    failures)))
          (loop for report in (%prove-leaf-reports (nreverse sections))
                for index from 1
                do (case (%prove-report-kind report)
                     (:passed (incf passed) (incf checks))
                     (:skipped
                      (incf pending)
                      (push (or (%prove-slot report "DESCRIPTION") "(no reason given)")
                            reasons))
                     (:failed
                      (incf failed)
                      (incf checks)
                      (push (%prove-failure-detail report file-name index) failures))))
          (record-test-observations observations file-name checks (nreverse reasons)
                                    (> failed failed-before))))
      (let ((ht (make-test-result
                 :passed passed :failed failed :pending pending
                 :failed-tests (nreverse failures)
                 :framework :prove :observations observations
                 :duration (round (* 1000 (/ (- (get-internal-real-time) start-time)
                                             internal-time-units-per-second))))))
        (when plans-known-p
          (setf (gethash "plan_mismatch_count" ht) (length mismatches)))
        (when mismatches
          (setf (gethash "plan_mismatches" ht) (coerce (nreverse mismatches) 'vector)))
        (let ((stdout (bounded-output-string output))
              (stderr (bounded-output-string error-output))
              (debug-output (bounded-output-string debug-stream)))
          (when (plusp (length stdout)) (setf (gethash "stdout" ht) stdout))
          (when (plusp (length stderr)) (setf (gethash "stderr" ht) stderr))
          (when (plusp (length debug-output))
            (setf (gethash "debug_output" ht) debug-output)))
        ht))))

(defmethod backend-run-system ((framework (eql :prove)) system-name)
  (run-prove-tests system-name))
