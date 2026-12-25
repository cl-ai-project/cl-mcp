;;;; src/test-runner/result.lisp
;;;;
;;;; Output capture, test result and failure-detail tables, and the results for runs that never ran.

(defpackage #:cl-mcp/src/test-runner/result
  (:use #:cl)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht
                #:transient-error)
  (:import-from #:cl-mcp/src/utils/paths
                #:normalize-path-for-display)
  (:import-from #:cl-mcp/src/utils/fasls
                #:registered-fasl-sources)
  (:import-from #:cl-mcp/src/warning-records
                #:load-failure-hint)
  (:import-from #:cl-mcp/src/utils/bounded-stream
                #:make-bounded-output-stream)
  (:import-from #:cl-mcp/src/test-runner/printing
                #:%printed
                #:%source-text)
  (:export #:%erring-file-text
           #:%format-load-error
           #:%make-capture-stream
           #:%test-name-package
           #:*max-test-output-length*
           #:*test-debug-output*
           #:make-failure-detail
           #:make-load-failure-result
           #:make-resolution-failure-result
           #:make-test-result
           #:%test-id
           #:make-test-observations
           #:record-test-observations
           #:make-timeout-result
           #:test-resolution-error
           #:test-system-compile-failed
           #:test-system-load-failed
           #:test-system-not-found))

(in-package #:cl-mcp/src/test-runner/result)

(defvar *test-debug-output* (make-broadcast-stream)
  "Stream for intentional debug output during test execution.
Test code can write to this stream via (format cl-mcp/src/test-runner-core:*test-debug-output* ...).
Output is captured and included in the run-tests response content text.
Outside of test execution, this is a broadcast-stream (output discarded).")

(defvar *max-test-output-length* 50000
  "Maximum characters for stdout/stderr captured during test execution.
Matches *default-max-output-length* from repl-core.")

(defun %make-capture-stream (&key tail)
  "Return a stream for capturing test output, bounded by
*MAX-TEST-OUTPUT-LENGTH*.

Bounded while writing rather than truncated afterwards: a STRING-OUTPUT-STREAM
holds everything the suite produced, so the limit governed what was reported
while the heap paid for the rest.  Measured, a suite emitting 40 million
characters cost 367 MB to report 50 KB of it, and under a smaller dynamic
space the run died with HEAP-EXHAUSTED-ERROR while materializing the string --
in a fifth of a second, so the run deadline was no protection.

With TAIL, the stream also keeps the last TAIL characters written: the bounded
text is the head of the output, and a runner prints its verdict last."
  (make-bounded-output-stream *max-test-output-length* :tail tail))

;;; ---------------------------------------------------------------------------
;;; Unified Result Format
;;; ---------------------------------------------------------------------------

(defun %test-id (name &optional (package (and (symbolp name) (symbol-package name))))
  "Write a reusable test selector, escaping each part independently.
A Rove suite can register a symbol imported from a different package."
  (flet ((token (text)
           (with-standard-io-syntax
             (write-to-string (make-symbol text) :gensym nil :readably nil))))
    (let ((text (if (symbolp name) (symbol-name name) (princ-to-string name))))
      (cond ((null package) text)
            ((eq package (find-package '#:keyword)) (concatenate 'string ":" (token text)))
            (t (concatenate 'string (token (package-name package)) "::" (token text)))))))

(defstruct test-observations
  "Evidence from a completed run. NIL bodies means body entry cannot be observed."
  (bodies 0)
  (assertions 0)
  (skips 0)
  (partial 0)
  (empty nil)
  (skipped nil))

;; DEFSTRUCT has no per-slot docstring syntax. Document each slot's reader.
(setf (documentation 'test-observations-bodies 'function)
      "Number of outer test bodies entered, or NIL when entry cannot be observed."
      (documentation 'test-observations-assertions 'function)
      "Number of passing and failing assertions, excluding skips and errors outside checks."
      (documentation 'test-observations-skips 'function)
      "Number of individual skips, including tests skipped for unmet dependencies."
      (documentation 'test-observations-partial 'function)
      "Number of tests or Prove files that recorded both assertions and skips."
      (documentation 'test-observations-empty 'function)
      "Names of successful bodies with no assertions or skips, in reverse observation order."
      (documentation 'test-observations-skipped 'function)
      "Tests or files with skips, their outcomes and reasons, in reverse observation order.")

(defun record-test-observations (observations name checks reasons failed-p
                                 &key (entries 1) package)
  "Record one named test or Prove file and return :PASSED, :FAILED or :PENDING.
CHECKS counts passed and failed assertions. An error can fail a test before
any check. ENTRIES excludes dependency skips and bare assertions. PACKAGE
identifies the defining suite when NAME is imported from another package."
  (let ((owner (or package (and (symbolp name) (symbol-package name))))
        (status (cond (failed-p :failed)
                      ((and reasons (zerop checks)) :pending)
                      (t :passed))))
    (incf (test-observations-assertions observations) checks)
    (when (test-observations-bodies observations)
      (incf (test-observations-bodies observations) entries)
      (when (and (plusp entries) (zerop checks) (null reasons) (not failed-p))
        (push (%test-id name owner) (test-observations-empty observations))))
    (when reasons
      (let ((skip (make-ht "test_name" (princ-to-string name)
                           "status" (string-downcase status)
                           "reasons" (coerce reasons 'vector))))
        (when (symbolp name)
          (setf (gethash "test_id" skip) (%test-id name owner)))
        (incf (test-observations-skips observations) (length reasons))
        (when (plusp checks)
          (incf (test-observations-partial observations))
          (setf (gethash "partial" skip) t))
        (push skip (test-observations-skipped observations))))
    status))

(defun %attach-test-observations (report observations)
  "Add totals before any of the supporting lists are shortened for display."
  (let ((bodies (test-observations-bodies observations))
        (empty (test-observations-empty observations))
        (skipped (test-observations-skipped observations)))
    (setf (gethash "assertions_observed" report) (test-observations-assertions observations)
          (gethash "skips_observed" report) (test-observations-skips observations)
          (gethash "partial_skips" report) (test-observations-partial observations))
    (when bodies
      (setf (gethash "test_bodies_entered" report) bodies
            (gethash "empty_test_count" report) (length empty))
      (when empty
        (setf (gethash "empty_tests" report) (coerce (reverse empty) 'vector))))
    (when skipped
      (setf (gethash "skipped_tests" report) (coerce (reverse skipped) 'vector)))))

(defun make-test-result (&key passed failed pending passed-tests failed-tests
                           skipped-tests observations framework duration)
  "Create a unified test result hash table.
SKIPPED-TESTS, when non-empty, becomes skipped_tests: one {test_name, reasons}
per test that skipped anything, whether it passed or checked nothing."
  (let* ((normalized-failed-tests (if (vectorp failed-tests)
                                      failed-tests
                                      (coerce (or failed-tests '()) 'vector)))
         (ht (make-ht "passed" (or passed 0)
                      "failed" (or failed 0)
                      "framework" (string-downcase (symbol-name framework))
                      "failed_tests" normalized-failed-tests
                      "duration_ms" (or duration 0))))
    (when pending
      (setf (gethash "pending" ht) pending))
    (when passed-tests
      (setf (gethash "passed_tests" ht) (coerce passed-tests 'vector)))
    (when skipped-tests
      (setf (gethash "skipped_tests" ht) (coerce skipped-tests 'vector)))
    (when observations
      (%attach-test-observations ht observations))
    ht))

(defun %test-name-package (name)
  "Return the home package of NAME, a test's name, or NIL when it has none.
That is usually the package the test's assertions were read in; a name
interned elsewhere, by a macro or an import, leaves them as they were.  The
KEYWORD package is never returned: printed from it, every symbol, CL:= among
them, would come out qualified."
  (let ((package (and name (symbolp name) (symbol-package name))))
    (and package
         (not (eq package (find-package '#:keyword)))
         package)))

(defun make-failure-detail (&key test-name description form values reason source package)
  "Create a failure detail hash table.

FORM and VALUES are the assertion's own Lisp objects, never text a caller
rendered first, and both are printed here with %SOURCE-TEXT so the report
shows them as they are written in source.

Keep a symbol's exact name in test_name. Use the defining PACKAGE for
package and test_id, falling back to the symbol's home. Two Rove suites can
define different tests on the same imported symbol.

PACKAGE, when the caller knows it, is the package the test was written in, and
everything printed here -- FORM, VALUES and a REASON that is not yet a string
-- is printed as that package reads it.  Printed from whatever package the
runner happened to be in, a test's own local came out as PKG::NAME, which is
not how the assertion is written.  A DESCRIPTION arrives as text the framework
already rendered, so a default one (Rove's \"Expect ... to be true.\") keeps
the qualification it was given.

FORM in particular is not special-cased on being a string.  Rove records the
quoted form a user wrote, so `(ng \"truthy\")' -- which fails, a string being
true -- records the string \"truthy\" itself, and passing a string straight
through as already-rendered text would print it as the bare symbol-looking
`truthy'.  That is the very confusion between a string and a symbol printing
the same characters that this function exists to avoid, and a failed
comparison is exactly where it matters."
  (let* ((*package* (if (packagep package) package *package*))
         (symbol (and (symbolp test-name) test-name))
         (owner (or (and (packagep package) package) (and symbol (symbol-package symbol))))
         (name (cond (symbol (symbol-name symbol))
                     ((stringp test-name) test-name)
                     (t (princ-to-string test-name))))
         (ht (make-ht "test_name" name)))
    (when (and test-name owner (package-name owner))
      (setf (gethash "package" ht) (package-name owner)
            (gethash "test_id" ht) (%test-id name owner)))
    (when description
      (setf (gethash "description" ht) description))
    (when form
      (setf (gethash "form" ht) (%source-text form)))
    (when values
      (setf (gethash "values" ht)
            (coerce (mapcar #'%source-text values) 'vector)))
    (when reason
      (setf (gethash "reason" ht)
            (typecase reason
              (string reason)
              ;; A condition's report alone hides what was signalled -- unless
              ;; it names the class itself, as SBCL's arithmetic errors do.
              (condition
               ;; On one line: SBCL's pretty-printed reports otherwise break
               ;; flush left under the "Error: " they follow.
               (let ((report (let ((*print-pretty* nil)) (%printed reason :escape nil))))
                 (if (search (symbol-name (type-of reason)) report :test #'char-equal)
                     report
                     (format nil "~S: ~A" (type-of reason) report))))
              (t (%printed reason :escape nil)))))
    (when source
      (setf (gethash "source" ht)
            (if (listp source)
                (make-ht "file" (first source)
                         "line" (second source))
                (princ-to-string source))))
    ht))

(define-condition test-resolution-error (error)
  ((system-name :initarg :system-name :initform nil
                :reader test-resolution-error-system-name)
   (detail :initarg :detail :initform "could not resolve the requested test(s)"
           :reader test-resolution-error-detail)
   (available :initarg :available :initform nil
              :reader test-resolution-error-available)
   (hint :initarg :hint :initform nil
         :reader test-resolution-error-hint))
  (:report (lambda (condition stream)
             (format stream "~A~@[~%Hint: ~A~]"
                     (test-resolution-error-detail condition)
                     (test-resolution-error-hint condition))))
  (:documentation "Signaled when run-tests cannot resolve the requested test
target: no FiveAM suite matches the system, or a test name cannot be resolved
to a loaded test.  run-tests catches this and converts it via
MAKE-RESOLUTION-FAILURE-RESULT into a structured :unresolved result, so callers
(especially AI agents) get a machine-readable category and recovery hint
instead of an opaque RPC-level error.  Framework-internal bugs and environment
errors are NOT signaled this way; they propagate so real failures stay visible."))

(defparameter *load-error-tail-max-lines* 40
  "Maximum number of trailing stderr lines attached to a test-system load failure.")

(defparameter *load-error-tail-max-chars* 4000
  "Maximum total characters of trailing stderr attached to a test-system load failure.")

(defun %tail-lines (text max-lines max-chars)
  "Return the last MAX-LINES lines of TEXT, capped at MAX-CHARS characters.
Returns NIL when TEXT is empty or contains only whitespace. Used to
extract the most actionable portion of captured compiler output for
inclusion in load-failure error messages."
  (let ((trimmed (string-trim '(#\Space #\Tab #\Newline #\Return) (or text ""))))
    (when (plusp (length trimmed))
      (let* ((lines (uiop:split-string trimmed :separator '(#\Newline)))
             (n (length lines))
             (start (max 0 (- n max-lines)))
             (tail (subseq lines start))
             (joined (format nil "~{~A~^~%~}" tail)))
        (if (> (length joined) max-chars)
            (let ((cut (max 0 (- (length joined) max-chars))))
              (format nil "... (truncated)~%~A" (subseq joined cut)))
            joined)))))

(define-condition test-system-not-found (simple-error) ()
  (:documentation "RUN-TESTS was given a system ASDF cannot find, and no .asd
of that name was found under the project root either.  A SIMPLE-ERROR, so
RUN-TESTS reports it as a load failure; its own type, so that report does not
send the caller to replace a worker that is fine."))

(define-condition test-system-compile-failed (simple-error)
  ((records :initarg :records :initform '() :reader test-system-compile-failed-records))
  (:documentation "ASDF refused a file of the test system because it did not
compile: an error, or a full WARNING.  RECORDS are those warnings as
load-system's warning records (%WARNING-RECORD-TABLES), each with its place,
and empty when only an error failed it.  Its own type, so the load failure sends
the caller to the file rather than to a fresh worker."))

(defun %erring-file-text (erring-file)
  "Return \"while compiling FILE\" or \"while loading FILE\" for ERRING-FILE, a
(VERB PATHNAME) %ENSURE-SYSTEM-LOADED recorded, or NIL.  A FASL being loaded is
named by the source it was compiled from, when a registered system has it."
  (when erring-file
    (destructuring-bind (verb pathname) erring-file
      (let ((source (or (and (equal verb "loading")
                             ;; Never over the load's own error.
                             (ignore-errors
                              (gethash (namestring pathname) (registered-fasl-sources))))
                        pathname)))
        (format nil "while ~A ~A" verb (or (normalize-path-for-display source)
                                           (namestring source)))))))

(define-condition test-system-load-failed (simple-error)
  ((kind :initarg :kind :initform nil :reader test-system-load-failed-kind)
   (detail :initarg :detail :initform nil :reader test-system-load-failed-detail))
  (:documentation "Loading the test system stopped on an error a fresh worker
would meet again, with a cause of its own (LOAD-FAILURE-KIND): KIND is
:MISSING-DEPENDENCY, DETAIL then the system's name, or :DEFCONSTANT.  Its own
type, so the load failure names that cause rather than sending the caller to
replace a worker that is fine."))

(defun %format-load-error (system-name condition stderr &optional where)
  "Format a test-system load-failure message.
WHERE, when given, says which file was compiling or loading when CONDITION
was signalled (\"while compiling tests/item-test.lisp\").
When STDERR contains captured compiler output, the tail of it is
appended under a 'Compiler output (most recent):' header so the user
can see the underlying reason (e.g., SBCL package-variance warnings)
instead of just an opaque COMPILE-FILE-ERROR.
Shows the condition type explicitly to aid root-cause diagnosis."
  (let ((tail (%tail-lines stderr *load-error-tail-max-lines*
                           *load-error-tail-max-chars*))
        (ctype (type-of condition))
        (cmsg (or (ignore-errors (princ-to-string condition))
                  "unprintable condition")))
    (if tail
        (format nil
                "Failed to load test system ~A:~%  [~A] ~A~@[~%  ~A~]~%~%Compiler output ~
                 (most recent):~%~A"
                system-name ctype cmsg where tail)
        (format nil "Failed to load test system ~A:~%  [~A] ~A~@[~%  ~A~]"
                system-name ctype cmsg where))))

(defun make-load-failure-result (system-name condition)
  "Convert a test-system load failure into a structured test-result so
RUN-TESTS returns a normal MCP response (failed:1 with a synthetic
SYSTEM-LOAD entry) instead of letting the condition propagate as an
opaque RPC-level error.  Mirrors the timeout pattern used by
%handle-run-tests in worker/handlers.lisp.
A file refused for a warning (TEST-SYSTEM-COMPILE-FAILED) also gives the result
\"warning_records\": those warnings, each with its place, as load-system reports
them."
  (let* ((records (and (typep condition 'test-system-compile-failed)
                       (test-system-compile-failed-records condition)))
         (result
           (make-test-result
            :passed 0
            :failed 1
            :pending 0
            :framework :load-error
            :duration 0
            :failed-tests
            (vector
             (make-failure-detail
              :test-name "SYSTEM-LOAD"
              :description (format nil "Could not load test system ~A" system-name)
              :reason
              (let ((text (or (ignore-errors (princ-to-string condition))
                              "unprintable condition")))
                ;; The hint is withheld for a failure that left the image intact
                ;; -- a concurrent load still holding the ASDF lock, say.  There
                ;; it is actively harmful: following it aborts work about to
                ;; finish, and such a condition carries its own, correct advice.
                (cond
                  ((typep condition 'transient-error) text)
                  ;; Nothing is wrong with the worker: the name is unknown.
                  ((typep condition 'test-system-not-found)
                   (format nil "~A~%~%~A" text
                           (load-failure-hint :missing-system "run-tests" system-name)))
                  ;; Nothing in the file is wrong: the worker still exports what
                  ;; the file no longer declares, and only a fresh worker cures
                  ;; that.
                  ((and records
                        (every (lambda (record)
                                 (equal "SB-INT:PACKAGE-AT-VARIANCE"
                                        (gethash "class" record)))
                               records))
                   (format nil "~A~%~%~A" text (load-failure-hint :variance "run-tests")))
                  ;; A cause a fresh worker meets again: a dependency ASDF cannot
                  ;; find, a constant given a value not EQL to its own.
                  ((typep condition 'test-system-load-failed)
                   (format nil "~A~%~%~A" text
                           (load-failure-hint (test-system-load-failed-kind condition)
                                              "run-tests"
                                              (test-system-load-failed-detail condition))))
                  ;; The warning is the cause, and a fresh worker would meet it
                  ;; again -- unless it is about what this worker holds.
                  (records
                   (format nil "~A~%~%Hint: fix the warning~P ASDF refused the file ~
                                for, listed under Warnings below, and any error in the ~
                                compiler output above, and run the tests again. A ~
                                warning about a definition this worker already holds ~
                                -- a structure's layout, say -- needs a fresh worker ~
                                instead: pool-kill-worker, then run-tests."
                           text (length records)))
                  ;; FiveAM's own error for a def-suite :in a suite not defined
                  ;; yet: a load-order mistake in the project, not a broken worker.
                  ((search "Unknown suite" text)
                   (format nil "~A~%~%Hint: a (def-suite NAME :in PARENT) loaded before ~
                                the file that defines PARENT. Make that file load first: ~
                                in a package-inferred system add (:import-from <the ~
                                package of PARENT's file>) to the defpackage of the file ~
                                with the :in; otherwise put PARENT's file earlier in the ~
                                .asd's components."
                           text))
                  ;; An error failed the compile, and nothing is wrong with the
                  ;; worker: a fresh one would meet the same file.
                  ((typep condition 'test-system-compile-failed)
                   (format nil "~A~%~%Hint: the file did not compile. The compiler ~
                                output above is its last lines only; the cause may be ~
                                earlier in it. Fix the file and run the tests again."
                           text))
                  (t
                   (format nil "~A~%~%~A" text (load-failure-hint nil "run-tests"))))))))))
    (when records
      (setf (gethash "warning_records" result) (coerce records 'vector)))
    result))

(defun make-resolution-failure-result (condition &optional requested-system)
  "Convert a TEST-RESOLUTION-ERROR into a structured test-result so RUN-TESTS
returns a normal MCP response (framework :unresolved, failed:1 with a synthetic
TEST-RESOLUTION entry) instead of letting the condition propagate as an opaque
RPC-level error.  Mirrors MAKE-LOAD-FAILURE-RESULT for load failures so every
run-tests outcome is a machine-readable structured hash, and the same
representation covers both Rove and FiveAM target-resolution failures."
  (let* ((system-name (or (test-resolution-error-system-name condition) requested-system))
         (detail (test-resolution-error-detail condition))
         (hint (test-resolution-error-hint condition))
         (available (test-resolution-error-available condition))
         (result
           (make-test-result
            :passed 0 :failed 1 :pending 0 :framework :unresolved :duration 0
            :failed-tests
            (vector
             (make-failure-detail
              :test-name "TEST-RESOLUTION"
              :description (if system-name
                               (format nil "Could not resolve tests for ~A" system-name)
                               "Could not resolve the requested test(s)")
              :reason (if hint
                          (format nil "~A~%~%Hint: ~A" detail hint)
                          detail))))))
    (when available
      (setf (gethash "available_tests" result) available))
    result))

(defun make-timeout-result (seconds &key thread-leaked)
  "Build the structured result for a test run that hit its SECONDS deadline.
Returned in place of a test result so the caller always gets a
machine-readable hash-table (failed:1, framework \"timeout\") rather than
an opaque RPC-level error, mirroring MAKE-LOAD-FAILURE-RESULT.

THREAD-LEAKED says whether the run thread could actually be stopped.  The two
cases need different advice: a run that unwound left no thread of its own
running, and can be retried with a longer timeout -- though whatever state the
tests changed before the deadline stays changed, and threads the suite started
are not tracked -- whereas a leaked thread is still executing in the worker,
holding whatever locks it had, and the session will not recover until the
worker is replaced."
  (make-test-result
   :passed 0
   :failed 1
   :pending 0
   :framework :timeout
   :duration (round (* 1000 (or seconds 0)))
   :failed-tests
   (vector
    (make-failure-detail
     :test-name "TIMEOUT"
     :description (format nil "Tests timed out after ~A seconds" seconds)
     :reason
     (if thread-leaked
         (format nil "The test run exceeded its ~A second deadline and could ~
                      not be stopped: the run is still executing in this ~
                      worker and may hold locks that block later loads. Use ~
                      pool-kill-worker to get a fresh worker before retrying."
                 seconds)
         (format nil "The test run exceeded its ~A second deadline and its ~
                      run thread was stopped. Threads the suite started of ~
                      its own are not tracked and may still be running; ~
                      retry with a larger timeout_seconds if the suite ~
                      legitimately needs longer."
                 seconds))))))
