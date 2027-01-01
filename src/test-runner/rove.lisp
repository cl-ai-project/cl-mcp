;;;; src/test-runner/rove.lisp
;;;;
;;;; The Rove backend.
;;;;
;;;; Besides the backend's methods, this module defines two global asdf:perform methods
;;;; (:after and :around on asdf:load-op x asdf:cl-source-file).  They run on every ASDF
;;;; file load in any image that loads the test runner.  Removing them is the follow-up
;;;; design recorded in the design doc's out-of-scope section (範囲外).

(defpackage #:cl-mcp/src/test-runner/rove
  (:use #:cl)
  (:import-from #:alexandria #:copy-hash-table)
  (:import-from #:cl-mcp/src/log
                #:log-event)
  (:import-from #:cl-mcp/src/worker/fasl-cache
                #:*worker-fasl-cache*)
  (:import-from #:cl-mcp/src/utils/bounded-stream
                #:bounded-output-string)
  (:import-from #:cl-mcp/src/test-runner/printing
                #:%internal-function
                #:%nested-past-limit-p
                #:%printed)
  (:import-from #:cl-mcp/src/test-runner/detection
                #:%transitive-dependency-names)
  (:import-from #:cl-mcp/src/test-runner/result
                #:%make-capture-stream
                #:%test-id
                #:%test-name-package
                #:*test-debug-output*
                #:make-failure-detail
                #:make-test-observations
                #:make-test-result
                #:test-resolution-error)
  (:import-from #:cl-mcp/src/test-runner/protocol
                #:%call-with-framework-hook
                #:%selected-test-symbols
                #:backend-forget-after-asd-reload
                #:backend-discover-tests
                #:backend-registered-tests
                #:backend-run-selected
                #:backend-run-system
                #:call-with-test-registration)
  (:import-from #:cl-mcp/src/test-runner/reload
                #:%find-rove-test-sub-systems
                #:%function-file
                #:*preparing-test-reload*
                #:%planned-loads
                #:%reloaded-file-names
                #:%reloaded-files)
  (:import-from #:cl-mcp/src/test-runner/rove-report
                #:%rove-count-tests
                #:%rove-extract-assertions
                #:%rove-extract-selected-failures
                #:%safe-test-name))

(in-package #:cl-mcp/src/test-runner/rove)

(defvar *rove-suite-registrations* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "Index each suite's functions and source files by test symbol. Rove keeps
the names per suite but stores just the latest function on the symbol itself.")

(defun %suite-registration (suite name)
  (let ((table (gethash suite *rove-suite-registrations*)))
    (and table (gethash name table))))

(defun %registered-rove-tests (&optional memberships)
  "Index Rove's current test symbols by their function, or return NIL while Rove is loading."
  (let* ((package (find-package :rove/core/suite/package))
         (all-suites (%internal-function (find-package :rove) "ALL-SUITES"))
         (suite-tests (%internal-function package "SUITE-TESTS"))
         (get-test (%internal-function package "GET-TEST")))
    (when (and all-suites suite-tests get-test)
      (let ((registered (make-hash-table :test 'eq)))
        (dolist (suite (funcall all-suites))
          ;; GET-TEST's symbol property can outlive removal from the suite.
          (let ((names (funcall suite-tests suite)))
            (when memberships (setf (gethash suite memberships) names))
            (dolist (name names)
              (let ((test (funcall get-test name)))
                (when test (setf (gethash name registered) test))))))
        registered))))

(defun %rove-forget-made-by (suites rove reloaded defined)
  "Remove from every suite in SUITES, Rove's *PACKAGE-SUITES*, the tests and the
setup, teardown and defhook functions made by a file named in RELOADED -- or,
when the file that made one is not told or is repl-eval, by its suite's
package being in DEFINED.  ROVE is the package ROVE/CORE/SUITE/PACKAGE."
  (let ((get-test (find-symbol "GET-TEST" rove))
        (tests-slot (find-symbol "%TESTS" rove))
        (hook-slots (mapcar (lambda (name) (find-symbol name rove))
                            '("BEFORE-HOOKS" "AFTER-HOOKS")))
        (function-slots (mapcar (lambda (name) (find-symbol name rove))
                                '("SETUP" "TEARDOWN"))))
    (maphash
     (lambda (package suite)
       (flet ((made-here-p (function)
                (let ((file (%function-file function)))
                  (if (and file (string/= file "repl-eval"))
                      (member file reloaded :test #'string=)
                      (member package defined)))))
         (when (and tests-slot (slot-exists-p suite tests-slot))
           (setf (slot-value suite tests-slot)
                 (remove-if (lambda (name)
                              (let ((entry (%suite-registration suite name)))
                                (if entry
                                    (when (member (cdr entry) reloaded :test #'string=)
                                      (remhash name (gethash suite *rove-suite-registrations*))
                                      t)
                                    (made-here-p (and get-test (funcall get-test name))))))
                            (slot-value suite tests-slot))))
         (dolist (slot function-slots)
           (when (and slot (slot-exists-p suite slot) (slot-boundp suite slot)
                      (slot-value suite slot)
                      (made-here-p (slot-value suite slot)))
             (setf (slot-value suite slot) nil)))
         (dolist (slot hook-slots)
           (when (and slot (slot-exists-p suite slot) (slot-boundp suite slot))
             (setf (slot-value suite slot)
                   (remove-if (lambda (entry) (made-here-p (cdr entry)))
                              (slot-value suite slot)))))))
     suites)))

(defun %rove-purge-ghost-suites (system-name &optional component)
  "Remove from Rove's suites the tests and hooks that the files a load of
SYSTEM-NAME is about to load again made, so a deftest deleted from its file
since the last load does not stay behind as a `ghost test' and keep running
(and failing): the load makes again what the files still hold.

Rove keeps one suite per package in ROVE/CORE/SUITE/PACKAGE::*PACKAGE-SUITES*
and adds every deftest it loads to it, and every setup, teardown and defhook to
its hooks; it never drops one.

Which files load again is ASDF's decision, so it is asked rather than guessed:
the plan ASDF:LOAD-SYSTEM would follow for SYSTEM-NAME (%PLANNED-LOADS) names
every source file it will load -- those of the systems RUN-TESTS just cleared,
of the ones a re-read .asd redefined, and of any dependency whose source
changed. A test registered by an ASDF load has its file recorded per suite.
For other tests and hooks, use SBCL's name for the function (%FUNCTION-FILE).
When that name has no file or says repl-eval, remove the entry if a reloaded
file defines its package, the likely source. Everything else stays, whatever
its package: a test of a file the load leaves alone would not come back, so a
later run of that file's own system ran none of it and called it a pass (issue
#328), and a file sharing its package with a reloaded one keeps its tests.
SBCL names a function after its file only when no named block encloses it, so
a deftest a helper function or a (block ...) emits falls to the package rule.
A reloaded file's tests are pushed back onto the suite, so where several files
share a package they now run after the tests of the files left alone.

If system lookup or planning itself loads a file, COMPONENT names that file.
Otherwise call this after the .asd re-read, before any load action. A reload
supplies ASDF's actual plan. When called outside that plan, ask ASDF for the
pending actions only if Rove has registrations. If planning fails, leave the
registry intact. The DEFPACKAGE scan uses a temporary package so the symbols
it reads do not end up in CL-USER."
  (let* ((rove (find-package :rove/core/suite/package))
         (pkgs-var (and rove (find-symbol "*PACKAGE-SUITES*" rove))))
    (when (and pkgs-var (boundp pkgs-var)
               (hash-table-p (symbol-value pkgs-var))
               (plusp (hash-table-count (symbol-value pkgs-var))))
      (let ((components (handler-case (if component
                                          (list component)
                                          (%planned-loads system-name))
                          (error (c)
                            (log-event :debug "test.runner.rove-purge.no-plan"
                                       "system" system-name "error" (princ-to-string c))
                            nil))))
        (when components
          (multiple-value-bind (reloaded defined) (%reloaded-file-names components)
            (%rove-forget-made-by (symbol-value pkgs-var) rove reloaded defined)))))))

(defun %ensure-rove-none-reporter ()
  "Register Rove's :NONE reporter by name, independent of printer settings."
  ;; Rove otherwise prints symbols to find the reporter's package and class.
  (unless (uiop:symbol-call :rove/reporter/registry :get-reporter :none)
    (asdf:load-system "rove/reporter/none")
    (uiop:symbol-call :rove/reporter/registry :add-reporter :none
                      (find-symbol "NONE-REPORTER" "ROVE/REPORTER/NONE"))))

(defvar *bounded-rove-run* nil
  "The run whose assertions this thread makes, any object of its own, or NIL.  A
thread a test starts gets its parent's (%CALL-WITH-BOUNDED-ROVE-CAPTURES).")

(defun %call-with-bounded-rove-captures (thunk)
  "Call THUNK, a Rove run, with the text Rove makes as an assertion fails bounded.
Since 2026-12 Rove prints three things at once, with no level or catching only
ERROR, and a value nested past the stack ended the run without a report:

- each argument of the assertion (CAPTURE-VALUE): one that deep is printed by
  %PRINTED instead;
- both sides of a comparison, for a diff (MAYBE-VALUE-DIFF): where a side does not
  print, no diff is made, and the failure stays the assertion's own.  Rove bounds
  their depth by *PRINT-LEVEL*, which SBCL ignores while *PRINT-READABLY* is true,
  as it is on every thread bordeaux-threads' second API makes;
- the calls on the stack of an error (CAPTURE-STACK): their arguments are cut, and
  there are none when one still exhausts the stack.  They are printed in KEYWORD
  and by the standard readtable, so that each name has its package and its case
  whatever the test made current (%RESOLVE-PRINTED-SYMBOL).

The text of a value is otherwise Rove's own, since a test may read it.  The report
uses only the calls' names, and prints the values itself.  Rove also records the
assertions of a thread a test starts, through the function THREAD-CONTEXT-FUNCTION
makes for it; that function takes this run along, so they are bounded too, and
those of any other thread are not.  All four are Rove's internals: a Rove without
them is run as it is.

Catching an exhausted stack is a last resort on a thread a test starts: SBCL can
end the process when a later thread reuses that stack and exhausts it again."
  (let ((run (list :run))
        (readtable (copy-readtable nil)))
    (flet ((hook (name package function thunk)
             (%call-with-framework-hook (uiop:find-symbol* name package nil) function thunk
                                        :applies-p (lambda () (eq run *bounded-rove-run*))))
           (capture (next value)
             (if (%nested-past-limit-p value)
                 (%printed value)
                 (handler-case (funcall next value)
                   (storage-condition () (%printed value)))))
           (diff (next form values)
             (let ((*print-readably* nil))
               (handler-case (funcall next form values)
                 (error () nil)
                 (storage-condition () nil))))
           (stack (next)
             (let ((*package* (find-package '#:keyword))
                   (*readtable* readtable)
                   (*print-level* 8)
                   (*print-length* 50))
               (handler-case (funcall next)
                 (storage-condition () nil))))
           (inherit (next function)
             (let ((function (funcall next function)))
               (lambda (&rest arguments)
                 (let ((*bounded-rove-run* run))
                   (apply function arguments))))))
      (let ((*bounded-rove-run* run))
        (hook
         '#:capture-value '#:rove/core/stats #'capture
         (lambda ()
           (hook
            '#:maybe-value-diff '#:rove/core/diff #'diff
            (lambda ()
              (hook
               '#:capture-stack '#:rove/core/backtrace #'stack
               (lambda ()
                 (hook '#:thread-context-function '#:rove/core/stats #'inherit
                       thunk)))))))))))

(defmacro %with-rove-output ((report-stream-symbol stdout stderr debug) &body body)
  "Capture test output and suppress the Rove reporter while running BODY.
Run Rove with :STYLE :NONE inside it as well: a reporter writing to a broadcast
stream still builds its whole failure summary, printing every failing value
under the worker's printer settings, and that discarded text alone ran a run out
of stack on a deeply nested value and lost the whole report to a value whose
PRINT-OBJECT signalled (#418).  The none reporter's SUMMARIZE prints nothing; the
report is built from the results by %PRINTED.  %CALL-WITH-BOUNDED-ROVE-CAPTURES
bounds what Rove prints itself as an assertion fails."
  `(let ((*standard-output* ,stdout)
         (*error-output* ,stderr)
         (*test-debug-output* ,debug))
     ;; The Rove CLI overrides the standard streams inside CALL-WITH-SUITE.
     ;; Bind any installed overrides to NIL so Rove uses these capture streams.
     ;; Rove is an optional dependency, so resolve its variables at runtime.
     (progv (remove nil (list ,report-stream-symbol
                              (find-symbol "*ROVE-STANDARD-OUTPUT*" :rove/core/suite)
                              (find-symbol "*ROVE-ERROR-OUTPUT*" :rove/core/suite)))
         (list (make-broadcast-stream) nil nil)
       (%ensure-rove-none-reporter)
       (%call-with-bounded-rove-captures (lambda () ,@body)))))

(defun run-rove-selected-tests (test-symbols &optional packages)
  "Run Rove TEST-SYMBOLS from PACKAGES and return structured results.
Wraps rove:run-tests with error handling for Rove bugs (e.g., direct assertions
without testing wrappers crash Rove's internals with NO-APPLICABLE-METHOD)."
  (log-event :info "test.runner" "framework" "rove" "selected_tests"
             (format nil "~{~A~^, ~}" test-symbols))
  (let* ((reporter-pkg (find-package :rove/reporter))
         (rove-pkg (find-package :rove))
         (run-tests-fn (fdefinition (find-symbol "RUN-TESTS" rove-pkg)))
         (report-stream-sym (find-symbol "*REPORT-STREAM*" reporter-pkg))
         (_ (unless report-stream-sym
              (error "Rove internal symbol *REPORT-STREAM* not found; incompatible Rove version?")))
         (start-time (get-internal-real-time))
         (stdout-stream (%make-capture-stream))
         (stderr-stream (%make-capture-stream))
         (debug-stream (%make-capture-stream))
         (observations (make-test-observations))
         successp
         results
         rove-error)
    (declare (ignore successp _))
    (handler-case
        (setf (values successp results)
              (%with-rove-output (report-stream-sym stdout-stream stderr-stream debug-stream)
                (funcall run-tests-fn test-symbols :style :none)))
      (error (c)
        (setf rove-error (princ-to-string c))
        (log-event :error "test.runner" "message"
                   "rove:run-tests crashed" "error" rove-error)))
    (let* ((end-time (get-internal-real-time))
           ;; Rove pushes each completed test onto STATS-RESULTS in turn.
           (owners (reverse packages))
           (duration-ms
            (round
             (* 1000
                (/ (- end-time start-time) internal-time-units-per-second))))
           (stdout (bounded-output-string stdout-stream))
           (stderr (bounded-output-string stderr-stream))
           (debug-output (bounded-output-string debug-stream)))
      (if rove-error
          ;; Rove crashed (e.g., direct assertions without testing wrapper)
          (let ((ht (make-test-result
                     :passed 0 :failed (length test-symbols)
                     :failed-tests
                     (loop for sym in test-symbols
                             collect (make-failure-detail
                                      :test-name sym :package (pop packages)
                                      :reason (format nil "Test runner crashed: ~A" rove-error)))
                     :framework :rove :duration duration-ms)))
            (when (plusp (length stdout)) (setf (gethash "stdout" ht) stdout))
            (when (plusp (length stderr)) (setf (gethash "stderr" ht) stderr))
            (when (plusp (length debug-output))
              (setf (gethash "debug_output" ht) debug-output))
            ht)
          ;; Normal path: RESULTS holds one node per selected test, counted as
          ;; the whole-system run in RUN-ROVE-TESTS counts them
          ;; (%ROVE-COUNT-TESTS).
          (multiple-value-bind (passed failed pending)
              (%rove-count-tests results observations :packages owners)
            (let ((ht (make-test-result
                       :passed passed :failed failed :pending pending
                       :observations observations
                       :failed-tests
                       (when (plusp failed)
                         (%rove-extract-selected-failures results owners))
                       :framework :rove :duration duration-ms)))
              (when (plusp (length stdout)) (setf (gethash "stdout" ht) stdout))
              (when (plusp (length stderr)) (setf (gethash "stderr" ht) stderr))
              (when (plusp (length debug-output))
                (setf (gethash "debug_output" ht) debug-output))
              ht))))))

(defun run-rove-single-test (test-name)
  "Run a single Rove test by fully qualified name and return structured results."
  (run-rove-selected-tests (%selected-test-symbols test-name nil :rove)))

(defun %rove-key-files-by-source ()
  "Re-key Rove's file-to-package table by source path where it holds a path in
this worker's own FASL cache, and return how many entries moved.

Rove records which package a test file defines under the file that was
loading when the package's suite was made, a FASL, and turns that back into
the source path only for a FASL under ASDF:*USER-CACHE* (RESOLVE-FILE).  A
worker compiles its project root's files into *WORKER-FASL-CACHE* instead
(issue #317), so the entry was keyed by a path inside that cache.  ROVE:RUN
finds a classic system's suites only by looking each source file up in that
table, found none, and ran no test: NO TESTS RAN for a project whose tests ran
in a fresh process.  A package-inferred system's own package is found by its
name, but its same-prefix dependencies (x/tests importing x/tests/helper) go
through the table too, and were left out.  Called after every Lisp file ASDF
loads (the PERFORM method below), so whatever calls Rove next -- run-tests, a
test-op, (rove:run …) in repl-eval -- finds the source path, and once more by
RUN-ROVE-TESTS before ROVE:RUN, for a file whose load did not finish.  The
cache mirrors the root's absolute path below it, so the source is the key with
the cache's prefix taken off, as RESOLVE-FILE takes off ASDF:*USER-CACHE*'s."
  (let* ((cache *worker-fasl-cache*)
         (variable (uiop:find-symbol* '#:*file-package* '#:rove/core/suite/file nil))
         (table (and variable (boundp variable) (symbol-value variable))))
    (if (and cache (hash-table-p table))
        (let ((prefix (uiop:native-namestring (uiop:ensure-directory-pathname cache)))
              (moves '()))
          (maphash (lambda (key package)
                     (when (and (stringp key)
                                (> (length key) (length prefix))
                                (uiop:string-prefix-p prefix key))
                       (push (cons key package) moves)))
                   table)
          (loop for (key . package) in moves
                do (remhash key table)
                   (setf (gethash (concatenate 'string "/" (subseq key (length prefix))) table)
                         package))
          (length moves))
        0)))

(defmethod asdf:perform :after ((operation asdf:load-op) (component asdf:cl-source-file))
  ;; Rove makes a package's suite, and keys its file, while the file loads;
  ;; re-keyed here, the entry is right before anything asks for it.  Outside
  ;; a worker, or before Rove is loaded, this does nothing.  Every Lisp file
  ;; ASDF loads passes here, so a failure is logged, never let through to fail
  ;; the load.
  (handler-case (%rove-key-files-by-source)
    (error (condition)
      (log-event :warn "test.runner.rove-rekey-failed"
                 "error" (princ-to-string condition)))))

(defvar *rove-test-source-files* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "Source files of the test functions registered while loading ASDF components.
Each entry pairs the test's function with its source so a registration made
after the load cannot borrow the old function's origin.")

(defun %record-rove-registrations (before memberships source)
  "Assign each changed test to the suite that gained it. A shared symbol
also changes GET-TEST in every other suite that already contained it."
  (let* ((suites (make-hash-table :test 'eq))
         (after (%registered-rove-tests suites)))
    (when after
      (maphash
       (lambda (suite names)
         (dolist (name names)
           (let ((test (gethash name after)))
             (when (and test (not (eq test (gethash name before)))
                        ;; A nested load has already recorded its own source.
                        (not (eq test (car (gethash name *rove-test-source-files*))))
                        (or (not (member name (gethash suite memberships)))
                            (equal source (cdr (%suite-registration suite name)))))
               (let ((table (or (gethash suite *rove-suite-registrations*)
                                (setf (gethash suite *rove-suite-registrations*)
                                      (make-hash-table :test 'eq :synchronized t)))))
                 (setf (gethash name table) (cons test source)
                       (gethash name *rove-test-source-files*) (gethash name table)))))))
       suites))))

(defvar *unfiltered-rove-suites* nil
  "Original registry for ASDF loads while ROVE:RUN sees private suite copies.")

(defun %call-with-rove-registration (component thunk)
  ;; A :defsystem-depends-on load precedes the final plan. Remove the
  ;; previous registrations before this file can install new ones.
  (when *preparing-test-reload*
    (ignore-errors (%rove-purge-ghost-suites nil component)))
  ;; REPL compilation deliberately records "repl-eval" as the source name.
  ;; Record the component that actually registered a test while ASDF loads it.
  (let* ((memberships (make-hash-table :test 'eq))
         (before (ignore-errors (%registered-rove-tests memberships)))
         ;; Rove sets *STATS* when it initializes. A nested load must not
         ;; replace the reporter collecting the enclosing run's results.
         (stats (uiop:find-symbol* '#:*stats* :rove/core/stats nil)))
    (multiple-value-prog1
        (if (and stats (boundp stats) (symbol-value stats)
                 (equal "rove" (asdf:primary-system-name (asdf:component-system component))))
            (progv (list stats) (list (symbol-value stats))
              ;; ROVE:RUN can itself reload Rove outside our ASDF load plan.
              ;; Its reporter lookup prints symbols to construct package names.
              (with-standard-io-syntax (funcall thunk)))
            (funcall thunk))
      (when before
        (handler-case
            (%record-rove-registrations before memberships
                                        (namestring (asdf:component-pathname component)))
          (error (condition)
            (log-event :warn "test.runner.rove-source-recording-failed"
                       "error" (princ-to-string condition))))))))

(defmethod call-with-test-registration ((framework (eql :rove)) component thunk)
  ;; ROVE:RUN may load the system again. Register in the original suites
  ;; so a reload cannot add a second copy of a test under its shared name.
  (if *unfiltered-rove-suites*
      (progv (list (uiop:find-symbol* '#:*package-suites* :rove/core/suite/package))
             (list *unfiltered-rove-suites*)
        (let ((*unfiltered-rove-suites* nil))
          (%call-with-rove-registration component thunk)))
      (%call-with-rove-registration component thunk)))

(defun %rove-test-source (name)
  "Return the source that registered the current function of NAME."
  (let ((test (uiop:symbol-call :rove/core/suite/package :get-test name))
        (origin (gethash name *rove-test-source-files*)))
    (if (eq test (car origin)) (cdr origin) (%function-file test))))

(defun %rove-suite-test (suite name)
  "Return the symbol for running NAME in SUITE and its source file.
If another suite registered the same symbol later, give the private copy
of this suite a fresh key for GET-TEST. The function retains its real name
and reports its own assertions. Never replace the global symbol property."
  (let ((entry (%suite-registration suite name))
        (latest (gethash name *rove-test-source-files*)))
    (if (and entry (not (eq entry latest))
             (eq (car latest) (uiop:symbol-call :rove/core/suite/package :get-test name)))
        (let ((key (make-symbol (symbol-name name))))
          (setf (get key (uiop:find-symbol* '#:test :rove/core/suite/package)) (car entry))
          (values key (cdr entry)))
        (values name (%rove-test-source name)))))

(defun %rove-suite-for-run (suite tests)
  "Copy SUITE with only TESTS, preserving its hooks and the original registration."
  (let ((copy (allocate-instance (class-of suite)))
        (tests-slot (find-symbol "%TESTS" :rove/core/suite/package)))
    (dolist (slot (sb-mop:class-slots (class-of suite)) copy)
      (let ((name (sb-mop:slot-definition-name slot)))
        (when (slot-boundp suite name)
          (setf (slot-value copy name)
                (if (eq name tests-slot) (reverse tests) (slot-value suite name))))))))

(defun %call-with-rove-suites (system-name thunk)
  "Repair Rove's file index and scope shared suites to the current ASDF components.
Rove indexes a file only when it creates a package's suite. Moving a test to a
new file in an existing package therefore makes the test invisible. Conversely
a file dropped from the ASDF definition is never reloaded, so its tests stay
in the suite. A sibling system may still need them. Bind a private suite table
only when a package needs filtering and keep Rove's own RUN dispatch."
  (let* ((system (asdf:registered-system system-name))
         (suite-var (uiop:find-symbol* '#:*package-suites* :rove/core/suite/package))
         (suites (symbol-value suite-var))
         (index (symbol-value (uiop:find-symbol* '#:*file-package* :rove/core/suite/file)))
         (files (make-hash-table :test 'equal))
         (packages (make-hash-table :test 'eq))
         (owners (make-hash-table :test 'equal))
         (bindings nil))
    (dolist (file (uiop:symbol-call :rove/core/suite/file :system-files system))
      (let ((key (uiop:native-namestring file)))
        (setf (gethash (namestring file) files) key)
        (when (gethash key index)
          (setf (gethash (gethash key index) packages) t))))
    (when (typep system 'asdf:package-inferred-system)
      ;; Rove also runs the package named by the inferred system itself.
      (setf (gethash (find-package (string-upcase system-name)) packages) t)
      (dolist (file (%reloaded-files (list system-name)))
        (setf (gethash file files) :own)))
    (maphash
     (lambda (package suite)
       (let* ((tests (uiop:symbol-call :rove/core/suite/package :suite-tests suite))
              (current
                (loop for name in tests
                      for (run-name source) = (multiple-value-list (%rove-suite-test suite name))
                      for key = (gethash source files)
                      when (stringp key)
                        do (when (and (gethash key owners)
                                      (not (eq package (gethash key owners))))
                             (error 'test-resolution-error
                                    :system-name system-name
                                    :detail (format nil "Multiple Rove suites in ~A." key)
                                    :hint "Put each suite in a separate file or select tests."))
                           (setf (gethash key owners) package
                                 (gethash package packages) t)
                      when key collect run-name)))
         (when (and (gethash package packages) (not (equal tests current)))
           (push (cons package (%rove-suite-for-run suite current)) bindings))))
     suites)
    (maphash (lambda (key package) (setf (gethash key index) package)) owners)
    (if bindings
        (let ((local (copy-hash-table suites))
              (*unfiltered-rove-suites* suites))
          (dolist (binding bindings)
            (setf (gethash (car binding) local) (cdr binding)))
          (progv (list suite-var) (list local) (funcall thunk)))
        (funcall thunk))))

(defun %unreached-rove-tests (system-name suites ran)
  "Find loaded test children omitted by Rove's prefix-based traversal.
Only consider ASDF dependencies below SYSTEM-NAME/ and tests defined in the
child itself. A warm worker may still hold suites from unrelated or removed files."
  (when (typep (asdf:registered-system system-name) 'asdf:package-inferred-system)
    (let ((prefix (concatenate 'string (string-downcase system-name) "/"))
          (missing nil))
      (dolist (child (%transitive-dependency-names system-name :max-systems nil))
        (when (uiop:string-prefix-p prefix child)
          (let* ((package (find-package (string-upcase child)))
                 (suite (and package (gethash package suites)))
                 (files nil))
            (when suite
              (dolist (name (uiop:symbol-call :rove/core/suite/package :suite-tests suite))
                (unless (gethash (cons package name) ran)
                  (unless files (setf files (%reloaded-files (list child))))
                  (when (member (nth-value 1 (%rove-suite-test suite name)) files :test #'equal)
                    (push (%test-id name package) missing))))))))
      (sort missing #'string<))))

(defun %note-unreached-rove-tests (report system-name pkgs-var ran)
  "Add optional diagnostics without discarding completed results on registry errors."
  (handler-case
      (let ((missing (%unreached-rove-tests system-name (symbol-value pkgs-var) ran)))
        (when missing
          (setf (gethash "unreached_tests" report) (coerce missing 'vector))))
    (error (condition)
      (log-event :warn "test.runner.rove-unreached-check-failed"
                 "system" system-name "error_type" (princ-to-string (type-of condition)))))
  report)

(defun %rove-result-packages (suites)
  "Map each suite's name object to its package. Rove records that same string
on the result. Its text is lowercased and loses the package's original case."
  (let ((packages (make-hash-table :test 'eq)))
    (maphash (lambda (package suite)
               (setf (gethash (uiop:symbol-call :rove/core/suite/package :suite-name suite)
                              packages)
                     package))
             suites)
    packages))

(defun run-rove-tests (system-name)
  "Run tests using Rove and return structured results.
Uses rove:run to ensure any :around methods (e.g., test environment setup)
are invoked.  When the initial run returns zero counts (common with aggregate
test systems whose rove:run keyword does not map to registered suites),
detects test sub-systems from ASDF dependencies and runs each individually."
  (log-event :info "test.runner" "framework" "rove" "system" system-name)
  (let* ((result-pkg (find-package :rove/core/result))
         (reporter-pkg (find-package :rove/reporter))
         (rove-pkg (find-package :rove))
         (run-fn (fdefinition (find-symbol "RUN" rove-pkg)))
         (passed-tests-fn
          (fdefinition (find-symbol "PASSED-TESTS" result-pkg)))
         (failed-tests-fn
          (fdefinition (find-symbol "FAILED-TESTS" result-pkg)))
         (pending-tests-fn
          (fdefinition (find-symbol "PENDING-TESTS" result-pkg)))
         (test-name-fn (fdefinition (find-symbol "TEST-NAME" result-pkg)))
         (report-stream-sym (find-symbol "*REPORT-STREAM*" reporter-pkg))
         (last-report-sym (find-symbol "*LAST-SUITE-REPORT*" rove-pkg))
         (pkgs-var (find-symbol "*PACKAGE-SUITES*"
                                :rove/core/suite/package))
         (_ (unless (and report-stream-sym last-report-sym)
              (error "Rove internal symbols not found (~A ~A); incompatible Rove version?"
                     report-stream-sym last-report-sym)))
         (start-time (get-internal-real-time))
         (stdout-stream (%make-capture-stream))
         (stderr-stream (%make-capture-stream))
         (debug-stream (%make-capture-stream))
         successp
         results
         rove-error)
    (declare (ignore successp results _))
    (%rove-key-files-by-source)
    (handler-case
     (setf (values successp results)
           (%with-rove-output (report-stream-sym stdout-stream stderr-stream debug-stream)
             (%call-with-rove-suites
              system-name
              (lambda ()
                (funcall run-fn (intern (string-upcase system-name) :keyword) :style :none)))))
     (test-resolution-error (condition) (error condition))
     (error (c) (setf rove-error (princ-to-string c))
            (log-event :error "test.runner" "message" "rove:run crashed"
                       "error" rove-error)))
    (flet ((build-report (passed failed pending observations failures)
             (let ((report (make-test-result
                            :passed passed :failed failed :pending pending
                            :observations observations :failed-tests failures
                            :framework :rove
                            :duration (round (* 1000 (- (get-internal-real-time) start-time))
                                             internal-time-units-per-second))))
               (loop for stream in (list stdout-stream stderr-stream debug-stream)
                     for key in '("stdout" "stderr" "debug_output")
                     for output = (bounded-output-string stream)
                     when (plusp (length output)) do (setf (gethash key report) output))
               report)))
      (if rove-error
          (build-report 0 1 0 nil
                        (list (make-failure-detail :test-name system-name
                                                   :reason (format nil "Test runner crashed: ~A"
                                                                   rove-error))))
          (let ((suite-results (symbol-value last-report-sym))
                (ran (make-hash-table :test 'equal))
                (passed 0)
                (failed 0)
                (pending 0)
                (observations (make-test-observations))
                (failure-details nil))
            (labels
                ((%extract-package (node package)
                   (let ((failures (funcall failed-tests-fn node)))
                     (let ((tests (append (funcall passed-tests-fn node)
                                          failures (funcall pending-tests-fn node))))
                       (dolist (test tests)
                         (let ((name (%safe-test-name test-name-fn test)))
                           (setf (gethash (cons package name) ran) t)))
                       (multiple-value-bind (p f s)
                           (%rove-count-tests tests observations :package package)
                         (incf passed p)
                         (incf failed f)
                         (incf pending s)))
                     (dolist (test failures)
                       (let* ((name (%safe-test-name test-name-fn test))
                              (owner (or package (%test-name-package name))))
                         (dolist (detail (%rove-extract-assertions test owner name))
                           (push detail failure-details))))))
                 (%extract-suites (suites)
                   (let ((packages (%rove-result-packages (symbol-value pkgs-var))))
                     (dolist (suite suites)
                       (dolist (node (append (funcall passed-tests-fn suite)
                                             (funcall failed-tests-fn suite)))
                         (let* ((label (%safe-test-name test-name-fn node))
                                (package (or (gethash label packages)
                                             (and (stringp label)
                                                  (find-package (string-upcase label))))))
                           (%extract-package node package)))))))
              (%extract-suites suite-results)
              ;; Fallback: aggregate test systems (e.g., with a custom
              ;; :perform test-op that calls rove:run on sub-packages)
              ;; report 0 counts because rove:run with the aggregate
              ;; keyword finds no registered suites.  Detect sub-systems
              ;; and run each individually.
              (when (and (zerop (+ passed failed pending))
                         (null rove-error))
                (let ((sub-systems
                       (%find-rove-test-sub-systems system-name)))
                  (when sub-systems
                    (log-event :info "test.runner" "message"
                               "zero counts from aggregate system, retrying sub-systems"
                               "count" (length sub-systems))
                    (dolist (sub-sys sub-systems)
                      (let ((run-ok nil))
                        (handler-case
                            (progn
                              ;; Purge Rove suite for this sub-system so
                              ;; rove:run rebuilds from fresh deftests,
                              ;; producing a full 3-level result structure.
                              (when (and pkgs-var (boundp pkgs-var)
                                         (hash-table-p (symbol-value pkgs-var)))
                                (let ((pkg (find-package (string-upcase sub-sys))))
                                  (when pkg
                                    (remhash pkg (symbol-value pkgs-var)))))
                              ;; Clear ASDF loaded state so rove:run
                              ;; triggers a real reload of deftest forms.
                              (ignore-errors
                                (asdf/system-registry:clear-system sub-sys))
                              (%with-rove-output (report-stream-sym stdout-stream
                                                  stderr-stream debug-stream)
                                (funcall run-fn (intern (string-upcase sub-sys) :keyword)
                                         :style :none))
                              (setf run-ok t))
                          (error (c)
                            (incf failed 1)
                            (push (make-failure-detail
                                   :test-name sub-sys
                                   :reason (format nil
                                                   "Sub-system crashed: ~A"
                                                   (princ-to-string c)))
                                  failure-details)
                            (log-event :warn "test.runner" "message"
                                       "sub-system test error"
                                       "sub-system" sub-sys
                                       "error"
                                       (princ-to-string c))))
                        ;; Extract outside handler-case so extraction
                        ;; bugs propagate instead of being swallowed.
                        (when run-ok
                          (%extract-suites
                           (symbol-value last-report-sym)))))))))
            (%note-unreached-rove-tests
             (build-report passed failed pending observations (nreverse failure-details))
             system-name pkgs-var ran))))))

(defun %rove-scope-files (system-name)
  "Source files and FASLs accepted for a selection in SYSTEM-NAME."
  (%reloaded-files (cons system-name (%transitive-dependency-names system-name :max-systems nil))))

(defun %rove-selection (name package)
  "Return the runnable key, source file and suite package chosen by PACKAGE::NAME."
  (let* ((suite (uiop:symbol-call :rove/core/suite/package :find-suite package))
         (member-p (and suite (member name (uiop:symbol-call :rove/core/suite/package
                                                             :suite-tests suite)))))
    (multiple-value-bind (key file) (%rove-suite-test (and member-p suite) name)
      (values key file (and member-p package)))))

(defun %rove-selector (system package name key file)
  "Find a selector for this body, refusing to substitute a different one."
  (when (eq name (find-symbol (symbol-name name) package))
    (return-from %rove-selector (%test-id name package)))
  ;; A keyword, or a symbol written with an explicit package prefix, may
  ;; have no binding in this suite. Its home can have a test of its own.
  (let ((home (symbol-package name)))
    (when home
      (multiple-value-bind (selected source) (%rove-selection name home)
        (when (and (eq selected key) (equal source file))
          (return-from %rove-selector (%test-id name home))))))
  (error 'test-resolution-error
         :system-name system
         :detail (format nil "No unique selector for ~A in the Rove suite ~A."
                         (%test-id name) (package-name package))
         :hint "Import the test symbol into its suite package or use a distinct local name."))

(defmethod backend-discover-tests ((framework (eql :rove)) system-name)
  ;; Rove stores the last body on the symbol, even if two suites registered
  ;; distinct bodies there. Use the same suite and source as selection does.
  (let ((files (%rove-scope-files system-name))
        (suites (symbol-value (uiop:find-symbol* '#:*package-suites* :rove/core/suite/package)))
        (names nil))
    (maphash
     (lambda (package suite)
       (when (package-name package)
         (dolist (name (uiop:symbol-call :rove/core/suite/package :suite-tests suite))
           (multiple-value-bind (key file) (%rove-suite-test suite name)
             (when (member file files :test #'equal)
               (push (%rove-selector system-name package name key file) names))))))
     suites)
    names))

(defun %select-rove-tests (system-name test tests)
  "Return runnable keys and their defining packages for the entire selection.
Use the same per-suite registration as a whole run. Rove's global GET-TEST
only holds the last body registered on an imported symbol."
  (multiple-value-bind (names packages) (%selected-test-symbols test tests :rove)
    (let ((files (%rove-scope-files system-name)))
      (loop for name in names
            for package in packages
            for (key file owner) = (multiple-value-list (%rove-selection name package))
            unless (member file files :test #'equal)
              do (error 'test-resolution-error
                        :system-name system-name
                        :detail (format nil "Test ~A has no source in ASDF system ~A."
                                        (%test-id name package) system-name)
                        :hint "Select a test defined by the requested system or its dependencies.")
            collect key into keys
            collect owner into owners
            finally (return (values keys owners))))))

(defmethod backend-run-system ((framework (eql :rove)) system-name)
  (run-rove-tests system-name))

(defmethod backend-run-selected ((framework (eql :rove)) system-name test tests)
  (multiple-value-call #'run-rove-selected-tests (%select-rove-tests system-name test tests)))

(defmethod backend-registered-tests ((framework (eql :rove)))
  (or (%registered-rove-tests) (make-hash-table :test 'eq)))

(defmethod backend-forget-after-asd-reload ((framework (eql :rove)) system-name)
  (%rove-purge-ghost-suites system-name))
