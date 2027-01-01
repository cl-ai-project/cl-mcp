;;;; src/test-runner.lisp --- Unified test runner with structured results

(defpackage #:cl-mcp/src/test-runner
  (:use #:cl)
  (:import-from #:alexandria #:copy-hash-table)
  (:import-from #:cl-mcp/src/state #:protocol-version)
  (:import-from #:cl-mcp/src/test-runner/batch #:validate-test-targets #:run-test-batch)
  (:import-from #:cl-mcp/src/test-runner/clean #:run-clean-tests)
  (:import-from #:cl-mcp/src/test-runner-core
                #:run-tests
                #:detect-test-framework
                #:call-with-test-run-deadline
                #:coerce-timeout-seconds
                #:make-timeout-result)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result)
  (:import-from #:cl-mcp/src/tools/define-tool
                #:define-tool)
  (:import-from #:cl-mcp/src/tools/response-builders
                #:build-run-tests-response)
  (:import-from #:cl-mcp/src/proxy
                #:with-proxy-dispatch)
  (:export #:run-tests
           #:detect-test-framework))

(in-package #:cl-mcp/src/test-runner)

;;; ---------------------------------------------------------------------------
;;; Tool Definition
;;; ---------------------------------------------------------------------------

(defparameter *structured-output-max-chars* 4000
  "Characters of a run's stdout or stderr kept in run-tests' structuredContent:
the last ones of the capture, where a runner prints its summary and an error its
report.  The capture is itself bounded (*MAX-TEST-OUTPUT-LENGTH*, its head), so
for a longer run these end at its truncation note.")

(defun %clip-output-for-structured (text)
  "Return TEXT, or its last *STRUCTURED-OUTPUT-MAX-CHARS* characters headed by a
line saying how many were left out."
  (if (or (not (stringp text)) (<= (length text) *structured-output-max-chars*))
      text
      (let ((omitted (- (length text) *structured-output-max-chars*)))
        (format nil "[... ~D earlier character~:P omitted]~%~A"
                omitted (subseq text omitted)))))

(defun %trim-test-output (data)
  "Trim a private copy for structured output. Keep failed_tests in batch rows."
  (remhash "passed_tests" data)
  (dolist (field '("stdout" "stderr"))
    (multiple-value-bind (value presentp) (gethash field data)
      (when presentp
        (setf (gethash field data) (%clip-output-for-structured value)))))
  data)

(defun %publish-test-report (reply version)
  "Attach the test report as structured content for clients that negotiated it.
Some clients -- Claude Code -- show structuredContent in place of content[].text,
so it has to stand on its own without growing far past the text: the summary
text goes with it as summary (the verdict headline, the advice under it, the ASDF
fallback's stdout tail), debug_output, which the summary holds verbatim, is left
out, and stdout and stderr, which the text leaves out, are cut to their ends
(%CLIP-OUTPUT-FOR-STRUCTURED).  failed_tests, one entry per failed assertion
up to the wire budget, is left out, whatever the verdict, so a reader never
mistakes its absence for no failures: failures_index stands for it, one bounded
entry per failing test whose object_id holds its failures for inspect-object,
and a load, resolution or timeout failure, which has no index, appears in
summary. The count in passed stands for passed_tests."
  (let ((report (gethash "result" reply)))
    (when (and version (string>= version "2025-06-18") (hash-table-p report)
               (or (nth-value 1 (gethash "passed" report))
                   (gethash "discovered" report)))
      (let* ((data (copy-hash-table report))
             (content (gethash "content" report))
             (part (and (typep content 'sequence) (plusp (length content))
                        (elt content 0)))
             (text (and (hash-table-p part) (gethash "text" part))))
        (remhash "content" data)
        (when (stringp text)
          (setf (gethash "summary" data) text)
          (remhash "debug_output" data))
        (remhash "failed_tests" data)
        (%trim-test-output data)
        (when (gethash "results" data)
          (setf (gethash "results" data)
                (map 'vector (lambda (row) (%trim-test-output (copy-hash-table row)))
                     (gethash "results" data))))
        (setf (gethash "structuredContent" report) data))))
  reply)

(define-tool "run-tests"
  :description "Run tests for a system or a batch of systems and return structured results.
Use system for one target. After one edit, use systems for several whole
systems. They share one reload phase, then run in order in the same image.
Do not combine systems with system, test, tests, clean=true or discover_only=true.
The batch verdict is pass only if every system passes. results has one report
per system, including its name, verdict, counts, summary and failures.
timeout_seconds covers the entire batch including loading. A timeout preserves
completed reports and marks the remaining suites timeout or not-run.
Large rows keep the counts and a report_object_id for inspect-object.
Structured batch rows keep failed_tests, omit passed_tests and limit stdout
and stderr to the last 4000 characters each. The details below describe system.

Set discover_only=true to list selectable Rove or FiveAM test names. Loading
still runs top-level code. Use a returned name in test or an array in tests.
Check resolved_asd and asd_location to confirm which copy of the test system ran.

Set clean=true to check saved source in a disposable worker with a private
compilation cache. The session keeps its definitions and object IDs. The report
includes load_warnings and image_drift (extra definitions, exports, package uses
and loaded systems relative to a fresh load). No inspection IDs are issued for
the temporary worker. Check image_drift.status before interpreting its lists.
A pass can hide an undeclared dependency already loaded by the worker runtime.

By default the system is reloaded from disk first, so no load-system is needed after an
edit, and test/tests names resolve against the freshly loaded packages.  The
test system and its direct <system>/... dependencies are cleared and their .asd
read again, so every system defined there that the test system reaches is loaded
again.  Any other file of a package-inferred system, or of a system defined in
another .asd, is loaded again only when its FASL is stale, so a definition made in repl-eval there
stays in effect for the run (load-system on its file's system or with
clear_fasls=true, or pool-kill-worker, drops it).  A
file of the system's tree written in the same second as its fasl is recompiled
too: ASDF's one-second timestamps would otherwise keep the code from before
the edit.  Rove's tests and hooks made by the files this load loads again are
dropped first and made again by the load, so a deftest deleted from one of
those files stops running, and a file the load leaves alone keeps its tests --
one another system shares, or one sharing a package with a reloaded file.
Rove and FiveAM resolve every selected name before running any test. An unknown
name returns UNRESOLVED with up to 20 names from its package. Both require
selections to come from the system or its dependencies. FiveAM checks discovered
suites, children and test dependencies too, before starting any test.
Local dependencies with separate primary names are checked for same-second
edits. To rebuild one explicitly, call load-system on its implementation system
with clear_fasls=true before running the tests.

Supports multiple test frameworks with automatic detection:
- Rove: Full structured results with failure details
- FiveAM: Full structured results with failure details
- Prove (prove-asdf test files): one count per assertion, with failure details
- ASDF fallback: Text output capture only.  It cannot count, so a run that
  returned without signalling is reported as RAN, RESULT UNKNOWN, never as a
  pass: read stdout

Returns:
- Discovery returns verdict=discovered, system, framework, discovered (count)
  and tests (qualified names). For a large list, tests_omitted counts the rest
  and tests_object_id gives inspect-object the full list.
- content (summary text): opens with the verdict headline (PASS, FAIL, NO TESTS
  RAN, RAN, RESULT UNKNOWN, ...).  Under Failures (one per failed
  assertion) it details the first 10, a field over 1000 characters cut at its
  middle, then lists the tests the rest come from and counts those past the
  index.  Each listed test, the counted rest and any failure with a field cut
  carry [object-id: ...]: inspect-object it to read those failures whole (ids
  are the worker's). LOAD FAILED keeps up to 8000 characters per field,
  reserving 6000 at the end for compiler output and the hint. UNRESOLVED
  and TIMEOUT keep 4000. A cut failure has an object-id for the whole entry
- structuredContent (MCP 2025-06-18 and later): the report fields listed below,
  plus summary, the content text itself -- some clients (Claude Code) show
  structuredContent in its place.  It leaves out debug_output, which summary
  holds, and its stdout and stderr keep only their last 4000 characters, headed
  by a line counting the rest.  It leaves out failed_tests, whatever
  the verdict, and passed_tests: failures_index stands for the first (a load,
  resolution or timeout report, which has none, appears in summary)
- skipped_tests, empty_tests, plan_mismatches, unreached_tests, suites_outside_root,
  warning_records and available_tests show up to 20 entries each. Long
  fields keep both ends. When shortened, <field>_omitted counts hidden entries
  and <field>_object_id gives inspect-object the complete list. The verdict
  and counts refer to the entire run
- verdict (string) -- the headline as a value: pass, fail, load-failed,
  unresolved, timeout, no-tests-ran, result-unknown (the ASDF fallback, which
  counts nothing: read the stdout tail at the end of the summary), all-skipped,
  or pass-incomplete (tests missed, suites outside the root, Prove plan mismatch).
  A pass may include skipped or empty tests
- passed and failed count tests for Rove and FiveAM, leaf checks for Prove.
  pending counts tests that only skipped, or skipped checks in Prove
- test_bodies_entered counts outer Rove and FiveAM bodies. assertions_observed
  counts passing and failing checks. An absent count is unknown, zero is measured.
  empty_test_count and empty_tests list successful bodies without checks or skips
- skips_observed counts skip results. partial_skips counts tests or Prove files
  with both skips and checks. skipped_tests includes test_name, test_id for
  named tests, status, partial when true and up to five reasons per entry
  (reasons_omitted counts the rest)
- plan_mismatch_count and plan_mismatches report each numeric Prove plan
  that differs from the observed top-level count, including multiple plans
  in one file. Each subtest counts once toward the plan
- unreached_tests (array, whole-system runs, present when any) -- for Rove,
  loaded tests under a package-inferred test system that did not run. Register
  each child directly in the system's :depends-on. An otherwise passing run
  reports pass-incomplete. For FiveAM, these are tests
  defined in the system's packages that the run did not reach: in no suite
  that ran, and neither started nor skipped by FiveAM during the run (a test
  run as another's :depends-on, or by a run nested in a test, counts):
  a file declaring its suite :in the root suite that loaded before the root's
  file, on a warm worker, or a test in no suite that no test that ran depends
  on.  The summary then says PASS, BUT N TESTS DID NOT RUN.  A test deleted
  from its file is dropped from FiveAM before the reload, not reported here
- suites_outside_root (array, FiveAM, present when any) -- run suites other than
  the root suite (the one named after the primary system): run here, but a
  test-op that runs the root suite skips them.  The summary then says PASS, BUT
  N SUITES ARE OUTSIDE THE ROOT SUITE
- warning_records (array, LOAD FAILED only, present when any) -- the full
  warnings ASDF refused a file the load compiled for (a dependency's too), as
  load-system's warning_records: each with fails_compile true and, where the
  compiler has a place, file, line and form.  The summary lists them with their places under
  Warnings, and its hint says to fix the file, as it does for a file that did
  not compile for an error alone -- or, for package variance alone, to get a
  fresh worker
- framework (string)
- duration_ms (integer)
- stdout (string, present when non-empty) — captured test standard output
- stderr (string, present when non-empty) — captured test error output
- debug_output (string, present when non-empty) — output written to *test-debug-output* stream
NOTE: stdout/stderr are in structured fields only, NOT shown in the summary text.
To include debug prints in the visible summary, write to *test-debug-output*:
  (format cl-mcp/src/test-runner-core:*test-debug-output* \"debug: ~A~%\" value)
- failures_index has one entry per failing test for the first 30 tests. Each
  has test_name, failures, object_id and, where known, package and test_id
  (the qualified name). Rove source files are relative to the project root
  under it and absolute elsewhere
- failures_index_rest gives failures, tests and the object_id of a table
  keyed by qualified test name when available
- failed_tests and passed_tests have separate size budgets. If failures
  overflow, long fields are shortened first (values_omitted counts any
  dropped assertion values). Check failed_tests_omitted and
  passed_tests_omitted for the number of entries left out. Read full
  details via the failure ids or passed_tests_object_id. If the report still
  risks exceeding the worker limit, report_object_id holds the larger report
- failed_tests (array of objects with fields:)
  - test_name (string) — bare name of the failing test
  - package and test_id (strings, when known) give the package and qualified name
  - description (string) — assertion description (Rove) or the test's docstring (FiveAM)
  - form (string) — the assertion form expression, printed as the test's package
    reads it (Rove, FiveAM)
  - values (array of strings) — evaluated argument values (Rove, prove)
  - reason (string) — error reason or condition message
  - source (object) — source location with file and line (Rove only; FiveAM
    records no source location for a test, so use test_name and description)

Examples:
  Run all tests: system='cl-mcp/tests/clhs-test'
  Run single test: system='cl-mcp/tests/clhs-test' test='cl-mcp/tests/clhs-test::clhs-lookup-symbol-returns-hash-table'
  Run selected tests: system='cl-mcp/tests/clhs-test' tests=['cl-mcp/tests/clhs-test::clhs-lookup-symbol-returns-hash-table']"
  :args ((system :type :string :required nil
                 :description "System name to test (e.g., 'my-project/tests'). Omit for systems.")
         (systems :type :array :item-type :string :required nil
                  :description "1 to 128 distinct test systems (65536 characters total) to
reload together and run in order. Use instead of system.")
         (framework :type :string :required nil
                    :description "Force framework: 'rove', 'fiveam', 'prove', 'asdf', or 'auto'
(default: auto-detect from the system's :depends-on). Any other value runs the ASDF fallback")
         (clean :type :boolean :default nil
                :description "Rebuild and test in a fresh worker. Keep the session intact and
report differences from the live image when available.")
         (discover-only :type :boolean :default nil
                        :description "List test names without executing tests. Rove and FiveAM
only. Omit test and tests, then pass names from the result to a second call.")
         (test :type :string :required nil
               :description "Run only this specific test, written 'package::test-name' (double
colon). Rove and FiveAM only; exclusive with tests")
         (tests :type :array :required nil
                :description "Run only these specific tests (array of 'package::test-name'). Rove
and FiveAM only; exclusive with test")
         (timeout-seconds :type :number :positive t
                          :description "Positive seconds to wait for the test run to complete
(default: 300). Increase for large test suites."))
  :body
  (progn
    (validate-test-targets args)
    (when systems
      (let ((params (make-ht "systems" (coerce systems 'vector) "framework" framework
                             "timeout_seconds" timeout-seconds)))
        (return-from run-tests-handler
          (%publish-test-report
           (with-proxy-dispatch (id "worker/run-tests" params)
             (result id (run-test-batch systems framework
                                        (or (coerce-timeout-seconds timeout-seconds) 300))))
           (protocol-version state)))))
    (let ((params (make-ht "system" system
                           "framework" framework
                           "discover_only" discover-only
                           "test" test
                           "tests" tests
                           "timeout_seconds" timeout-seconds)))
      (%publish-test-report
       (if clean
           (result id (run-clean-tests state id params))
           (with-proxy-dispatch (id "worker/run-tests" params)
             (let ((effective-timeout (or (coerce-timeout-seconds timeout-seconds) 300)))
               (multiple-value-bind (test-result status thread-leaked)
                   (call-with-test-run-deadline
                    (lambda ()
                      (run-tests system
                                 :framework framework
                                 :discover-only discover-only
                                 :test test
                                 :tests tests))
                    effective-timeout)
                 (result id
                         (build-run-tests-response
                          (ecase status
                            (:ok test-result)
                            (:timeout (make-timeout-result test-result
                                                           :thread-leaked thread-leaked))
                            ;; Re-signal so real failures stay visible instead of
                            ;; being reported as a bogus test result.
                            (:error (error test-result)))))))))
       (protocol-version state)))))
