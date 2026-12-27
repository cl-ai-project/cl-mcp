;;;; tests/test-runner-test.lisp

(defpackage #:cl-mcp/tests/test-runner-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok #:signals)
  (:import-from #:cl-mcp/src/test-runner
                #:run-tests
                #:detect-test-framework)
  ;; Load clhs-test system so we can use it as a test subject
  ;; NOTE: Do NOT import from helper test packages (test-runner-test-failures, etc.)
  ;; as that would register their intentionally-failing tests with Rove
  (:import-from #:cl-mcp/tests/clhs-test)
  (:import-from #:cl-mcp/src/tools/response-builders
                #:build-run-tests-response))

(in-package #:cl-mcp/tests/test-runner-test)

;;; ---------------------------------------------------------------------------
;;; Framework Detection Tests
;;; ---------------------------------------------------------------------------

(deftest detect-test-framework-finds-rove
  (testing "detect-test-framework returns :rove when rove is loaded"
    ;; Rove is loaded since we're using it for tests
    (ok (eq :rove (detect-test-framework "any-system")))))

(deftest disposable-reports-omit-worker-handles
  (let* ((failures
           (coerce
            (loop for i below 35
                  collect (cl-mcp/src/tools/helpers:make-ht
                           "test_name" (format nil "failed-~D" i)
                           "reason" (make-string 1800 :initial-element #\x)))
            'vector))
         (input (cl-mcp/src/tools/helpers:make-ht
                 "failed" 35 "framework" "rove" "failed_tests" failures
                 "available_tests" (make-array 22 :initial-element "name")))
         (normal (build-run-tests-response input))
         (reply (build-run-tests-response input :retain-objects nil))
         (text (gethash "text" (aref (gethash "content" reply) 0))))
    (ok (gethash "object_id" (aref (gethash "failures_index" normal) 0)))
    (ok (gethash "available_tests_object_id" normal))
    (ok (equal "fail" (gethash "verdict" reply)))
    (ok (= 30 (length (gethash "failures_index" reply))))
    (ok (eql 5 (gethash "tests" (gethash "failures_index_rest" reply))))
    (ok (eql 2 (gethash "available_tests_omitted" reply)))
    (ok (not (search "object_id" (cl-mcp/src/utils/sanitize:encode-json-line reply))))
    (ok (not (search "object-id" text)))
    (ok (not (search "inspect-object" text)))
    (ok (search "available_tests" text))))

(deftest detect-test-framework-prefers-the-systems-own-dependency
  (testing "a FiveAM system is detected as FiveAM even with Rove in the image"
    ;; This suite already has Rove loaded. A FiveAM system must select its
    ;; own backend even when the worker has another framework in memory.
    (let* ((tmp-dir
             (uiop:ensure-directory-pathname
              (uiop:merge-pathnames*
               (format nil "cl-mcp-detect-~A-~A/"
                       (get-universal-time) (random 100000))
               (uiop:temporary-directory))))
           (system-name "detect-probe-fiveam")
           (test-system (format nil "~A/tests" system-name))
           (asd-path (uiop:merge-pathnames*
                      (format nil "~A.asd" system-name) tmp-dir)))
      (ok (find-package :rove) "precondition: Rove is loaded in this image")
      (unwind-protect
           (progn
             (ensure-directories-exist tmp-dir)
             (with-open-file (s asd-path :direction :output
                                         :if-exists :supersede)
               (format s "(asdf:defsystem ~S)~%" system-name)
               (format s "(asdf:defsystem ~S :depends-on (\"fiveam\"))~%"
                       test-system))
             (asdf:load-asd asd-path)
             (ok (eq :fiveam (detect-test-framework test-system))
                 "the declared dependency decides, not the loaded packages")
             (ok (eq :rove (detect-test-framework "no-such-system-xyzzy"))
                 "an unresolvable system still falls back to the image"))
        (ignore-errors (asdf:clear-system test-system))
        (ignore-errors (asdf:clear-system system-name))
        (ignore-errors (uiop:delete-directory-tree tmp-dir :validate t))))))

(deftest detect-test-framework-observes-without-building
  (testing "detection loads nothing and prints nothing"
    ;; Detection walks the dependency graph.  Resolving a name with
    ;; ASDF:FIND-SYSTEM would load the .asd, and a .asd may carry
    ;; :DEFSYSTEM-DEPENDS-ON, which compiles and loads whole systems.
    (let ((before (length (asdf:already-loaded-systems)))
          (out (make-string-output-stream))
          (err (make-string-output-stream)))
      (let ((*standard-output* out) (*error-output* err))
        (detect-test-framework "cl-mcp/tests"))
      (ok (= before (length (asdf:already-loaded-systems)))
          "detection must not load a system")
      (ok (zerop (length (get-output-stream-string out)))
          "nor write to stdout")
      (ok (zerop (length (get-output-stream-string err)))
          "nor to stderr"))))

(deftest detect-test-framework-prefers-a-direct-declaration
  (testing "a framework inherited through a library does not win"
    ;; A FiveAM test system can depend on a library that uses Rove.
    ;; The direct declaration identifies the framework for this system.
    (let* ((tmp-dir
             (uiop:ensure-directory-pathname
              (uiop:merge-pathnames*
               (format nil "cl-mcp-inherit-~A-~A/"
                       (get-universal-time) (random 100000))
               (uiop:temporary-directory))))
           (asd-path (uiop:merge-pathnames* "twi.asd" tmp-dir)))
      (unwind-protect
           (progn
             (ensure-directories-exist tmp-dir)
             (with-open-file (s asd-path :direction :output
                                         :if-exists :supersede)
               (format s "(asdf:defsystem \"twi-lib\" :depends-on (\"rove\"))~%")
               (format s "(asdf:defsystem \"twi\" :depends-on (\"twi-lib\"))~%")
               (format s "(asdf:defsystem \"twi/tests\"~%")
               (format s "  :depends-on (\"twi\" \"fiveam\"))~%")
               (format s "(asdf:defsystem \"twi-umbrella/tests\"~%")
               (format s "  :depends-on (\"twi/tests\"))~%"))
             (handler-bind ((warning #'muffle-warning))
               (asdf:load-asd asd-path))
             (ok (eq :fiveam (detect-test-framework "twi/tests"))
                 "the direct fiveam declaration beats the inherited rove")
             (ok (eq :rove (detect-test-framework "twi-umbrella/tests"))
                 "a system declaring none falls back to the transitive set"))
        (dolist (s '("twi-umbrella/tests" "twi/tests" "twi" "twi-lib"))
          (ignore-errors (asdf:clear-system s)))
        (ignore-errors (uiop:delete-directory-tree tmp-dir :validate t))))))

;;; ---------------------------------------------------------------------------
;;; Result Structure Tests
;;; ---------------------------------------------------------------------------

(deftest run-tests-returns-hash-table
  (testing "run-tests returns a hash table"
    (let ((result (run-tests "cl-mcp/tests/clhs-test")))
      (ok (hash-table-p result)))))

(deftest run-tests-contains-required-fields
  (testing "run-tests result contains required structured fields"
    (let ((result (run-tests "cl-mcp/tests/clhs-test")))
      (ok (integerp (gethash "passed" result)))
      (ok (integerp (gethash "failed" result)))
      (ok (integerp (gethash "duration_ms" result)))
      (ok (string= "rove" (gethash "framework" result)))
      (let ((failures (gethash "failed_tests" result)))
        (ok (vectorp failures) "failed_tests should be an array")
        (ok (= 0 (length failures))
            "successful suite should return empty failed_tests")))))

(deftest run-tests-contains-duration
  (testing "run-tests result contains duration_ms"
    (let ((result (run-tests "cl-mcp/tests/clhs-test")))
      (ok (gethash "duration_ms" result))
      (ok (numberp (gethash "duration_ms" result))))))

;;; ---------------------------------------------------------------------------
;;; Passing Tests
;;; ---------------------------------------------------------------------------

(deftest run-tests-reports-passing-tests
  (testing "run-tests correctly reports passing tests"
    (let ((result (run-tests "cl-mcp/tests/clhs-test")))
      ;; clhs-test should pass
      (ok (>= (gethash "passed" result) 0))
      (ok (= 0 (gethash "failed" result))))))

(deftest run-tests-captures-stdout
 (testing "run-tests includes stdout from test execution"
  (let ((result (run-tests "cl-mcp/tests/test-runner-test-stdout")))
    (ok (= 0 (gethash "failed" result)) "Helper test should pass")
    (let ((stdout (gethash "stdout" result)))
      (cond
        ;; Cross-suite umbrella execution can fail to capture stdout from a
        ;; nested rove:run on some SBCL versions (the outer rove run binds
        ;; *standard-output* before our inner let does).  When that happens
        ;; the helper test still ran successfully (failed=0 above), so skip
        ;; the capture-specific assertions instead of failing the whole run.
        ((null stdout)
         (rove:skip "stdout not captured (nested rove:run limitation)"))
        (t
         (ok (stringp stdout) "stdout should be present as a string")
         (ok (search "DEBUG-MARKER-12345" stdout)
          "stdout should contain the debug output from the test")))))))

(deftest run-tests-bounds-what-a-chatty-suite-costs
  (testing "a suite printing far past the limit is capped, and says so"
    ;; The limit governs what is *held*, not only what is reported.  Captured
    ;; into a STRING-OUTPUT-STREAM and truncated afterwards, a suite emitting
    ;; 40 million characters cost 367 MB of heap to report 50 KB of it, and
    ;; under a 256 MB dynamic space the run died with HEAP-EXHAUSTED-ERROR
    ;; while materialising the string -- in a fifth of a second, so the run
    ;; deadline was no protection either.
    (let ((result (run-tests "cl-mcp/tests/test-runner-test-chatty")))
      (ok (= 0 (gethash "failed" result)) "the helper test itself passes")
      (let ((stdout (gethash "stdout" result)))
        (cond
          ;; Same nested-rove caveat as RUN-TESTS-CAPTURES-STDOUT above.
          ((null stdout)
           (rove:skip "stdout not captured (nested rove:run limitation)"))
          (t
           (ok (<= (length stdout)
                   (+ cl-mcp/src/test-runner-core:*max-test-output-length*
                      100))
               (format nil "reported ~D chars for a limit of ~D"
                       (length stdout)
                       cl-mcp/src/test-runner-core:*max-test-output-length*))
           ;; The note has to carry the true total, not the retained length:
           ;; that number is the only evidence the caller gets about how much
           ;; was dropped, and reporting the kept size would read as "nothing
           ;; was lost".  The fixture emits 400 000 characters of its own.
           (let ((marker (search "(truncated, " stdout)))
             (ok marker "the note is present")
             (let ((total (and marker
                               (parse-integer stdout
                                              :start (+ marker 12)
                                              :junk-allowed t))))
               (ok (and total (>= total 400000))
                   (format nil "the note reports the real total (~A)"
                           total))))))))))

(deftest run-tests-selected-counts-tests-not-assertions
  (let ((system "cl-mcp/tests/test-runner-test-counts")
        (pkg "cl-mcp/tests/test-runner-test-counts::")
        (names '("three-passing-assertions" "two-passing-assertions"
                 "one-of-three-assertions-fails" "nested-testing-blocks" "only-skipped"
                 "skip-inside-testing" "passes-and-skips")))
    (flet ((selected (&rest names)
             (run-tests system :tests (mapcar (lambda (name) (concatenate 'string pkg name))
                                              names)))
           (counts (result)
             (list (gethash "passed" result) (gethash "failed" result)
                   (or (gethash "pending" result) 0)))
           (skipped (result)
             (map 'list (lambda (entry) (string-downcase (gethash "test_name" entry)))
                  (or (gethash "skipped_tests" result) #()))))
      (let ((all (apply #'selected names))
            (whole (run-tests system)))
        (testing "a selected Rove run counts tests, as a whole-system run does"
          (ok (equal '(4 1 2) (counts all))
              "seven tests: four checked something, one failed, two only skipped")
          (ok (equal (counts whole) (counts all))
              "selecting every test reports what the whole-system run reports")
          (ok (equal (sort (skipped whole) #'string<) (sort (skipped all) #'string<))
              "and the same skipped tests")
          (ok (= 1 (length (gethash "failed_tests" all)))
              "failure details still name the failing assertion"))
        (testing "one test is one, however it is built"
          (ok (equal '(1 0 0) (counts (selected "three-passing-assertions")))
              "several assertions")
          (ok (equal '(1 0 0) (counts (selected "nested-testing-blocks")))
              "nested testing blocks"))
        (testing "a skip is never reported as a check that passed"
          (let ((only (selected "only-skipped")))
            (ok (equal '(0 0 1) (counts only)) "a test that only skips is pending")
            (ok (equal '("only-skipped") (skipped only)))
            (ok (equalp #("nothing to check yet")
                        (gethash "reasons" (aref (gethash "skipped_tests" only) 0)))
                "with the reason it gave"))
          (ok (equal '(0 0 1) (counts (selected "skip-inside-testing")))
              "however deep inside testing blocks the skip is")
          (let ((mixed (selected "passes-and-skips")))
            (ok (equal '(1 0 0) (counts mixed))
                "a test that checked something and skipped the rest passed")
            (ok (equal '("passes-and-skips") (skipped mixed))
                "but its skip is still reported")))))))

(deftest run-tests-response-says-when-everything-was-skipped
  (let ((only (build-run-tests-response
               (run-tests "cl-mcp/tests/test-runner-test-counts"
                          :test "cl-mcp/tests/test-runner-test-counts::only-skipped")))
        (mixed (build-run-tests-response
                (run-tests "cl-mcp/tests/test-runner-test-counts"
                           :test "cl-mcp/tests/test-runner-test-counts::passes-and-skips"))))
    (flet ((text (response) (gethash "text" (aref (gethash "content" response) 0))))
      (testing "nothing checked is not a pass"
        (ok (null (search "✓ PASS" (text only))))
        (ok (search "SKIPPED" (text only)))
        (ok (search "nothing to check yet" (text only)) "the reason is in the text"))
      (testing "a pass that skipped something says so"
        (ok (search "✓ PASS" (text mixed)))
        (ok (search "Skipped" (text mixed)))
        (ok (search "the rest needs a network" (text mixed)))
        (ok (= 1 (length (gethash "skipped_tests" mixed))))))))

(deftest run-tests-skipped-list-says-each-tests-outcome
  ;; The Skipped list held pending tests and tests that passed the rest alike,
  ;; with nothing to tell them apart.
  (let* ((result (run-tests "cl-mcp/tests/test-runner-test-counts"
                            :tests '("cl-mcp/tests/test-runner-test-counts::only-skipped"
                                     "cl-mcp/tests/test-runner-test-counts::passes-and-skips")))
         (statuses (map 'list (lambda (entry)
                                (cons (string-downcase (gethash "test_name" entry))
                                      (gethash "status" entry)))
                        (gethash "skipped_tests" result)))
         (text (gethash "text" (aref (gethash "content" (build-run-tests-response result)) 0))))
    (ok (equal "pending" (cdr (assoc "only-skipped" statuses :test #'string=))) statuses)
    (ok (equal "passed" (cdr (assoc "passes-and-skips" statuses :test #'string=))))
    (ok (search "ONLY-SKIPPED (pending) —" text) text)
    (ok (search "PASSES-AND-SKIPS (passed the rest) —" text))))

(deftest run-tests-selected-captures-stdout
 (testing "run-tests with :test captures stdout"
  (let ((result
         (run-tests "cl-mcp/tests/test-runner-test-stdout" :test
          "cl-mcp/tests/test-runner-test-stdout::stdout-capture-test")))
    (ok (= 0 (gethash "failed" result)))
    (let ((stdout (gethash "stdout" result)))
      (cond
        ((null stdout)
         (rove:skip "stdout not captured (nested rove:run limitation)"))
        (t
         (ok (stringp stdout) "stdout should be present")
         (ok (search "DEBUG-MARKER-12345" stdout)
          "stdout should contain the debug output")))))))

(deftest run-tests-captures-debug-output
  (testing "run-tests includes debug_output from *test-debug-output* stream"
    (let ((result (run-tests "cl-mcp/tests/test-runner-test-debug-output")))
      (ok (= 0 (gethash "failed" result)) "Helper test should pass")
      (let ((debug-out (gethash "debug_output" result)))
        (ok (stringp debug-out) "debug_output should be present as a string")
        (ok (search "DEBUG-STREAM-MARKER-98765" debug-out)
            "debug_output should contain the debug stream output")))))

(deftest run-tests-selected-captures-debug-output
  (testing "run-tests with :test captures debug_output"
    (let ((result (run-tests "cl-mcp/tests/test-runner-test-debug-output"
                             :test "cl-mcp/tests/test-runner-test-debug-output::debug-output-capture-test")))
      (ok (= 0 (gethash "failed" result)))
      (let ((debug-out (gethash "debug_output" result)))
        (ok (stringp debug-out) "debug_output should be present")
        (ok (search "DEBUG-STREAM-MARKER-98765" debug-out)
            "debug_output should contain the debug stream output")))))

(deftest run-tests-content-text-excludes-stdout
 (testing
  "content text does not contain raw stdout (kept in structured field only)"
  (let* ((result (run-tests "cl-mcp/tests/test-runner-test-stdout"))
         (resp (build-run-tests-response result))
         (text (gethash "text" (aref (gethash "content" resp) 0)))
         (captured-stdout (gethash "stdout" resp)))
    (cond
      ((null captured-stdout)
       (rove:skip "stdout not captured (nested rove:run limitation)"))
      (t
       (ok (search "DEBUG-MARKER-12345" captured-stdout)
        "stdout structured field should contain the marker")
       (ok (not (search "DEBUG-MARKER-12345" text))
        "content text should not contain raw stdout"))))))

(deftest run-tests-content-text-includes-debug-output
  (testing "content text includes debug_output from *test-debug-output*"
    (let* ((result (run-tests "cl-mcp/tests/test-runner-test-debug-output"))
           (resp (build-run-tests-response result))
           (text (gethash "text" (aref (gethash "content" resp) 0))))
      (ok (search "DEBUG-STREAM-MARKER-98765" text)
          "content text should include debug output"))))

;;; ---------------------------------------------------------------------------
;;; Failure Details Tests
;;; ---------------------------------------------------------------------------

(deftest run-tests-captures-failure-details
  (testing "run-tests captures failure details for failed tests"
    (let ((result (run-tests "cl-mcp/tests/test-runner-test-failures")))
      (ok (> (gethash "failed" result) 0) "Should have failures")
      (let ((failures (gethash "failed_tests" result)))
        (ok (vectorp failures) "failed_tests should be an array")
        (ok (> (length failures) 0) "Should have at least one failure")
        (let ((first-failure (aref failures 0)))
          (ok (gethash "test_name" first-failure)
              "Failure should include test_name")
          (multiple-value-bind (reason presentp)
              (gethash "reason" first-failure)
            (ok (or (not presentp) (stringp reason))
                "Failure reason should be absent or a string")))))))

(deftest run-tests-failure-reason-is-string
  (testing "run-tests converts error conditions to strings in failure reason"
    (let ((result (run-tests "cl-mcp/tests/test-runner-test-failures")))
      (let* ((failures (gethash "failed_tests" result))
             (failure (aref failures 0))
             (reason (gethash "reason" failure)))
        ;; reason may be nil for assertion failures, but if present must be string
        (ok (or (null reason) (stringp reason))
            "Reason should be nil or a string, not a condition object")))))

;;; ---------------------------------------------------------------------------
;;; Error Handling During Test Execution
;;; ---------------------------------------------------------------------------

(deftest run-tests-handles-error-during-execution
  (testing "run-tests captures errors signaled during test execution"
    (let ((result (run-tests "cl-mcp/tests/test-runner-test-error")))
      (ok (= 0 (gethash "passed" result)) "Should have no passed tests")
      (ok (= 1 (gethash "failed" result)) "Should have one failed test")
      (let* ((failures (gethash "failed_tests" result))
             (failure (aref failures 0))
             (reason (gethash "reason" failure)))
        (ok (stringp reason) "Reason should be a string, not a condition object")))))

(deftest run-tests-reports-an-escaping-error-by-its-class-and-frame
  ;; An error escaping a deftest was printed "Form: T" -- Rove's placeholder --
  ;; with the report alone, and a NIL form was left out as if unknown.
  (let* ((result (run-tests "cl-mcp/tests/test-runner-test-signal"))
         (failures (coerce (gethash "failed_tests" result) 'list))
         (escaped (find "ERROR-ESCAPES" failures
                        :key (lambda (f) (gethash "test_name" f)) :test #'string=))
         (nil-form (find "NIL-FORM-FAILS" failures
                         :key (lambda (f) (gethash "test_name" f)) :test #'string=))
         (text (gethash "text" (aref (gethash "content" (build-run-tests-response result)) 0))))
    (ok (and escaped nil-form) (format nil "both failures: ~S" failures))
    (testing "the escaping error"
      (ok (null (gethash "form" escaped)) "no placeholder form")
      (ok (equal "QUEUE-EMPTY: Queue queue is empty." (gethash "reason" escaped))
          (gethash "reason" escaped))
      (ok (search "DEQUEUE-EMPTY" (or (gethash "error_frame" escaped) ""))
          (gethash "error_frame" escaped))
      (ok (search "Error: QUEUE-EMPTY: Queue queue is empty." text) text)
      (ok (search "In: DEQUEUE-EMPTY" text))
      (ok (null (search "Form: T" text))))
    (testing "a NIL form"
      (ok (equal "NIL" (gethash "form" nil-form))))
    (testing "a frame of CL's or of the runner's is never named"
      ;; The printed call was matched by prefix, so LENGTH, and below the
      ;; test's own frame Rove's or ASDF's (RUN-SYSTEM, LOAD), were named.
      (let* ((in-cl (find "CL-FUNCTION-ERRS" failures
                          :key (lambda (f) (gethash "test_name" f)) :test #'string=))
             (frame (and in-cl (gethash "error_frame" in-cl))))
        (ok in-cl)
        (ok (or (null frame)
                (notany (lambda (name) (search name frame))
                        '("LENGTH" "RUN-SYSTEM" "LOAD" "ROVE" "ASDF")))
            frame)))))

(deftest rove-frames-kept-as-text-name-the-tests-own-code
  ;; Since 2026-12 Rove keeps an error's frames on SBCL as printed calls, not as
  ;; dissect's objects.  Given as text here, so this runs on every Rove; a run has
  ;; them printed in KEYWORD, so each name but a keyword has its package.
  (let ((here (find-package '#:cl-mcp/tests/test-runner-test)))
    (flet ((frame-of (&rest stacks)
             (cl-mcp/src/test-runner/rove-report::%rove-first-user-frame stacks here)))
      (testing "the first frame of the test's code is named, without its arguments"
        (ok (equal "ALEXANDRIA:FLATTEN"
                   (frame-of "0: (COMMON-LISP:ERROR \"boom\")"
                             "1: (SB-KERNEL:INTERNAL-ERROR #<unknown> 3)"
                             "2: (ALEXANDRIA:FLATTEN \"a (b) c\" #<FUNCTION (LAMBDA (X)) {10}>)"
                             "3: (ALEXANDRIA:CURRY 1)"))))
      (testing "a method and a local function are told by the name they belong to"
        (ok (equal "(:METHOD ALEXANDRIA:FLATTEN (INTEGER))"
                   (frame-of
                    "0: ((:METHOD ALEXANDRIA:FLATTEN (COMMON-LISP:INTEGER)) 3) [fast-method]")))
        (ok (equal "ALEXANDRIA:CURRY"
                   (frame-of "0: ((COMMON-LISP:LABELS SB-IMPL::WALK :IN SB-IMPL::%MAP) 1)"
                             "1: (ALEXANDRIA:CURRY 1)"))))
      (testing "a name is written as the test's package reads it, whatever is current"
        (let ((*package* (find-package '#:alexandria)))
          (ok (equal "%SUMMARY-TEXT"
                     (frame-of "0: (COMMON-LISP:LENGTH 3)"
                               "1: (CL-MCP/TESTS/TEST-RUNNER-TEST::%SUMMARY-TEXT 3)")))
          (ok (equal "ALEXANDRIA:FLATTEN" (frame-of "0: (ALEXANDRIA:FLATTEN 3)")))))
      (testing "Rove's own frame ends the walk"
        (ok (null (frame-of "0: (COMMON-LISP:LENGTH 3)" "1: (ROVE:RUN :X)"
                            "2: (ALEXANDRIA:CURRY 1)"))))
      (testing "what names no symbol of this image is shown as printed, and not interned"
        (ok (equal "ALEXANDRIA::ZZQQ-NO-SUCH-NAME"
                   (frame-of "0: (ALEXANDRIA::ZZQQ-NO-SUCH-NAME 1)")))
        (ok (null (find-symbol "ZZQQ-NO-SUCH-NAME" '#:alexandria)))
        (ok (equal "(LAMBDA (#:X &OPTIONAL (#:Y #\\() (#:Z 1.5)) :IN \"/tmp/a (b.lisp\")"
                   (frame-of
                    (concatenate 'string
                                 "0: ((COMMON-LISP:LAMBDA (#:X COMMON-LISP:&OPTIONAL (#:Y #\\()"
                                 " (#:Z 1.5)) :IN \"/tmp/a (b.lisp\") 3)")))))
      (testing "text that is no printed call is passed over"
        (ok (equal "ALEXANDRIA:CURRY"
                   (frame-of "" "garbage" "0: (" "1: ((COMMON-LISP:LAMBDA (X" "2: (#<broken> 1)"
                             "3: (\"foreign function: call_into_c\")" "4: ()"
                             "5: (ALEXANDRIA:CURRY 1)")))))))

(deftest run-tests-handles-undefined-function
  (testing "run-tests captures undefined function errors"
    (let ((result (run-tests "cl-mcp/tests/test-runner-test-undefined")))
      (ok (= 0 (gethash "passed" result)) "Should have no passed tests")
      (ok (= 1 (gethash "failed" result)) "Should have one failed test")
      (let* ((failures (gethash "failed_tests" result))
             (failure (aref failures 0))
             (reason (gethash "reason" failure)))
        (ok (stringp reason) "Reason should be a string")))))

;;; ---------------------------------------------------------------------------
;;; Error Handling Tests - Missing Suite
;;; ---------------------------------------------------------------------------

(deftest run-tests-errors-on-missing-suite
 (testing "run-tests reports load-error framework for non-existent suite"
  (let ((result (run-tests "non-existent-test-suite-xyz")))
    (ok (hash-table-p result))
    (ok (string= "load-error" (gethash "framework" result))
     "framework should be load-error when suite cannot be loaded")
    (ok (>= (gethash "failed" result) 1)
     "load failure is reported as at least one failed test")
    (ok (zerop (gethash "passed" result))
     "no passes when the suite cannot be loaded"))))

;;; ---------------------------------------------------------------------------
;;; Framework Parameter Tests
;;; ---------------------------------------------------------------------------

(deftest run-tests-accepts-framework-parameter
  (testing "run-tests accepts framework parameter"
    ;; Force rove framework
    (let ((result (run-tests "cl-mcp/tests/clhs-test" :framework "rove")))
      (ok (string= "rove" (gethash "framework" result))))))

(deftest run-tests-asdf-fallback
  (testing "run-tests falls back to asdf and keeps structured response fields"
    ;; Force unknown framework - should fall back to asdf
    (let ((result (run-tests "cl-mcp/tests/clhs-test" :framework "unknown")))
      (ok (string= "asdf" (gethash "framework" result)))
      (ok (integerp (gethash "passed" result)))
      (ok (integerp (gethash "failed" result)))
      (ok (integerp (gethash "duration_ms" result)))
      (ok (vectorp (gethash "failed_tests" result)))
      (ok (member (gethash "success" result) '(t nil))))))

(deftest run-tests-single-test-runs-only-target
  (testing "run-tests runs only the specified single test"
    (let ((result (run-tests "cl-mcp/tests/clhs-test"
                             :test "cl-mcp/tests/clhs-test::clhs-lookup-symbol-with-hyphen")))
      ;; The target skips where the :clhs library is missing (CI), and a test
      ;; that only skips counts as pending, not passed: count what ran.
      (ok (= 1 (+ (gethash "passed" result) (gethash "pending" result 0))))
      (ok (= 0 (gethash "failed" result))))))

(deftest run-tests-single-test-loads-target-system-package
  (testing "run-tests loads the target test system before selective execution"
    (let ((result (run-tests
                   "cl-mcp/tests/utils/strings-test"
                   :framework "rove"
                   :test
                   "cl-mcp/tests/utils/strings-test::ensure-trailing-newline-adds-newline")))
      (ok (= 1 (gethash "passed" result)))
      (ok (= 0 (gethash "failed" result))))))

(deftest run-tests-tests-array-runs-selected-tests
  (testing "run-tests runs only tests listed in :tests"
    (let ((result (run-tests "cl-mcp/tests/clhs-test"
                             :tests '("cl-mcp/tests/clhs-test::clhs-lookup-symbol-with-hyphen"
                                      "cl-mcp/tests/clhs-test::clhs-lookup-format-as-symbol"))))
      ;; Both targets skip where the :clhs library is missing (CI): count
      ;; what ran, passed or only skipped.
      (ok (= 2 (+ (gethash "passed" result) (gethash "pending" result 0))))
      (ok (= 0 (gethash "failed" result))))))

(deftest run-tests-framework-auto-detects
  (testing "run-tests treats framework=auto as automatic detection"
    (let ((result (run-tests "cl-mcp/tests/clhs-test" :framework "auto")))
      (ok (string= "rove" (gethash "framework" result))))))

(deftest run-tests-rejects-test-and-tests-together
  (testing "run-tests signals error when test and tests are both provided"
    (ok (signals (run-tests "cl-mcp/tests/clhs-test"
                            :test "cl-mcp/tests/clhs-test::clhs-lookup-symbol-with-hyphen"
                            :tests '("cl-mcp/tests/clhs-test::clhs-lookup-format-as-symbol"))))))

(deftest run-tests-tests-array-rejects-nil-element
  (testing "run-tests reports NIL entries in :tests as a structured :unresolved result"
    (let ((result (run-tests "cl-mcp/tests/clhs-test" :tests '(nil))))
      (ok (hash-table-p result))
      (ok (string= "unresolved" (gethash "framework" result))
          "a NIL test entry yields a structured :unresolved result, not an RPC error")
      (ok (>= (gethash "failed" result) 1)
          "unresolved resolution is reported as at least one failure")
      (ok (zerop (gethash "passed" result))
          "no passes when the test name cannot be resolved"))))

(deftest run-tests-failure-includes-assertion-details
  (testing "run-tests includes description, form, and values in failure details"
    (let* ((result (run-tests "cl-mcp/tests/test-runner-test-failures"))
           (failures (gethash "failed_tests" result))
           (failure (aref failures 0)))
      (ok (> (length failures) 0) "Should have failures")
      (ok (gethash "test_name" failure) "Should have test_name")
      ;; These come from (ok (= 1 2) "1 should equal 2") in the helper
      (let ((desc (gethash "description" failure)))
        (ok (stringp desc) "Should include assertion description")
        (ok (search "1 should equal 2" desc)
            "Description should contain the ok message"))
      (let ((form (gethash "form" failure)))
        (ok (stringp form) "Should include assertion form")
        (ok (search "= 1 2" form)
            "Form should contain the assertion expression"))
      ;; reason may be NIL for simple (ok ...) assertions; just check it doesn't error
      (ok (or (null (gethash "reason" failure))
              (stringp (gethash "reason" failure)))
          "reason should be nil or a string"))))

(deftest failure-detail-prints-form-and-values-as-source
  (testing "a string value stays distinguishable from a number printing the same"
    ;; PRINC-TO-STRING stood here once and reported the failing (equal "6" 6)
    ;; as the visibly true (EQUAL 6 6), with "6" and 6 as the same Got: entry.
    (let ((detail (cl-mcp/src/test-runner/result::make-failure-detail
                   :test-name "t"
                   :form '(equal "6" 6)
                   :values (list "6" 6))))
      (ok (search "\"6\"" (gethash "form" detail))
          "the string literal keeps its quotes in the form")
      (ok (equal '("\"6\"" "6") (coerce (gethash "values" detail) 'list))
          "and the two values no longer print as one and the same")))
  (testing "a keyword keeps its colon"
    (let ((detail (cl-mcp/src/test-runner/result::make-failure-detail
                   :test-name "t"
                   :form '(make-instance 'rect :width 2))))
      (ok (search ":WIDTH" (gethash "form" detail))
          "an initarg printed without its colon is not readable-back code")))
  (testing "a form that is itself a string still keeps its quotes"
    ;; Rove records the quoted form a user wrote, so (ng "truthy") records the
    ;; string itself.  Passing a string through as already-rendered text would
    ;; print it as the bare, symbol-looking truthy -- the very confusion this
    ;; function exists to avoid.
    (let ((detail (cl-mcp/src/test-runner/result::make-failure-detail
                   :test-name "t" :form "truthy")))
      (ok (equal "\"truthy\"" (gethash "form" detail)))))
  ;; The next three run from CL-USER, as the runner does, so that a pass
  ;; cannot come from *PACKAGE* already being this test package.
  (testing "symbols print as the test's own package reads them"
    ;; Printed from CL-USER, a test's local came out as PKG::NAME.
    (let ((*package* (find-package '#:cl-user)))
      (let ((detail (cl-mcp/src/test-runner/result::make-failure-detail
                     :test-name "t" :form '(= 1 probe-local) :values '(probe-local)
                     :package (find-package '#:cl-mcp/tests/test-runner-test))))
        (ok (equal "(= 1 PROBE-LOCAL)" (gethash "form" detail)))
        (ok (equal '("PROBE-LOCAL") (coerce (gethash "values" detail) 'list))))))
  (testing "without a package the form keeps qualifying what CL-USER cannot read"
    (let ((*package* (find-package '#:cl-user)))
      (let ((detail (cl-mcp/src/test-runner/result::make-failure-detail
                     :test-name "t" :form '(= 1 probe-local))))
        (ok (equal "(= 1 CL-MCP/TESTS/TEST-RUNNER-TEST::PROBE-LOCAL)"
                   (gethash "form" detail))))))
  (testing "a reason that is a condition is printed relative to the same package"
    (let ((*package* (find-package '#:cl-user)))
      (let ((detail (cl-mcp/src/test-runner/result::make-failure-detail
                     :test-name "t"
                     :reason (make-condition 'simple-error
                                             :format-control "~S is unbound"
                                             :format-arguments '(probe-local))
                     :package (find-package '#:cl-mcp/tests/test-runner-test))))
        ;; With its class in front: the report alone hides what was signalled.
        (ok (equal "SIMPLE-ERROR: PROBE-LOCAL is unbound" (gethash "reason" detail)))))
    (let ((detail (cl-mcp/src/test-runner/result::make-failure-detail
                   :test-name "t"
                   :reason (make-condition 'division-by-zero :operation '/ :operands '(1 0)))))
      (let ((reason (gethash "reason" detail)))
        (ok (= 1 (loop for start = (search "DIVISION-BY-ZERO" reason)
                         then (search "DIVISION-BY-ZERO" reason :start2 (1+ start))
                       while start count t))
            (format nil "the class is not written twice: ~A" reason)))))
  (testing "a keyword test name does not make every symbol print qualified"
    (let ((*package* (find-package '#:cl-user)))
      (ok (null (cl-mcp/src/test-runner/result::%test-name-package :some-test)))
      (ok (eq (find-package '#:cl-mcp/tests/test-runner-test)
              (cl-mcp/src/test-runner/result::%test-name-package 'some-test)))
      (ok (null (cl-mcp/src/test-runner/result::%test-name-package "some-test")))
      (ok (null (cl-mcp/src/test-runner/result::%test-name-package
                 (make-symbol "SOME-TEST")))))))

(defun %within-seconds (seconds thunk)
  "Call THUNK on a thread of its own and return its value, the condition it
signalled, or :TIMED-OUT when it has not returned within SECONDS -- so a printer
that never ends, or ends in an error, fails the test instead of hanging the
suite or reaching the debugger.  However this returns, a thread still running
is stopped and waited for."
  (let ((thread (sb-thread:make-thread
                 (lambda ()
                   (handler-case (funcall thunk)
                     (serious-condition (condition) condition)))
                 :name "printer probe")))
    (unwind-protect
         (sb-thread:join-thread thread :timeout seconds :default :timed-out)
      (when (sb-thread:thread-alive-p thread)
        (ignore-errors (sb-thread:terminate-thread thread))
        (sb-thread:join-thread thread :timeout 10 :default nil)))))

(defstruct %walk-node
  "A structure whose slot can point at itself, for the printer's walk."
  ;; NEXT: the node this one points at, itself to make a cycle.
  next)

(defstruct %ring-node
  "A structure whose PRINT-OBJECT prints its slot, which can be itself."
  ;; NEXT: the node PRINT-OBJECT prints inside this one, itself to make a ring.
  next)

(defmethod print-object ((node %ring-node) stream)
  (format stream "#<RING ~S>" (%ring-node-next node)))

(defclass %unprintable ()
  ;; NAME: left unbound, so printing the object signals UNBOUND-SLOT.
  ((name :initarg :name))
  (:documentation "An object whose PRINT-OBJECT signals, reading an unbound slot."))

(defmethod print-object ((object %unprintable) stream)
  (print-unreadable-object (object stream :type t)
    (princ (slot-value object 'name) stream)))

(deftest failure-detail-keeps-the-text-printed-before-a-printer-signalled
  ;; One PRINT-OBJECT that signals turned a whole Rove run into "Test runner
  ;; crashed" (#418).  Inside a list, the pretty printer's buffer went with the
  ;; error and left only the marker, so the text is printed again without it.
  (dolist (pretty '(nil t))
    (let ((form (gethash "form"
                         (let ((*print-pretty* pretty))
                           (cl-mcp/src/test-runner/result::make-failure-detail
                            :test-name "t"
                            :form (list 1 "two" (make-instance '%unprintable) 4))))))
      (ok (and (stringp form)
               (eql 0 (search "(1 \"two\" #<" form))
               (search "%UNPRINTABLE" form)
               (search "[printing stopped: UNBOUND-SLOT signalled]" form))
          (format nil "printed up to the object, with the reason (pretty ~A): ~S"
                  pretty form))))
  ;; The circle walk calls the method before anything is written, so a cyclic
  ;; value keeps no text before the marker, as the docs say.
  (let* ((cycle (list 1 (make-instance '%unprintable)))
         (form (progn (setf (cdr (last cycle)) cycle)
                      (gethash "form" (cl-mcp/src/test-runner/result::make-failure-detail
                                       :test-name "t" :form cycle)))))
    (ok (equal " … [printing stopped: UNBOUND-SLOT signalled]" form)
        (format nil "a cyclic value is the marker alone: ~S" form))))

(deftest failure-detail-prints-whatever-the-printer-settings
  ;; A test runs on a thread of its own, which sees the worker's global printer
  ;; settings.  A circular value printed forever under *PRINT-CIRCLE* NIL and
  ;; held run-tests until its deadline, and a *PRINT-LENGTH* set in repl-eval
  ;; cut the values a failure reports, under an object-id said to hold them
  ;; whole.
  (let ((circular (let ((list (list 1 2 3))) (setf (cdr (last list)) list) list))
        (car-circular (let ((list (list 1 2))) (setf (car list) list) list))
        (detail (lambda (&rest arguments)
                  (apply #'cl-mcp/src/test-runner/result::make-failure-detail
                         :test-name "t" arguments))))
    (let ((result (%within-seconds
                   10 (lambda ()
                        (let ((*print-circle* nil))
                          (funcall detail :form circular :values (list circular)
                                          :reason (make-condition 'type-error
                                                                  :datum circular
                                                                  :expected-type 'string)))))))
      (ok (hash-table-p result) "a circular value is printed, not printed forever")
      (when (hash-table-p result)
        (ok (equal "#1=(1 2 3 . #1#)" (gethash "form" result)) "as a circular list")
        (ok (equal '("#1=(1 2 3 . #1#)") (coerce (gethash "values" result) 'list))
            "a value too")
        (ok (search "#1=(1 2 3 . #1#)" (gethash "reason" result))
            "and a condition's report")))
    ;; Circular through its CAR, the value recurses instead of running on, and
    ;; ran out of stack under *PRINT-CIRCLE* NIL; a second exhaustion in one
    ;; process ends it.  The walk finds the cycle without recursing.
    (ok (nth-value 1 (cl-mcp/src/test-runner/printing::%nesting car-circular))
        "the walk finds a cycle through a car")
    ;; Both printer settings on one thread: a regression exhausts its stack
    ;; once, which SBCL survives, rather than twice, which it does not.
    (let ((results (%within-seconds
                    10 (lambda ()
                         (loop for pretty in '(nil t)
                               collect (let ((*print-circle* nil) (*print-pretty* pretty))
                                         (gethash "form" (funcall detail :form car-circular))))))))
      (ok (equal '("#1=(#1# 2)" "#1=(#1# 2)") results)
          (format nil "a value circular through its car prints as one: ~S" results)))
    ;; Nested past the level, a value is printed to it and cut.  Just past
    ;; it, so a regression fails here instead of exhausting the stack.
    (dolist (pretty '(nil t))
      (let ((result (%within-seconds
                     10 (lambda ()
                          (let ((deep nil) (*print-pretty* pretty))
                            (dotimes (i 1000) (setf deep (list deep)))
                            (gethash "form" (funcall detail :form deep)))))))
        (ok (and (stringp result)
                 (search "[nested deeper than 500 levels, cut there]" result)
                 (= 500 (count #\( result)))
            (format nil "a value nested too deep is printed to 500 levels and cut (pretty ~A)"
                    pretty))))
    (let ((result (%within-seconds
                   10 (lambda ()
                        (let ((shallow nil))
                          (dotimes (i 499) (setf shallow (list shallow)))
                          (gethash "form" (funcall detail :form shallow)))))))
      (ok (and (stringp result) (= 499 (count #\( result))
               (null (search "nested deeper" result)))
          "a value inside the level prints whole and unmarked"))
    ;; The stack left is counted from the stack's size, whichever way it grows:
    ;; counted from the wrong end, every field was cut.
    (ok (< cl-mcp/src/test-runner/printing::*print-stack-reserve*
           (%within-seconds 10 #'cl-mcp/src/test-runner/printing::%stack-room))
        "a fresh thread has more stack left than a print must keep")
    ;; A PRINT-OBJECT that prints its slot with FORMAT ~S adds no level of its
    ;; own; the stream stops a chain of them before the stack runs out.
    (let ((result (%within-seconds
                   10 (lambda ()
                        (let ((ring (make-%ring-node)))
                          (setf (%ring-node-next ring) ring)
                          (gethash "form" (funcall detail :form ring)))))))
      (ok (and (stringp result)
               (search "[printing stopped: nested too deeply to print]" result))
          "an object printing itself without end is stopped before the stack runs out"))
    ;; A condition's report printed with *PRINT-CIRCLE* T labelled every repeated
    ;; subform of an ASSERT; it is printed so only when the walk finds a cycle.
    (let* ((items (list 1 2 3))
           (reason (gethash "reason"
                            (funcall detail
                                     :reason (handler-case
                                                 (assert (= (reduce #'+ items) (length items)))
                                               (error (condition) condition))))))
      (ok (and (search "ITEMS) = 3" reason) (null (search "#1" reason)))
          "a condition's report repeats its subforms without labels"))
    ;; A condition holding a deep value: in Form: or Got:, where SBCL prints its
    ;; datum by its own code, it is named; as a reason, its report is printed,
    ;; with no "cut there", since the report chooses what of its data it shows.
    (let ((deep-error (let ((deep nil))
                        (dotimes (i 600) (setf deep (list deep)))
                        (make-condition 'type-error :datum deep :expected-type 'string))))
      (ok (equal "TYPE-ERROR, not printed: it holds data nested 500 levels or more"
                 (%within-seconds 10 (lambda ()
                                       (gethash "form" (funcall detail :form deep-error)))))
          "a condition with deep data in a form is named, not printed")
      (let ((reason (%within-seconds 10 (lambda ()
                                          (gethash "reason"
                                                   (funcall detail :reason deep-error))))))
        (ok (and (stringp reason) (search "The value" reason)
                 (null (search "cut there" reason)))
            "and as a reason its report is printed, unmarked")))
    ;; A cycle past the walk's limit overflows, and is printed again with labels.
    (let ((cl-mcp/src/test-runner/printing::*failure-print-walk-limit* 3)
          (long (loop for i below 50 collect i)))
      (setf (cdr (last long)) long)
      (ok (eql 0 (search "#1=(0 1 2" (gethash "form" (funcall detail :form long))))
          "a cycle the walk did not reach is printed with labels after the overflow"))
    ;; A structure is walked through the slots it prints, and a hash table,
    ;; printed as #<HASH-TABLE ...>, is not entered.
    (let ((node (make-%walk-node)))
      (setf (%walk-node-next node) node)
      (ok (nth-value 1 (cl-mcp/src/test-runner/printing::%nesting node))
          "a structure pointing at itself is a cycle"))
    (let ((table (make-hash-table)))
      (setf (gethash :self table) table)
      (ok (equal '(0 nil nil) (multiple-value-list
                           (cl-mcp/src/test-runner/printing::%nesting table)))
          "a hash table is not entered"))
    (let ((d (let ((*print-length* 2) (*print-level* 1) (*print-lines* 1)
                   (*print-base* 16) (*print-radix* t) (*print-case* :downcase)
                   (*print-pretty* t))
               (funcall detail :form '(equal (list 1 2 3) (list 1 2 (3 4) 17))
                               :values (list (list 1 2 (list 3 (list 4)) 17)
                                             (loop for i below 60 collect i))))))
      (ok (equal "(EQUAL (LIST 1 2 3) (LIST 1 2 (3 4) 17))" (gethash "form" d))
          "printer variables set elsewhere do not cut or recast the form")
      (ok (equal "(1 2 (3 (4)) 17)" (aref (gethash "values" d) 0))
          "nor a value")
      (ok (search "58 59)" (aref (gethash "values" d) 1))
          "and a value over several lines is not cut to the first"))
    (let ((same "a"))
      (ok (equal "(EQUAL \"a\" \"a\")"
                 (gethash "form" (funcall detail :form (list 'equal same same))))
          "one string met twice prints as source does, without #1= labels"))
    (let ((cl-mcp/src/test-runner/printing::*failure-print-max-chars* 20))
      (ok (equal "(0 1 2 3 4 5 6 7 8 9 … [printing stopped at 20 characters]"
                 (gethash "form" (funcall detail :form (loop for i below 100 collect i))))
          "a value too long to print stops at the limit and says so"))))

(deftest run-tests-keeps-the-quotes-on-a-string-assertion-form
  (testing "a real Rove failure whose form is a bare string reports it quoted"
    ;; The whole path, not just MAKE-FAILURE-DETAIL: Rove's ASSERTION-FORM
    ;; hands back the quoted form a user wrote, which for (ng "truthy") is the
    ;; string itself.
    (let* ((result (run-tests "cl-mcp/tests/test-runner-test-string-form"))
           (failures (gethash "failed_tests" result))
           (failure (and (plusp (length failures)) (aref failures 0))))
      (ok (plusp (gethash "failed" result)) "the helper test does fail")
      (ok failure "and the failure is reported with details")
      (when failure
        (ok (equal "\"truthy\"" (gethash "form" failure))
            "the form is the quoted string, not a bare truthy")))))

(deftest run-tests-handles-direct-assertion-failures
  (testing "run-tests handles failures from direct assertions without (testing ...) wrapper"
    (let* ((result (run-tests "cl-mcp/tests/test-runner-test-direct-assertion"))
           (failures (gethash "failed_tests" result)))
      (ok (> (gethash "failed" result) 0) "Should have failures")
      (ok (> (length failures) 0) "Should have failure details")
      (let ((failure (aref failures 0)))
        (ok (gethash "test_name" failure) "Should have test_name")
        (let ((desc (gethash "description" failure)))
          (ok (stringp desc) "Should include assertion description")
          (ok (search "3 should equal 4" desc)
              "Description should contain the ok message"))
        (let ((form (gethash "form" failure)))
          (ok (stringp form) "Should include assertion form")
          (ok (equal "(= 3 FOUR)" form)
              "the test's own local prints unqualified, as it is written")))))
  (testing "a selected run prints the form relative to the test's package too"
    (let* ((result (run-tests "cl-mcp/tests/test-runner-test-direct-assertion"
                              :test (concatenate
                                     'string
                                     "cl-mcp/tests/test-runner-test-direct-assertion"
                                     "::direct-assertion-failure")))
           (failures (gethash "failed_tests" result)))
      (ok (plusp (length failures)) "the selected test fails")
      (when (plusp (length failures))
        (ok (equal "(= 3 FOUR)" (gethash "form" (aref failures 0))))))))

(deftest run-tests-preserves-rove-methods
  (let* ((generic #'rove/core/result::test-name)
         (classes (list (find-class 'rove/core/result::failed-assertion)))
         (original (find-method generic nil classes nil))
         (system "cl-mcp/tests/test-runner-test-direct-assertion"))
    ;; An older runner may already have installed its compatibility method.
    (unwind-protect
         (progn
           (when original (remove-method generic original))
           (dolist (args (list nil (list :test (concatenate 'string system
                                                            "::direct-assertion-failure"))))
             ;; Keep Rove loaded while comparing method identity. Reloading
             ;; its class definitions can itself recreate accessor methods.
             (asdf/session:with-asdf-session (:override t)
               (asdf:load-system "rove")
               (let ((before (sb-mop:generic-function-methods generic)))
                 (ok (plusp (gethash "failed" (apply #'run-tests system args))))
                 (ok (null (set-exclusive-or before (sb-mop:generic-function-methods generic)))
                     "reporting a bare assertion preserves Rove's methods")))))
      (let ((current (find-method generic nil classes nil)))
        (when current (remove-method generic current)))
      (when original (add-method generic original)))))

(deftest ensure-system-loaded-reloads-system
  (testing "%%ensure-system-loaded clears and reloads so ASDF re-checks timestamps"
    (let ((system-name "cl-mcp/tests/clhs-test"))
      ;; Ensure the system is loaded first
      (asdf:load-system system-name)
      ;; Call the function under test — it should clear+load without error
      (cl-mcp/src/test-runner/reload::%ensure-system-loaded system-name)
      ;; System should still be findable after the clear+load cycle
      (ok (asdf:find-system system-name nil)
          "System is loaded after %%ensure-system-loaded"))))

(deftest rove-purge-ghost-suites-removes-stale-tests
 (testing "%rove-purge-ghost-suites removes deftest entries for test packages"
  (let* ((tmp-dir
          (uiop/pathname:ensure-directory-pathname
           (uiop/pathname:merge-pathnames*
            (format nil "cl-mcp-ghost-test-~A-~A/"
                    (get-universal-time) (random 1000000))
            (uiop/stream:temporary-directory))))
         (asd-path
          (uiop/pathname:merge-pathnames* "ghost-test-sys.asd" tmp-dir))
         (src-path
          (uiop/pathname:merge-pathnames* "ghost-test-body.lisp" tmp-dir))
         (test-pkg-name "GHOST-TEST-SYS/SUITE")
         (system-name "ghost-test-sys"))
    (unwind-protect
        (progn
         (ensure-directories-exist tmp-dir)
         (with-open-file (s asd-path :direction :output :if-exists :supersede)
           (format s
                   "(asdf:defsystem ~S~%  :depends-on (:rove)~%  :components ((:file \"ghost-test-body\")))~%"
                   system-name))
         (with-open-file (s src-path :direction :output :if-exists :supersede)
           (format s "(defpackage #:~A~%  (:use #:cl #:rove))~%" test-pkg-name)
           (format s "(in-package #:~A)~%" test-pkg-name)
           (format s "(deftest alive-test (ok t))~%")
           (format s "(deftest ghost-test (ok (= 1 2)))~%"))
         (asdf/find-system:load-asd asd-path)
         (asdf/operate:load-system system-name)
         (let* ((suite-fn
                 (find-symbol "PACKAGE-SUITE" :rove/core/suite/package))
                (tests-fn (find-symbol "SUITE-TESTS" :rove/core/suite/package))
                (suite-before (funcall suite-fn test-pkg-name))
                (tests-before (funcall tests-fn suite-before)))
           (ok (= 2 (length tests-before))
            "both alive-test and ghost-test should be registered initially")
           (with-open-file
               (s src-path :direction :output :if-exists :supersede)
             (format s "(defpackage #:~A~%  (:use #:cl #:rove))~%"
                     test-pkg-name)
             (format s "(in-package #:~A)~%" test-pkg-name)
             (format s "(deftest alive-test (ok t))~%"))
           ;; Test the purge function directly, then recompile and reload via
           ;; compile-file/load to bypass ASDF's source-vs-fasl timestamp
           ;; check.  The umbrella test runner wraps everything in
           ;; asdf:operate, which forbids :force in nested calls and can also
           ;; race the timestamp check on CI runners — both have caused
           ;; spurious cross-suite failures.  This formulation still
           ;; exercises %rove-purge-ghost-suites, which is what the test name
           ;; asserts.  The system is cleared and its .asd read again first,
           ;; as run-tests does: the purge clears what the load is about to
           ;; load again, and a loaded system it was not told to reload is not.
           (asdf/system-registry:clear-system system-name)
           (asdf/find-system:load-asd asd-path)
           (cl-mcp/src/test-runner/rove::%rove-purge-ghost-suites system-name)
           (let ((fasl (compile-file src-path :verbose nil :print nil)))
             (when fasl (load fasl :verbose nil :print nil)))
           (let* ((suite-after (funcall suite-fn test-pkg-name))
                  (tests-after (funcall tests-fn suite-after)))
             (ok (= 1 (length tests-after))
              "only alive-test should remain after purge+reload")
             (ok (find (find-symbol "ALIVE-TEST" test-pkg-name) tests-after)
              "alive-test should still be present")
             (ok
              (not (find (find-symbol "GHOST-TEST" test-pkg-name) tests-after))
              "ghost-test must not linger after source removal"))))
      (ignore-errors (asdf/system-registry:clear-system system-name))
      (ignore-errors
       (let ((p (find-package test-pkg-name)))
         (when p (delete-package p))))
      (ignore-errors
       (uiop/filesystem:delete-directory-tree tmp-dir :validate t))))))

(defun %call-with-sibling-rove-fixture (thunk)
  "Write two Rove systems sharing one test file to a fresh directory on ASDF's
central registry, each in its own .asd: the package-inferred primary
clmcp-sib, which reaches clmcp-sib/tests/a, and clmcp-sib-other, a classic
system with its own file other.lisp that depends on clmcp-sib/tests/a too.
tests/a.lisp holds the deftests KEPT and DOOMED.  Call THUNK with the directory
and the pathname of tests/a.lisp, then forget the systems, their packages and
suites, and the directory."
  (let* ((dir (uiop:ensure-directory-pathname
               (uiop:merge-pathnames*
                (format nil "cl-mcp-rove-sibling-~A-~A/" (get-universal-time)
                        (random 100000))
                (uiop:temporary-directory))))
         (shared (uiop:merge-pathnames* "tests/a.lisp" dir))
         (systems '("clmcp-sib-other" "clmcp-sib/tests/a" "clmcp-sib"))
         (packages '("CLMCP-SIB/TESTS/A" "CLMCP-SIB-OTHER")))
    (unwind-protect
         (progn
           (ensure-directories-exist shared)
           (%write-fixture-file
            dir "clmcp-sib.asd"
            "(asdf:defsystem \"clmcp-sib\" :class :package-inferred-system
  :depends-on (\"rove\" \"clmcp-sib/tests/a\"))
")
           (%write-fixture-file
            dir "clmcp-sib-other.asd"
            "(asdf:defsystem \"clmcp-sib-other\"
  :depends-on (\"rove\" \"clmcp-sib/tests/a\")
  :components ((:file \"other\")))
")
           (%write-fixture-file
            dir "tests/a.lisp"
            "(defpackage #:clmcp-sib/tests/a (:use #:cl #:rove))
(in-package #:clmcp-sib/tests/a)
(deftest kept (ok t))
(deftest doomed (ok t))
")
           (%write-fixture-file
            dir "other.lisp"
            "(defpackage #:clmcp-sib-other (:use #:cl #:rove))
(in-package #:clmcp-sib-other)
(deftest its-own (ok t))
")
           ;; Ten seconds in the past: a file written in the second its FASL
           ;; is compiled has the FASL deleted by run-tests, and the file is
           ;; then loaded again whatever the purge decided.
           (let ((past (- (get-universal-time) 10 (encode-universal-time 0 0 0 1 1 1970 0))))
             (dolist (name '("clmcp-sib.asd" "clmcp-sib-other.asd" "tests/a.lisp" "other.lisp"))
               (uiop:symbol-call :sb-posix :utimes
                                 (namestring (uiop:merge-pathnames* name dir)) past past)))
           (let ((asdf:*central-registry* (cons dir asdf:*central-registry*)))
             (funcall thunk dir shared)))
      (dolist (name systems)
        (ignore-errors (asdf:clear-system name)))
      (let ((suites (uiop:find-symbol* '#:*package-suites* :rove/core/suite/package nil)))
        (dolist (name packages)
          (let ((package (find-package name)))
            (when package
              (when (and suites (boundp suites))
                (remhash package (symbol-value suites)))
              (ignore-errors (delete-package package))))))
      (ignore-errors (uiop:delete-directory-tree dir :validate t)))))

(deftest run-tests-scopes-rove-selections-to-the-requested-system
  (%call-with-sibling-rove-fixture
   (lambda (dir shared)
     (declare (ignore shared))
     (%write-fixture-file dir "clmcp-sib-other.asd"
                          "(asdf:defsystem \"clmcp-sib-other\" :depends-on (\"rove\")
  :components ((:file \"other\")))
")
     (%write-fixture-file dir "tests/a.lisp"
                          "(defpackage #:clmcp-sib/tests/a (:use #:cl #:rove))
(in-package #:clmcp-sib/tests/a)
(defvar *runs* 0)
(deftest kept (incf *runs*) (ok t))
")
     (let ((system "clmcp-sib")
           (own-test "clmcp-sib/tests/a::kept")
           (foreign-test "clmcp-sib-other::its-own"))
       (flet ((check-unresolved (result)
                (ok (equal "unresolved" (gethash "framework" result)))
                (ok (zerop (gethash "passed" result)))
                (let ((detail (aref (gethash "failed_tests" result) 0)))
                  (ok (search system (gethash "description" detail) :test #'char-equal))
                  (ok (search foreign-test (gethash "reason" detail) :test #'char-equal)))))
         (check-unresolved (run-tests system :test foreign-test))
         (ok (= 1 (gethash "passed" (run-tests "clmcp-sib-other" :test foreign-test))))
         (let ((result (run-tests system :test foreign-test)))
           (ok (equal "unresolved" (gethash "framework" result))
               "a warm worker must reject a test from a different system")
           (when (equal "unresolved" (gethash "framework" result))
             (check-unresolved result)))
         (let ((result (run-tests system :tests (vector own-test foreign-test))))
           (ok (equal "unresolved" (gethash "framework" result))
               "a mixed selection must be resolved before any test runs")
           (when (equal "unresolved" (gethash "framework" result))
             (check-unresolved result)))
         (ok (zerop (symbol-value (find-symbol "*RUNS*" "CLMCP-SIB/TESTS/A")))
             "the in-system test did not run as part of a rejected selection")
         (let ((result (run-tests system :test own-test)))
           (ok (= 1 (gethash "passed" result)))
           (ok (zerop (gethash "failed" result)))))))))

(deftest discover-rove-tests-from-the-current-components
  (%call-with-sibling-rove-fixture
   (lambda (dir shared)
     (declare (ignore shared))
     (let ((system "clmcp-sib")
           (prefix "CLMCP-SIB/TESTS/A::"))
       (asdf:load-system "clmcp-sib-other")
       (let ((first (run-tests system :discover-only t)))
         (ok (equal "rove" (gethash "framework" first)))
         (ok (equal system (gethash "system" first)))
         (ok (equal (list (concatenate 'string prefix "DOOMED")
                          (concatenate 'string prefix "KEPT"))
                    (coerce (gethash "tests" first) 'list))))
       ;; In the same image, remove one registration and add a mixed-case name.
       (%write-fixture-file dir "tests/a.lisp"
                            "(defpackage #:clmcp-sib/tests/a (:use #:cl #:rove))
(in-package #:clmcp-sib/tests/a)
(defvar *runs* 0)
(deftest kept (incf *runs*) (ok t))
(deftest |Check: input| (incf *runs* 10) (ok t))
")
       (let* ((report (run-tests system :discover-only t))
              (names (gethash "tests" report))
              (counter (find-symbol "*RUNS*" "CLMCP-SIB/TESTS/A")))
         (ok (equal (list (concatenate 'string prefix "KEPT")
                          (concatenate 'string prefix "|Check: input|"))
                    (coerce names 'list)))
         (ok (zerop (symbol-value counter)))
         (ok (= 1 (gethash "passed" (run-tests system :test (aref names 1)))))
         (ok (= 10 (symbol-value counter)))
         (ok (= 2 (gethash "passed" (run-tests system :tests names))))
         (ok (= 21 (symbol-value counter))))))))

(deftest discovery-round-trips-lisp-symbol-names
  (%call-with-sibling-rove-fixture
   (lambda (dir shared)
     (declare (ignore shared))
     (%write-fixture-file dir "tests/a.lisp"
                          "(defpackage #:clmcp-sib/tests/a (:use #:cl #:rove) (:export #:open-test))
(in-package #:clmcp-sib/tests/a)
(deftest || (ok t))
(deftest :clmcp-sib-keyword (ok t))
(deftest |foo:bar| (ok t))
(deftest open-test (ok t))
(deftest internal-test (ok t))
")
     (let* ((system "clmcp-sib")
            (report (run-tests system :discover-only t))
            (names (gethash "tests" report)))
       (ok (equal '(":CLMCP-SIB-KEYWORD"
                    "CLMCP-SIB/TESTS/A::INTERNAL-TEST"
                    "CLMCP-SIB/TESTS/A::OPEN-TEST"
                    "CLMCP-SIB/TESTS/A::|foo:bar|"
                    "CLMCP-SIB/TESTS/A::||")
                  (coerce names 'list)))
       (ok (eql 5 (gethash "passed" (run-tests system :tests names))))
       (ok (eql 1 (gethash "passed" (run-tests system :test "clmcp-sib/tests/a:open-test"))))
       (dolist (name '("clmcp-sib/tests/a:internal-test" "clmcp-sib/tests/a::never-read"))
         (ok (equal "unresolved" (gethash "framework" (run-tests system :test name)))))
       (ok (not (find-symbol "NEVER-READ" "CLMCP-SIB/TESTS/A")))))))

(deftest discovery-refuses-a-rove-selector-for-a-different-body
  ;; Without an import the local suite cannot use its package as a selector.
  ;; The home package already has a test on this symbol. Selecting that one
  ;; would run a passing dependency in place of the failing local body.
  (dolist (depends '(t nil))
    (%call-with-sibling-rove-fixture
     (lambda (dir shared)
       (declare (ignore shared))
       (unless depends
         (%write-fixture-file dir "clmcp-sib-other.asd"
                              "(asdf:defsystem \"clmcp-sib-other\" :depends-on (\"rove\")
  :components ((:file \"other\")))"))
       (asdf:load-system "clmcp-sib")
       (%write-fixture-file dir "other.lisp"
                            "(defpackage #:clmcp-sib-other (:use #:cl #:rove))
(in-package #:clmcp-sib-other)
(deftest clmcp-sib/tests/a::kept (ok nil))
")
       (let ((report (run-tests "clmcp-sib-other" :discover-only t)))
         (ok (equal "unresolved" (gethash "framework" report)))
         (ok (not (gethash "tests" report)))
         (let ((failure (elt (gethash "failed_tests" report) 0)))
           (ok (search "CLMCP-SIB-OTHER" (gethash "reason" failure)))
           (ok (search "KEPT" (gethash "reason" failure)))))))))

(deftest discover-tests-through-tool
  (let ((cl-mcp/src/proxy:*use-worker-pool* nil)
        (system "cl-mcp/tests/test-runner-test-counts")
        (state (cl-mcp/src/state:make-state)))
    (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
    (flet ((call (name &rest extra)
             (gethash "result"
                      (cl-mcp/src/test-runner::run-tests-handler
                       state 11 (apply #'cl-mcp/src/tools/helpers:make-ht
                                       "system" name "discover_only" t extra)))))
      (let* ((report (call system))
             (data (gethash "structuredContent" report))
             (names (gethash "tests" report)))
        (ok (equal "discovered" (gethash "verdict" report)))
        (ok (eql 7 (gethash "discovered" report)))
        (ok (null (gethash "passed" report)))
        (ok (equal system (gethash "system" data)))
        (ok (gethash "resolved_asd" data))
        (ok (equalp names (gethash "tests" data)))
        (ok (eql 7 (length names)))
        (when (plusp (length names))
          (ok (search (aref names 0) (gethash "summary" data)))
          (let* ((selection (subseq names 0 2))
                 (args (cl-mcp/src/tools/helpers:make-ht "system" system "tests" selection))
                 (reply (cl-mcp/src/test-runner::run-tests-handler state 12 args)))
            (ok (= 2 (gethash "test_bodies_entered" (gethash "result" reply)))))))
      (let* ((report (call "cl-mcp-absent-discovery-system"))
             (summary (gethash "summary" (gethash "structuredContent" report))))
        (ok (equal "load-failed" (gethash "verdict" report)))
        (ok (search "Check the name" summary)))
      (dolist (args '(("test" "x::y") ("tests" #("x::y")) ("framework" "prove")
                      ("framework" "asdf")))
        (let ((report (apply #'call system args)))
          (ok (equal "unresolved" (gethash "verdict" report)))
          (ok (null (gethash "tests" report))))))))

(deftest discovery-keeps-complete-selectors-within-the-response-budget
  (let* ((long (make-string 40000 :initial-element #\X))
         (names (vector "PKG::A" long))
         (raw (cl-mcp/src/tools/helpers:make-ht
               "system" "demo" "framework" "rove" "tests" names "discovered" 2))
         (report (build-run-tests-response raw)))
    (ok (equal '("PKG::A") (coerce (gethash "tests" report) 'list)))
    (ok (eql 1 (gethash "tests_omitted" report)))
    (ok (eql 2 (gethash "discovered" report)))
    (ok (gethash "tests_object_id" report))
    (ok (search "object-id" (gethash "text" (aref (gethash "content" report) 0))))))

(deftest run-tests-proves-the-source-of-selected-rove-tests
  (%call-with-sibling-rove-fixture
   (lambda (dir shared)
     (%write-fixture-file dir "tests/a.lisp"
                          "(defpackage #:clmcp-sib/tests/a (:use #:cl #:rove))
(in-package #:clmcp-sib/tests/a)
(defun register-kept () (deftest kept (ok t)))
(register-kept)
(deftest doomed (ok t))
")
     ;; This fixture needs an unambiguously current dependency FASL (#519).
     (let ((past (- (get-universal-time) 10 (encode-universal-time 0 0 0 1 1 1970 0))))
       (uiop:symbol-call :sb-posix :utimes (namestring shared) past past))
     ;; Keep the dependency loaded. In a new ASDF session, some versions
     ;; reload it and replace the interactive registration before selection.
     (asdf/session:with-asdf-session (:override t)
       ;; Match the compilation source override used by repl-eval.
       (with-compilation-unit (:override t :source-namestring "repl-eval")
         (asdf:load-system "clmcp-sib-other"))
       ;; A dependency's package may contain a test registered interactively
       ;; with no source in that dependency. The package is not proof of origin.
       (let ((name (find-symbol "DOOMED" "CLMCP-SIB/TESTS/A")))
         (uiop:symbol-call :rove/core/suite/package :set-test name
                           (compile nil '(lambda () nil))))
       (let* ((name (find-symbol "DOOMED" "CLMCP-SIB/TESTS/A"))
              (probe (uiop:symbol-call :rove/core/suite/package :get-test name))
              (result (run-tests "clmcp-sib-other" :test "clmcp-sib/tests/a::doomed"))
              (framework (gethash "framework" result)))
         (ok (eq probe (uiop:symbol-call :rove/core/suite/package :get-test name)))
         (ok (equal "unresolved" framework))
         (when (equal "unresolved" framework)
           (let ((failure (aref (gethash "failed_tests" result) 0)))
             (ok (search "source" (gethash "reason" failure) :test #'char-equal)))))
       ;; A test defined inside a function still has a compiled source file.
       (let ((result (run-tests "clmcp-sib-other" :test "clmcp-sib/tests/a::kept")))
         (ok (= 1 (gethash "passed" result)))
         (ok (zerop (gethash "failed" result))))))))

(deftest aggregate-rove-run-includes-subsystem-time-and-output
  (%call-with-sibling-rove-fixture
   (lambda (dir shared)
     (declare (ignore shared))
     (%write-fixture-file
      dir "tests/a.lisp"
      "(defpackage #:clmcp-sib/tests/a (:use #:cl #:rove))
(in-package #:clmcp-sib/tests/a)
(deftest emits-output
  (write-line \"aggregate stdout\" *standard-output*)
  (write-line \"aggregate stderr\" *error-output*)
  (write-line \"aggregate debug\" cl-mcp/src/test-runner-core:*test-debug-output*)
  (sleep 0.25)
  (ok t))
")
     ;; Rove's CLI sets both overrides to its terminal streams. Reproduce
     ;; that enclosing run when this case is invoked directly through MCP too.
     (let ((report (let ((asdf/session:*asdf-session* nil)
                         (rove/core/suite:*rove-standard-output* (make-broadcast-stream))
                         (rove/core/suite:*rove-error-output* (make-broadcast-stream)))
                     (run-tests "clmcp-sib" :framework :rove))))
       (ok (= 1 (gethash "passed" report)))
       (ok (zerop (gethash "failed" report)))
       (ok (>= (gethash "duration_ms" report) 240))
       (ok (search "aggregate stdout" (gethash "stdout" report)))
       (ok (search "aggregate stderr" (gethash "stderr" report)))
       (ok (search "aggregate debug" (gethash "debug_output" report)))))))

(deftest run-tests-structured-report-follows-the-negotiated-version
  (let ((cl-mcp/src/proxy:*use-worker-pool* nil)
        (arguments (cl-mcp/src/tools/helpers:make-ht
                    "system" "cl-mcp/tests/test-runner-test-counts"
                    "test" "cl-mcp/tests/test-runner-test-counts::only-skipped")))
    (dolist (version '("2025-03-26" "2025-06-18" "2025-11-25"))
      (let ((state (cl-mcp/src/state:make-state)))
        (setf (cl-mcp/src/state:protocol-version state) version)
        (let* ((reply (cl-mcp/src/test-runner::run-tests-handler state 11 arguments))
               (report (gethash "result" reply))
               (data (gethash "structuredContent" report)))
          (ok (= 1 (gethash "pending" report)))
          (ok (stringp (gethash "text" (aref (gethash "content" report) 0))))
          (if (string= version "2025-03-26")
              (ok (null data))
              (progn
                (ok (hash-table-p data))
                (when data
                  (ok (equalp (gethash "skipped_tests" data) (gethash "skipped_tests" report)))
                  ;; Left out whatever the verdict: failures_index stands for it.
                  (ok (null (nth-value 1 (gethash "failed_tests" data))))
                  (ok (eql 0 (gethash "failed" data)))
                  (ok (eql 1 (gethash "pending" data)))
                  (ok (eql 1 (gethash "test_bodies_entered" data)))
                  (ok (eql 0 (gethash "assertions_observed" data)))
                  (ok (eql 1 (gethash "skips_observed" data)))
                  (ok (equal "all-skipped" (gethash "verdict" data)))
                  ;; Claude Code shows structuredContent in place of the
                  ;; text, so the text travels in it.
                  (ok (equal (gethash "text" (aref (gethash "content" report) 0))
                             (gethash "summary" data)))
                  (ok (null (gethash "summary" report))
                      "the summary is not duplicated beside content")
                  (ok (null (gethash "content" data)))
                  (ok (null (gethash "structuredContent" data)))))))))))

(deftest run-tests-structured-report-clips-output-and-carries-the-summary
  ;; Claude Code shows structuredContent in place of the text, which leaves
  ;; stdout out: a chatty suite's whole capture there filled the client's
  ;; window.  The structured copy keeps the end of stdout and stderr, drops
  ;; debug_output (the summary holds it), and the result keeps it all.  The
  ;; bug was met through the pool, so the reply is also published the way a
  ;; worker's comes back: encoded, then parsed with the proxy's options.
  (let* ((limit cl-mcp/src/test-runner::*structured-output-max-chars*)
         (long (concatenate 'string (make-string (* 3 limit) :initial-element #\a)
                            "runner summary at the end"))
         (exact (make-string limit :initial-element #\e))
         (debug "debug: a line written for the reader")
         (report (build-run-tests-response
                  (let ((result (cl-mcp/src/test-runner/result::make-test-result
                                 :passed 2 :failed 0 :pending 0 :framework :rove
                                 :duration 1)))
                    (setf (gethash "stdout" result) long
                          (gethash "stderr" result) exact
                          (gethash "debug_output" result) debug)
                    result)))
         (inline (cl-mcp/src/tools/helpers:result 7 report))
         (pooled (yason:parse (with-output-to-string (s) (yason:encode inline s))
                              :json-arrays-as-vectors t
                              :json-booleans-as-symbols t
                              :json-nulls-as-keyword t)))
    (loop for (path reply) in (list (list "inline" inline) (list "pooled" pooled))
          do (let* ((published (cl-mcp/src/test-runner::%publish-test-report
                                reply "2025-06-18"))
                    (result (gethash "result" published))
                    (data (gethash "structuredContent" result))
                    (clipped (gethash "stdout" data))
                    (text (gethash "text" (aref (gethash "content" result) 0))))
               (ok (equal long (gethash "stdout" result))
                   (format nil "~A: the result keeps the whole capture" path))
               (ok (equal debug (gethash "debug_output" result))
                   (format nil "~A: and its debug output" path))
               (ok (= (length clipped)
                      (+ limit (length (format nil "[... ~D earlier characters omitted]~%"
                                               (- (length long) limit)))))
                   (format nil "~A: the structured stdout is cut to the limit and a marker"
                           path))
               (ok (eql 0 (search (format nil "[... ~D earlier characters omitted]"
                                          (- (length long) limit))
                                  clipped))
                   (format nil "~A: which says how much it left out" path))
               (ok (search "runner summary at the end" clipped)
                   (format nil "~A: and keeps the end" path))
               (ok (equal exact (gethash "stderr" data))
                   (format nil "~A: output at the limit is kept as it is" path))
               (ok (null (nth-value 1 (gethash "debug_output" data)))
                   (format nil "~A: debug output is left to the summary" path))
               (ok (search debug (gethash "summary" data))
                   (format nil "~A: which holds it" path))
               (ok (equal text (gethash "summary" data))
                   (format nil "~A: the summary is the text" path))
               (ok (equal "pass" (gethash "verdict" data))
                   (format nil "~A: the verdict travels" path))))))

(defun %rove-suite-test-names (package-name)
  "Return the names of the tests Rove's suite for PACKAGE-NAME holds, as
strings, or :NO-SUITE when Rove holds no suite for it."
  (let* ((suites (symbol-value (uiop:find-symbol* '#:*package-suites*
                                                  :rove/core/suite/package)))
         (package (find-package package-name))
         (suite (and package (gethash package suites))))
    (if suite
        (mapcar #'symbol-name
                (funcall (uiop:find-symbol* '#:suite-tests :rove/core/suite/package)
                         suite))
        :no-suite)))

(defun %rove-suite-slot (package-name slot-name)
  "Return the slot SLOT-NAME (SETUP, TEARDOWN, BEFORE-HOOKS, AFTER-HOOKS) of
Rove's suite for PACKAGE-NAME, or :NO-SUITE when Rove holds no suite for it."
  (let* ((suites (symbol-value (uiop:find-symbol* '#:*package-suites*
                                                  :rove/core/suite/package)))
         (package (find-package package-name))
         (suite (and package (gethash package suites))))
    (if suite
        (slot-value suite (uiop:find-symbol* slot-name :rove/core/suite/package))
        :no-suite)))

(deftest rove-reload-keeps-the-suite-of-a-shared-file-it-does-not-reload
  ;; Issue #328: the purge cleared the suite of every package the test system
  ;; reached, and the load reloaded only the systems run-tests cleared.  A test
  ;; file shared with another system, its FASL current, lost its suite to a run
  ;; of that other system, so the next run of its own system ran none of its
  ;; tests.  %ensure-system-loaded is run rather than run-tests: that would
  ;; nest a rove:run inside the Rove run of this suite.
  (%call-with-sibling-rove-fixture
   (lambda (dir shared)
     (declare (ignore dir shared))
     (asdf:load-system "clmcp-sib")
     (ok (equal '("KEPT" "DOOMED") (%rove-suite-test-names "CLMCP-SIB/TESTS/A"))
         "the shared file's suite holds both of its tests")
     ;; Outside any ASDF session, as run-tests runs in a worker (see below).
     (let ((asdf/session:*asdf-session* nil))
       (cl-mcp/src/test-runner/reload::%ensure-system-loaded "clmcp-sib-other"))
     (ok (equal '("KEPT" "DOOMED") (%rove-suite-test-names "CLMCP-SIB/TESTS/A"))
         "a run of the other system leaves the suite of a file it does not reload")
     (ok (equal '("ITS-OWN") (%rove-suite-test-names "CLMCP-SIB-OTHER"))
         "and the system it ran has its own suite"))))

(deftest rove-reload-forgets-a-test-deleted-from-a-dependency-it-reloads
  ;; The other half of #328's rule: a dependency whose file changed is loaded
  ;; again by the run, so its suite is cleared and a deftest deleted from that
  ;; file does not stay behind.  The file's FASL is deleted rather than waited
  ;; out, so the change does not hang on ASDF's one-second timestamps.
  (%call-with-sibling-rove-fixture
   (lambda (dir shared)
     (declare (ignore dir))
     (asdf:load-system "clmcp-sib")
     (let ((fasls (asdf:output-files
                   'asdf:compile-op
                   (first (asdf:component-children
                           (asdf:find-system "clmcp-sib/tests/a"))))))
       (%write-fixture-file
        (uiop:pathname-directory-pathname shared) "a.lisp"
        "(defpackage #:clmcp-sib/tests/a (:use #:cl #:rove))
(in-package #:clmcp-sib/tests/a)
(deftest kept (ok t))
")
       (mapc #'uiop:delete-file-if-exists fasls))
     ;; Outside any ASDF session, as run-tests runs in a worker.  Under
     ;; rove cl-mcp.asd this suite runs inside test-op's session, which keeps
     ;; the file stamps it read before the edit, so neither the plan nor the
     ;; load would see the file change.
     (let ((asdf/session:*asdf-session* nil))
       (cl-mcp/src/test-runner/reload::%ensure-system-loaded "clmcp-sib-other"))
     (ok (equal '("KEPT") (%rove-suite-test-names "CLMCP-SIB/TESTS/A"))
         "the test deleted from the reloaded dependency is gone from its suite")
     (let ((result (run-tests "clmcp-sib-other" :test "clmcp-sib/tests/a::doomed")))
       (ok (equal "unresolved" (gethash "framework" result))
           "its old Rove function cannot run by name either")))))

(deftest rove-purge-clears-nothing-when-asdf-cannot-plan-the-load
  ;; The load after it fails the same way; the purge must neither signal nor
  ;; clear what that failed load would not refill.
  (%call-with-sibling-rove-fixture
   (lambda (dir shared)
     (declare (ignore shared))
     (asdf:load-system "clmcp-sib")
     (%write-fixture-file
      dir "clmcp-sib-other.asd"
      "(asdf:defsystem \"clmcp-sib-other\"
  :depends-on (\"clmcp-sib/tests/a\" \"clmcp-sib-no-such-dependency\")
  :components ((:file \"other\")))
")
     (asdf:load-asd (uiop:merge-pathnames* "clmcp-sib-other.asd" dir))
     (ok (handler-case
             (let ((asdf/session:*asdf-session* nil))
               (cl-mcp/src/test-runner/rove::%rove-purge-ghost-suites "clmcp-sib-other")
               t)
           (error () nil))
         "the purge returns normally when the plan cannot be made")
     (ok (equal '("KEPT" "DOOMED") (%rove-suite-test-names "CLMCP-SIB/TESTS/A"))
         "and clears no suite"))))

(deftest rove-reload-forgets-only-the-tests-of-a-reloaded-file-sharing-a-package
  ;; A classic dependency: package.lisp defines the package, one.lisp and
  ;; two.lisp both hold its tests.  Only one.lisp changed, so only it loads
  ;; again: a test deleted from it must go -- though the file defines no
  ;; package -- and two.lisp's test must stay.  Each test is judged by the
  ;; file that made it, not by its package.
  (let ((dir (uiop:ensure-directory-pathname
              (uiop:merge-pathnames*
               (format nil "cl-mcp-rove-shared-~A-~A/" (get-universal-time)
                       (random 100000))
               (uiop:temporary-directory))))
        (past (- (get-universal-time) 10 (encode-universal-time 0 0 0 1 1 1970 0))))
    (unwind-protect
         (progn
           (ensure-directories-exist dir)
           ;; Rove is already loaded by this suite. Keep the temporary system
           ;; independent of its package-inferred files so reloading Rove
           ;; cannot force both siblings to reload on newer ASDF versions.
           (%write-fixture-file dir "clmcp-shared.asd"
                                "(asdf:defsystem \"clmcp-shared\"
  :components ((:file \"package\")
               (:file \"one\" :depends-on (\"package\"))
               (:file \"two\" :depends-on (\"package\"))))
")
           (%write-fixture-file dir "clmcp-shared-user.asd"
                                "(asdf:defsystem \"clmcp-shared-user\" :depends-on (\"clmcp-shared\"))
")
           (%write-fixture-file dir "package.lisp"
                                "(defpackage #:clmcp-shared-cases (:use #:cl #:rove))
")
           (%write-fixture-file dir "one.lisp"
                                "(in-package #:clmcp-shared-cases)
(setup (values))
(deftest one-kept (ok t))
(deftest one-doomed (ok t))
")
           (%write-fixture-file dir "two.lisp"
                                "(in-package #:clmcp-shared-cases)
(defhook :before (values))
(deftest two-kept (ok t))
")
           (dolist (name '("clmcp-shared.asd" "clmcp-shared-user.asd"
                           "package.lisp" "one.lisp" "two.lisp"))
             (uiop:symbol-call :sb-posix :utimes
                               (namestring (uiop:merge-pathnames* name dir)) past past))
           (let ((asdf:*central-registry* (cons dir asdf:*central-registry*)))
             (asdf:load-system "clmcp-shared-user")
             (ok (equal '("ONE-KEPT" "ONE-DOOMED" "TWO-KEPT")
                        (%rove-suite-test-names "CLMCP-SHARED-CASES"))
                 "the package's suite holds the tests of both files")
             (ok (and (%rove-suite-slot "CLMCP-SHARED-CASES" "SETUP")
                      (= 1 (length (%rove-suite-slot "CLMCP-SHARED-CASES" "BEFORE-HOOKS"))))
                 "and one.lisp's setup and two.lisp's hook")
             (let ((fasls (asdf:output-files
                           'asdf:compile-op
                           (asdf:find-component (asdf:find-system "clmcp-shared") "one"))))
               (%write-fixture-file dir "one.lisp"
                                    "(in-package #:clmcp-shared-cases)
(deftest one-kept (ok t))
")
               (mapc #'uiop:delete-file-if-exists fasls))
             ;; Outside any ASDF session, as run-tests runs in a worker.
             (let ((asdf/session:*asdf-session* nil))
               (cl-mcp/src/test-runner/reload::%ensure-system-loaded "clmcp-shared-user"))
             (ok (equal '("TWO-KEPT" "ONE-KEPT") (%rove-suite-test-names "CLMCP-SHARED-CASES"))
                 "the test deleted from the reloaded file is gone, the other file's stays")
             (ok (null (%rove-suite-slot "CLMCP-SHARED-CASES" "SETUP"))
                 "so is the setup deleted from it")
             (ok (= 1 (length (%rove-suite-slot "CLMCP-SHARED-CASES" "BEFORE-HOOKS")))
                 "and the other file's hook stays")))
      (dolist (name '("clmcp-shared-user" "clmcp-shared"))
        (ignore-errors (asdf:clear-system name)))
      (let ((package (find-package "CLMCP-SHARED-CASES"))
            (suites (uiop:find-symbol* '#:*package-suites* :rove/core/suite/package nil)))
        (when package
          (when (and suites (boundp suites))
            (remhash package (symbol-value suites)))
          (ignore-errors (delete-package package))))
      (ignore-errors (uiop:delete-directory-tree dir :validate t)))))

(deftest extract-defpackage-names-does-not-intern-into-cl-user
  (testing "%extract-defpackage-names-from-file leaves CL-USER untouched"
    ;; READ interns every unqualified symbol it reads into *PACKAGE*.  A purge
    ;; traversal scans over a thousand files, so scanning in CL-USER dumps all
    ;; of their symbols there.
    (let* ((tmp-dir
             (uiop:ensure-directory-pathname
              (uiop:merge-pathnames*
               (format nil "cl-mcp-scan-package-~A-~A/"
                       (get-universal-time) (random 100000))
               (uiop:temporary-directory))))
           (src-path (uiop:merge-pathnames* "scan-target.lisp" tmp-dir))
           (pkg-name "CL-MCP-SCAN-TARGET-PACKAGE")
           (marker "CL-MCP-SCAN-MARKER-SYMBOL"))
      (unwind-protect
           (progn
             (ensure-directories-exist tmp-dir)
             (with-open-file (s src-path :direction :output :if-exists :supersede)
               (format s "(defpackage #:~A~%  (:use #:cl))~%" pkg-name)
               (format s "(in-package #:~A)~%" pkg-name)
               (format s "(defun ~A (x) x)~%" marker))
             (ok (null (find-symbol marker :cl-user))
                 "marker symbol is absent from CL-USER before the scan")
             (let ((names
                     (cl-mcp/src/test-runner/reload::%extract-defpackage-names-from-file
                      src-path)))
               (ok (member pkg-name names :test #'string-equal)
                   "the defpackage name is still extracted"))
             (ok (null (find-symbol marker :cl-user))
                 "scanning must not intern the file's symbols into CL-USER"))
        (ignore-errors
         (uiop:delete-directory-tree tmp-dir :validate t))))))

(deftest format-load-error-includes-compiler-output
  (testing "no compiler output: message is just the base error"
    (let ((msg (cl-mcp/src/test-runner/result::%format-load-error
                "my-system"
                (make-condition 'simple-error
                                :format-control "base error"
                                :format-arguments nil)
                "")))
      (ok (search "my-system" msg))
      (ok (search "base error" msg))
      (ok (null (search "Compiler output" msg)))))
  (testing "with compiler output: tail is appended under a clear header"
    (let* ((stderr (with-output-to-string (s)
                     (dotimes (i 60)
                       (format s "line ~D of compiler output~%" i))))
           (msg (cl-mcp/src/test-runner/result::%format-load-error
                 "my-system"
                 (make-condition 'simple-error
                                 :format-control "compile-file-error"
                                 :format-arguments nil)
                 stderr)))
      (ok (search "my-system" msg))
      (ok (search "compile-file-error" msg))
      (ok (search "Compiler output" msg))
      ;; Keeps the most recent lines, not the earliest ones
      (ok (search "line 59" msg))
      ;; Truncated: line 0 should be gone (*load-error-tail-max-lines* = 40)
      (ok (null (search "line 0 of" msg))))))

(deftest run-tests-load-failure-returns-structured-result
  (testing "compile error during system load surfaces as load-error result"
    (let* ((tmp-dir
            (uiop:ensure-directory-pathname
             (uiop:merge-pathnames*
              (format nil "cl-mcp-load-fail-~A-~A/"
                      (get-universal-time) (random 100000))
              (uiop:temporary-directory))))
           (asd-path (uiop:merge-pathnames* "broken-loadfail-sys.asd" tmp-dir))
           (src-path (uiop:merge-pathnames* "broken-loadfail.lisp" tmp-dir))
           (system-name "broken-loadfail-sys"))
      (unwind-protect
           (progn
             (ensure-directories-exist tmp-dir)
             (with-open-file (s asd-path :direction :output :if-exists :supersede)
               (format s "(asdf:defsystem ~S~%  :components ((:file \"broken-loadfail\")))~%"
                       system-name))
             (with-open-file (s src-path :direction :output :if-exists :supersede)
               (format s "(defpackage #:broken-loadfail (:use #:cl))~%")
               (format s "(in-package #:broken-loadfail)~%")
               (format s "(defun oops ("))
             (asdf:load-asd asd-path)
             (let ((result (run-tests system-name)))
               (ok (= 0 (gethash "passed" result)))
               (ok (= 1 (gethash "failed" result)))
               (ok (string= "load-error" (gethash "framework" result))
                   "framework field marks the failure category")
               (let* ((fails (gethash "failed_tests" result))
                      (first (and (vectorp fails)
                                  (plusp (length fails))
                                  (aref fails 0))))
                 (ok first "failed_tests has at least one entry")
                 (when first
                   (ok (string= "SYSTEM-LOAD" (gethash "test_name" first))
                       "synthetic test_name is SYSTEM-LOAD")
                   (ok (search "did not compile" (gethash "reason" first))
                       "reason carries the recovery hint: the file is to fix")
                   (ok (search system-name (gethash "description" first))
                       "description names the offending system")))))
        (ignore-errors (asdf:clear-system system-name))
        (ignore-errors (uiop:delete-directory-tree tmp-dir :validate t))))))

(defun %call-with-warning-test-system (body thunk)
  "Make the ASDF system clmcp-test-warn-fixture, whose one file dup.lisp holds
BODY after its package forms, call THUNK with the system's name, and remove
everything again."
  (let* ((root (uiop:ensure-directory-pathname
                (uiop:merge-pathnames*
                 (format nil "clmcp-test-warn-~36R/"
                         (random most-positive-fixnum (make-random-state t)))
                 (uiop:temporary-directory))))
         (system "clmcp-test-warn-fixture")
         (asd (uiop:merge-pathnames* "clmcp-test-warn-fixture.asd" root)))
    (flet ((fixture-dir-p (path)
             (search "clmcp-test-warn-" (namestring path))))
      (unwind-protect
           (progn
             (ensure-directories-exist root)
             (with-open-file (out asd :direction :output :if-exists :supersede)
               (write-string "(defsystem \"clmcp-test-warn-fixture\"
  :components ((:file \"dup\")))" out))
             (with-open-file (out (uiop:merge-pathnames* "dup.lisp" root)
                                  :direction :output :if-exists :supersede)
               (format out "(defpackage #:clmcp-test-warn-fixture (:use #:cl))~%~
                            (in-package #:clmcp-test-warn-fixture)~%~A~%"
                       body))
             (asdf:load-asd asd)
             (funcall thunk system))
        (asdf:clear-system system)
        (ignore-errors (delete-package "CLMCP-TEST-WARN-FIXTURE"))
        (uiop:delete-directory-tree root :validate #'fixture-dir-p
                                         :if-does-not-exist :ignore)
        (ignore-errors
         (uiop:delete-directory-tree (asdf:apply-output-translations root)
                                     :validate #'fixture-dir-p
                                     :if-does-not-exist :ignore))))))

(defun %first-failure-reason (result)
  "Return the reason of RESULT's first failed test."
  (gethash "reason" (aref (gethash "failed_tests" result) 0)))

(deftest run-tests-load-failure-from-a-warning-names-its-place
  ;; ASDF refuses a file that compiles with a full WARNING.  The file is what
  ;; has to change, so the hint sends the caller there, not to a fresh worker,
  ;; and the warning comes with its place, as load-system gives it.
  (%call-with-warning-test-system
   "(defun helper () 1)
(defun helper () 2)"
   (lambda (system)
     (let* ((result (run-tests system))
            (records (coerce (gethash "warning_records" result) 'list))
            (reason (%first-failure-reason result))
            (text (gethash "text" (aref (gethash "content"
                                                 (build-run-tests-response result))
                                        0))))
       (ok (equal "load-error" (gethash "framework" result)))
       (testing "the warning ASDF refused the file for is recorded with its place"
         (ok (eql 1 (length records)))
         (let ((record (first records)))
           (ok (gethash "fails_compile" record))
           (ok (search "Duplicate definition for HELPER" (gethash "message" record)))
           (ok (search "dup.lisp" (gethash "file" record)))
           (ok (eql 4 (gethash "line" record)) "the line of the second definition")
           (ok (equal "(defun helper)" (gethash "form" record)))))
       (testing "the hint is to fix the file, not to replace the worker"
         (ok (search "fix the warning" reason))
         (ok (not (search "broken package state" reason))))
       (testing "the text lists the warning with its place"
         (ok (search "ASDF refuses a file that compiles with a WARNING" text))
         (ok (search "dup.lisp:" text))
         (ok (search "(defun helper)" text)))))))

(deftest run-tests-load-failure-from-a-compile-error-sends-the-caller-to-the-file
  ;; A file the compiler cannot read fails to compile without any warning to
  ;; record.  The worker is still fine and the file still has to change.
  (%call-with-warning-test-system
   "(defun helper ( 1)"
   (lambda (system)
     (let* ((result (run-tests system))
            (reason (%first-failure-reason result)))
       (ok (equal "load-error" (gethash "framework" result)))
       (ok (null (gethash "warning_records" result)) "no warning to record")
       (ok (search "did not compile" reason))
       (ok (search "READ error" reason) "the compiler output the hint points to says why")
       (ok (not (search "broken package state" reason)))
       (ok (not (search "pool-kill-worker" reason)))))))

(deftest run-tests-counts-a-refused-compile-as-asdf-does
  ;; On the run thread the worker gives it, as %HANDLE-RUN-TESTS does: there
  ;; ASDF's compilation unit is the only one, and it counts the refusal once.
  (%call-with-warning-test-system
   "(defun helper () 1)
(defun helper () 2)"
   (lambda (system)
     (let ((reason (%first-failure-reason
                    (cl-mcp/src/test-runner-core:call-with-test-run-deadline
                     (lambda () (run-tests system)) 60))))
       (ok (search "caught 1 fatal ERROR condition" reason))
       (ok (null (search "caught 2 fatal ERROR conditions" reason)))))))

(deftest run-tests-compiler-output-holds-no-redefinition-notice-or-repeat
  ;; The compiler output of a refused load opened with a line per
  ;; "redefining ... in DEFUN" and the refusing warning bare, before SBCL's own
  ;; block wrote it again.
  (%call-with-warning-test-system
   "(eval-when (:compile-toplevel :load-toplevel :execute) (defun warm () 2))
(defun helper () 1)
(defun helper () 2)"
   (lambda (system)
     (unless (find-package "CLMCP-TEST-WARN-FIXTURE")
       (make-package "CLMCP-TEST-WARN-FIXTURE" :use '(:cl)))
     ;; A definition from elsewhere, so the compile-time one redefines it.
     (setf (fdefinition (intern "WARM" "CLMCP-TEST-WARN-FIXTURE")) (lambda () 1))
     (let ((reason (%first-failure-reason (run-tests system))))
       (ok (null (search "redefining" reason)) reason)
       (ok (eql 1 (loop for start = (search "Duplicate definition for HELPER" reason)
                          then (search "Duplicate definition for HELPER" reason
                                       :start2 (1+ start))
                        while start count t))
           "the warning once, in the compiler's own block")))))

(deftest run-tests-names-the-file-that-met-an-unknown-suite
  ;; FiveAM's "Unknown suite" names the suite, not the file whose def-suite
  ;; :in loaded before it; with several test files each had to be opened.
  (%call-with-fiveam-fixture
   "fiveam-early-probe"
   (list (cons "early.lisp" (%fiveam-fixture-file "fiveam-early-probe/early" "early-suite"
                                                  '(("early-check" "(= 1 1)"))
                                                  ":fiveam-early-probe"))
         (cons "main.lisp" (%fiveam-fixture-file "fiveam-early-probe/main"
                                                 ":fiveam-early-probe"
                                                 '(("main-check" "(= 1 1)")))))
   (lambda (dir)
     (declare (ignore dir))
     (let ((reason (%first-failure-reason (run-tests "fiveam-early-probe"))))
       (ok (search "Unknown suite" reason))
       (ok (search "early.lisp" reason) reason)))))

(deftest load-failure-hint-for-package-variance-is-a-fresh-worker
  ;; The one warning a fresh worker cures: the file is as its author wants it,
  ;; and the worker still exports what the file no longer declares.
  (let* ((condition (make-condition
                     'cl-mcp/src/test-runner/result::test-system-compile-failed
                     :format-control "COMPILE-FILE-ERROR while compiling"
                     :format-arguments nil
                     :records (list (let ((record (make-hash-table :test #'equal)))
                                      (setf (gethash "class" record)
                                            "SB-INT:PACKAGE-AT-VARIANCE"
                                            (gethash "severity" record) "warning"
                                            (gethash "fails_compile" record) t
                                            (gethash "message" record)
                                            "PROBE also exports the following symbols")
                                      record))))
         (reason (%first-failure-reason
                  (cl-mcp/src/test-runner-core:make-load-failure-result "probe/tests"
                                                                          condition))))
    (ok (search "pool-kill-worker" reason))
    (ok (not (search "fix the warning" reason)))))

(deftest build-run-tests-response-uses-load-failed-banner
  (testing "load-error framework renders as ✗ LOAD FAILED in summary"
    (let* ((result
            (cl-mcp/src/test-runner/result::make-load-failure-result
             "some-system"
             (make-condition 'simple-error
                             :format-control "boom"
                             :format-arguments nil)))
           (response (build-run-tests-response result))
           (content (gethash "content" response))
           (text (when (and (vectorp content) (plusp (length content)))
                   (gethash "text" (aref content 0)))))
      (ok text "response has content text")
      (when text
        (ok (search "LOAD FAILED" text)
            "summary uses LOAD FAILED banner instead of generic FAIL")
        (ok (search "SYSTEM-LOAD" text)
            "summary lists the synthetic SYSTEM-LOAD failure")
        (ok (search "pool-kill-worker" text)
            "recovery hint surfaces in the rendered text")))))

(deftest build-run-tests-response-does-not-call-zero-tests-a-pass
  (testing "a run that executed nothing is not reported as green"
    ;; Zero failures out of zero tests is what let a mis-detected framework
    ;; report success while running nothing: the agent reads content[].text,
    ;; sees the banner, and believes its suite is green.  It is not a failure
    ;; either -- a system may genuinely have no tests -- so the banner says so.
    (flet ((banner (passed failed pending &key (framework :rove) failed-tests)
             (gethash "text"
                      (aref (gethash
                             "content"
                             (build-run-tests-response
                              (cl-mcp/src/test-runner/result::make-test-result
                               :passed passed :failed failed :pending pending
                               :failed-tests failed-tests
                               :framework framework :duration 1)))
                            0))))
      (let ((text (banner 0 0 0)))
        (ok (search "NO TESTS RAN" text) "the banner must say nothing ran")
        (ok (not (search "✓ PASS" text)) "and must not claim a pass"))
      (ok (search "✓ PASS" (banner 3 0 0))
          "a run that did execute tests still passes")
      (ok (search "✗ FAIL" (banner 0 1 0))
          "and a failing run still fails")
      ;; The ASDF fallback reports no counts at all, so its SUCCESS is also
      ;; zero/zero.  Calling that "no tests ran" would be false -- and so is
      ;; calling it a pass: a runner that reports failures by its return value
      ;; (prove, rove:run) returns normally from a red suite too (#131).
      (let ((text (banner 0 0 0 :framework :asdf)))
        (ok (search "RAN, RESULT UNKNOWN" text)
            "a successful asdf:test-system run says its result is unknown")
        (ok (not (search "✓ PASS" text)) "not that it passed")
        (ok (not (search "NO TESTS RAN" text)) "nor that nothing ran"))
      ;; Likewise, entries in failed_tests prove something ran.
      (ok (not (search "NO TESTS RAN"
                       (banner 0 0 0 :failed-tests
                               (list (cl-mcp/src/test-runner/result::make-failure-detail
                                      :test-name "x" :reason "y")))))
          "a non-empty failure list contradicts an empty run"))))

(deftest build-run-tests-response-names-its-verdict
  ;; A client shown only the structured report (Claude Code shows
  ;; structuredContent in place of the text) must read the same judgement the
  ;; headline gives, so each headline has a verdict, decided with it.
  (flet ((response (passed failed pending &key (framework :rove) failed-tests unreached outside)
           (let ((result (cl-mcp/src/test-runner/result::make-test-result
                          :passed passed :failed failed :pending pending
                          :failed-tests failed-tests :framework framework :duration 1)))
             (when unreached
               (setf (gethash "unreached_tests" result) (coerce unreached 'vector)))
             (when outside
               (setf (gethash "suites_outside_root" result) (coerce outside 'vector)))
             (build-run-tests-response result))))
    (let ((failure (list (cl-mcp/src/test-runner/result::make-failure-detail
                          :test-name "x" :reason "y"))))
      (loop for (expected headline response)
              in (list (list "pass" "✓ PASS" (response 3 0 0))
                       (list "fail" "✗ FAIL" (response 2 1 0 :failed-tests failure))
                       (list "no-tests-ran" "⚠ NO TESTS RAN" (response 0 0 0))
                       (list "result-unknown" "⚠ RAN, RESULT UNKNOWN"
                             (response 0 0 0 :framework :asdf))
                       (list "all-skipped" "⚠ ALL SKIPPED" (response 0 0 2))
                       (list "pass-incomplete" "⚠ PASS, BUT 1 TEST DID NOT RUN"
                             (response 3 0 0 :framework :fiveam :unreached '("a::t1")))
                       (list "pass-incomplete" "⚠ PASS, BUT 2 SUITES ARE OUTSIDE"
                             (response 3 0 0 :framework :fiveam :outside '("a::s1" "a::s2")))
                       (list "fail" "✗ FAIL"
                             (response 2 1 0 :framework :fiveam :failed-tests failure
                                             :unreached '("a::t1")))
                       (list "load-failed" "✗ LOAD FAILED"
                             (response 0 1 0 :framework :load-error :failed-tests failure))
                       (list "unresolved" "✗ UNRESOLVED"
                             (response 0 1 0 :framework :unresolved :failed-tests failure))
                       (list "timeout" "✗ TIMEOUT"
                             (build-run-tests-response
                              (cl-mcp/src/test-runner-core:make-timeout-result 5))))
            do (let ((text (gethash "text" (aref (gethash "content" response) 0))))
                 (ok (equal expected (gethash "verdict" response))
                     (format nil "~A is ~A" headline expected))
                 (ok (eql 0 (search headline text))
                     (format nil "and its text opens with ~A" headline)))))))

(deftest run-tests-keeps-a-verdict-even-if-a-capture-outgrows-the-line
  ;; Simulate a raised capture limit. After escaping, stdout alone is
  ;; larger than a worker line. A generic RPC error would lose the index.
  (let* ((cl-mcp/src/object-registry::*object-registry*
           (cl-mcp/src/object-registry::make-object-registry))
         (output (make-string 3000000 :initial-element (code-char 0)))
         (failure (cl-mcp/src/tools/helpers:make-ht "test_name" "red"))
         (raw (cl-mcp/src/tools/helpers:make-ht
               "framework" "rove" "passed" 2 "failed" 1
               "failed_tests" (vector failure) "stdout" output))
         (report (build-run-tests-response raw))
         (summary (gethash "text" (aref (gethash "content" report) 0)))
         (index (aref (gethash "failures_index" report) 0))
         (id (gethash "report_object_id" report))
         (saved (and id (cl-mcp/src/object-registry::lookup-object id))))
    (ok (equal "fail" (gethash "verdict" report)))
    (ok (= 1 (gethash "failed" report)))
    (ok (= 2 (gethash "passed" report)))
    (ok (eq failure (cl-mcp/src/object-registry::lookup-object (gethash "object_id" index))))
    (ok (and id (search id summary)))
    (ok (and saved (eq output (gethash "stdout" saved))))
    (ok (< (length (cl-mcp/src/utils/sanitize:encode-json-line report)) 100000))))

(deftest run-tests-marks-a-cut-within-a-single-skipped-test
  (let* ((entry (cl-mcp/src/tools/helpers:make-ht
                 "test_name" "partly" "status" "passed"
                 "reasons" #("a" "b" "c" "d" "e" "f" "g")))
         (raw (cl-mcp/src/tools/helpers:make-ht
               "framework" "rove" "passed" 1 "skipped_tests" (vector entry)))
         (report (build-run-tests-response raw))
         (id (gethash "skipped_tests_object_id" report))
         (shown (aref (gethash "skipped_tests" report) 0))
         (summary (gethash "text" (aref (gethash "content" report) 0))))
    (ok (equal "pass" (gethash "verdict" report)))
    (ok (equalp #("a" "b" "c" "d" "e") (gethash "reasons" shown)))
    (ok (eql 2 (gethash "reasons_omitted" shown)))
    (ok (search "2 more reasons" summary))
    (ok (and id (search id summary)))
    (ok (and id (eq entry (aref (cl-mcp/src/object-registry::lookup-object id) 0))))))

(deftest oversized-failure-keeps-its-identity-and-neighbors
  (let ((cl-mcp/src/object-registry::*object-registry*
          (cl-mcp/src/object-registry::make-object-registry))
        (long (make-string 70000 :initial-element #\r))
        (source (cl-mcp/src/tools/helpers:make-ht "file" "sample.lisp" "line" 37)))
    (flet ((failure (name reason)
             (cl-mcp/src/tools/helpers:make-ht "test_name" name "reason" reason
                                               "source" source)))
      (dolist (at '(0 3))
        (let* ((failures (vector (failure "a" "one") (failure "b" "two")
                                 (failure "c" "three") (failure "d" "four")))
               (large (aref failures at)))
          (setf (gethash "reason" large) long)
          (let* ((raw (cl-mcp/src/test-runner/result:make-test-result
                       :failed 4 :framework :rove :failed-tests failures))
                 (report (build-run-tests-response raw))
                 (kept (gethash "failed_tests" report))
                 (index (gethash "failures_index" report))
                 (id (gethash "object_id" (aref index at))))
            (ok (equal '("a" "b" "c" "d")
                       (map 'list (lambda (f) (gethash "test_name" f)) kept)))
            (ok (zerop (gethash "failed_tests_omitted" report 0)))
            (ok (eq large (cl-mcp/src/object-registry::lookup-object id)))
            (ok (= 70000 (length (gethash "reason" large))))
            (when (= (length kept) 4)
              (let ((shown (aref kept at)))
                (ok (equalp source (gethash "source" shown)))
                (ok (search "chars cut" (gethash "reason" shown)))
                (ok (equal "two" (gethash "reason" (aref kept 1))))))))))))

(deftest oversized-failure-name-still-leaves-room-for-the-next-test
  (let* ((name (make-string 70000 :initial-element #\n))
         (first (cl-mcp/src/tools/helpers:make-ht "test_name" name))
         (second (cl-mcp/src/tools/helpers:make-ht "test_name" "next"))
         (raw (cl-mcp/src/test-runner/result:make-test-result
               :framework :rove :failed 2 :failed-tests (vector first second)))
         (report (build-run-tests-response raw))
         (kept (gethash "failed_tests" report)))
    (ok (= 2 (length kept)))
    (when (= 2 (length kept))
      (ok (search "chars cut" (gethash "test_name" (aref kept 0))))
      (ok (equal "next" (gethash "test_name" (aref kept 1)))))
    (ok (= 70000 (length (gethash "test_name" first))))))

(deftest oversized-assertion-values-keep-the-next-failure
  (let* ((values (make-array 5000 :initial-element "short"))
         (first (cl-mcp/src/tools/helpers:make-ht "test_name" "many" "values" values))
         (second (cl-mcp/src/tools/helpers:make-ht "test_name" "next" "values" #("x")))
         (raw (cl-mcp/src/test-runner/result:make-test-result
               :framework :rove :failed 2 :failed-tests (vector first second)))
         (report (build-run-tests-response raw))
         (kept (gethash "failed_tests" report)))
    (ok (= 2 (length kept)))
    (when (= 2 (length kept))
      (let ((shown (aref kept 0)))
        (ok (= 5000 (+ (length (gethash "values" shown))
                       (gethash "values_omitted" shown 0))))
        (ok (plusp (gethash "values_omitted" shown 0)))
        (ok (equal "next" (gethash "test_name" (aref kept 1))))))
    (ok (= 5000 (length (gethash "values" first))))))

(deftest load-failed-keeps-the-compiler-tail-alongside-the-hint
  (let* ((stderr (with-output-to-string (out)
                   (loop for line from 1 to 40
                         do (format out "~140A~%" (if (= line 26) "caught ERROR" "context")))))
         (tail (cl-mcp/src/test-runner/result::%tail-lines stderr 40 4000)))
    (dolist (cause (list "compile error" (make-string 10000 :initial-element #\x)))
      (let* ((message (cl-mcp/src/test-runner/result:%format-load-error
                       "example" (make-condition 'simple-error :format-control cause)
                       stderr "while compiling sample.lisp"))
             (condition (make-condition 'cl-mcp/src/test-runner/result:test-system-compile-failed
                                        :format-control "~A" :format-arguments (list message)))
             (raw (cl-mcp/src/test-runner/result:make-load-failure-result "example" condition))
             (reason (gethash "reason" (aref (gethash "failed_tests" raw) 0)))
             (report (build-run-tests-response raw))
             (text (gethash "text" (aref (gethash "content" report) 0))))
        (ok (> (length reason) 4000))
        (ok (search "caught ERROR" reason))
        (ok (search "caught ERROR" text))
        (ok (search tail text))
        (ok (search "while compiling sample.lisp" text))
        (ok (search "Hint: the file did not compile" text))
        (ok (< (length text) 9000))))))

(deftest large-failures-fit-on-the-worker-wire
  ;; The values alone exceed the worker's 16 Mi character line. Use the
  ;; real wire encoder, including the index and the legacy fields.
  (let* ((cl-mcp/src/object-registry::*object-registry*
           (cl-mcp/src/object-registry::make-object-registry))
         (value (make-string 50000 :initial-element #\v))
         (failures (loop for n below 340
                         collect (cl-mcp/src/tools/helpers:make-ht
                                  "test_name" (format nil "test-~D" n)
                                  "values" (vector value))))
         (report (build-run-tests-response
                  (cl-mcp/src/test-runner/result:make-test-result
                   :framework :rove :failed 340 :failed-tests failures
                   :passed 340 :passed-tests (make-list 340 :initial-element value))))
         (wire (cl-mcp/src/utils/sanitize:encode-json-line
                (cl-mcp/src/tools/helpers:result 9 report)))
         (index (gethash "failures_index" report))
         (rest (gethash "failures_index_rest" report)))
    (ok (< (length wire) 1000000))
    (ok (equal "fail" (gethash "verdict" report)))
    (ok (= 340 (gethash "failed" report) (gethash "passed" report)))
    (ok (= 30 (length index)))
    (ok (= 310 (gethash "tests" rest)))
    (ok (eq (first failures)
            (cl-mcp/src/object-registry::lookup-object (gethash "object_id" (aref index 0)))))
    (ok (eq (car (last failures))
            (aref (gethash "test-339"
                           (cl-mcp/src/object-registry::lookup-object
                            (gethash "object_id" rest))) 0)))
    (dolist (field '("failed_tests" "passed_tests"))
      (let ((kept (length (gethash field report)))
            (omitted (gethash (concatenate 'string field "_omitted") report 0)))
        (ok (plusp omitted))
        (ok (= 340 (+ kept omitted)))))))

(deftest run-tests-bounds-auxiliary-lists-and-keeps-their-originals
  (let* ((cl-mcp/src/object-registry::*object-registry*
           (cl-mcp/src/object-registry::make-object-registry))
         (long (make-string 4000 :initial-element #\r))
         (skip (cl-mcp/src/tools/helpers:make-ht
                "test_name" "sometimes" "status" "passed"
                "reasons" (make-array 50 :initial-element long)))
         (warning (cl-mcp/src/tools/helpers:make-ht
                   "fails_compile" t "file" "bad.lisp" "line" 17 "message" long))
         (names (coerce (loop for i below 75 collect (format nil "name-~D" i)) 'vector))
         (raw (cl-mcp/src/tools/helpers:make-ht
               "framework" "fiveam" "passed" 7
               "skipped_tests" (make-array 75 :initial-element skip)
               "warning_records" (make-array 75 :initial-element warning)
               "unreached_tests" names "suites_outside_root" names
               "empty_tests" names "empty_test_count" 75
               "plan_mismatches" (make-array
                                  75 :initial-element
                                  (cl-mcp/src/tools/helpers:make-ht
                                   "file" long "planned" 4 "observed" 0))))
         (report (build-run-tests-response raw))
         (reply (cl-mcp/src/tools/helpers:result 2 report))
         (data (gethash "structuredContent"
                        (gethash "result"
                                 (cl-mcp/src/test-runner::%publish-test-report
                                  reply "2025-06-18"))))
         (summary (gethash "summary" data)))
    (ok (equal "pass-incomplete" (gethash "verdict" data)))
    (ok (search "75 TESTS DID NOT RUN" summary))
    (ok (search "bad.lisp:17" summary))
    (ok (search "name-19" summary))
    (let ((has-extra-name (not (null (search "name-20" summary)))))
      (ok (not has-extra-name)))
    (ok (< (length summary) 120000))
    (let ((has-long-message (not (null (search long summary)))))
      (ok (not has-long-message)))
    (ok (< (length (cl-mcp/src/utils/sanitize:encode-json-line data)) 300000))
    (dolist (field '("skipped_tests" "warning_records" "unreached_tests" "suites_outside_root"
                     "empty_tests" "plan_mismatches"))
      (let ((id (gethash (concatenate 'string field "_object_id") data)))
        (ok (= 20 (length (gethash field data))))
        (ok (eql 55 (gethash (concatenate 'string field "_omitted") data)))
        (ok (and id (search id summary)))
        (ok (and id (eq (gethash field raw) (cl-mcp/src/object-registry::lookup-object id))))))
    (ok (= 4000 (length (gethash "message" warning))))
    (ok (= 50 (length (gethash "reasons" skip))))))

(deftest run-tests-keeps-the-ends-of-a-long-load-or-resolution-error
  (dolist (framework '(:load-error :unresolved))
    (let* ((reason (concatenate 'string "condition name " (make-string 100000 :initial-element #\a)
                                " Hint: fix this file"))
           (failure (cl-mcp/src/tools/helpers:make-ht "test_name" "load" "reason" reason))
           (raw (cl-mcp/src/test-runner/result:make-test-result
                 :framework framework :failed 1 :failed-tests (list failure)))
           (report (build-run-tests-response raw))
           (summary (gethash "text" (aref (gethash "content" report) 0))))
      (ok (< (length summary) (if (eq framework :load-error) 9000 6000)))
      (ok (search "condition name" summary))
      (ok (search "Hint: fix this file" summary))
      (ok (search "[object-id: " summary))
      (ok (null (gethash "failures_index" report))))))

(deftest run-tests-bounds-the-registered-names-in-an-unresolved-report
  (let ((registered (make-hash-table)))
    (loop for name being the external-symbols of (find-package :cl)
          repeat 80 do (setf (gethash name registered) t))
    (let* ((raw (handler-case
                    (cl-mcp/src/test-runner/protocol::%resolve-registered-test
                     "NO-SUCH" (find-package :cl) :rove registered)
                  (cl-mcp/src/test-runner/result:test-resolution-error (condition)
                    (cl-mcp/src/test-runner/result:make-resolution-failure-result condition))))
           (report (build-run-tests-response raw))
           (summary (gethash "text" (aref (gethash "content" report) 0)))
           (id (gethash "available_tests_object_id" report))
           (all (and id (cl-mcp/src/object-registry::lookup-object id))))
      (ok (search "NO-SUCH" summary))
      (ok (search "Available in COMMON-LISP" summary))
      (ok (eql 60 (gethash "available_tests_omitted" report)))
      (ok (= 20 (length (gethash "available_tests" report))))
      (ok (= 80 (length all)))
      (ok (and id (search id summary))))))

(deftest build-run-tests-response-bounds-its-failure-list
  ;; A broken shared fixture fails dozens of tests.  Written out whole, the
  ;; list went into the text and, as summary, into structuredContent beside
  ;; failed_tests, with no bound.  The text details the first failures with
  ;; each long field cut at its middle, lists the tests the next ones come
  ;; from and counts the rest, each under an object-id that holds them whole;
  ;; structuredContent carries that index in place of failed_tests.
  (let* ((detailed cl-mcp/src/tools/response-builders::*failures-detailed*)
         (indexed cl-mcp/src/tools/response-builders::*failures-indexed*)
         (field-max cl-mcp/src/tools/response-builders::*failure-field-max-chars*)
         (half (floor field-max 2))
         (long (lambda (char)
                 (concatenate 'string "HEAD" (make-string (* 3 field-max) :initial-element char)
                              "TAIL")))
         (long-description (funcall long #\d))
         (long-form (funcall long #\f))
         (long-value (funcall long #\v))
         (long-reason (funcall long #\r))
         (long-frame (funcall long #\i))
         (long-name (concatenate 'string "pkg::" (funcall long #\n)))
         ;; The undetailed tests the index reaches: it holds the detailed
         ;; failures' tests and pkg::repeated first.
         (last-listed (- indexed detailed 1))
         ;; A registry of the test's own: the ids are checked against it, and
         ;; a live worker's is left alone.
         (cl-mcp/src/object-registry::*object-registry*
           (cl-mcp/src/object-registry::make-object-registry)))
    (labels ((detail (name &rest fields)
               (let ((ht (cl-mcp/src/test-runner/result::make-failure-detail
                          :test-name name :description "Expect (= 1 2) to be true."
                          :form '(= 1 2) :values '(1 2))))
                 ;; Printed fields as the runner records them, without the
                 ;; quotes %SOURCE-TEXT puts on a string.
                 (loop for (key value) on fields by #'cddr
                       do (setf (gethash key ht) value))
                 ht))
             (response (failures &key (framework :rove))
               (build-run-tests-response
                (cl-mcp/src/test-runner/result::make-test-result
                 :passed 1 :failed (length failures) :pending 0 :failed-tests failures
                 :passed-tests (list "pkg::green") :framework framework :duration 1)))
             (text (response)
               (gethash "text" (aref (gethash "content" response) 0)))
             (cut (text)
               (format nil "~A … [~D of ~D chars cut; whole under its object-id] … ~A"
                       (subseq text 0 half) (- (length text) (* 2 half)) (length text)
                       (subseq text (- (length text) half))))
             (occurrences (part text)
               (loop for start = 0 then (1+ at)
                     for at = (search part text :start2 start)
                     while at count t))
             (id-after (prefix text)
               ;; The object-id on the line PREFIX starts, or NIL.
               (let* ((line (search prefix text))
                      (end (and line (position #\Newline text :start line)))
                      (open (and line (search "[object-id: " text :start2 line :end2 end))))
                 (and open (subseq text (+ open 12) (position #\] text :start open)))))
             (object (id)
               (cl-mcp/src/object-registry::lookup-object id))
             (structured (response)
               (let* ((inline (cl-mcp/src/tools/helpers:result 7 response))
                      (pooled (yason:parse (with-output-to-string (s) (yason:encode inline s))
                                           :json-arrays-as-vectors t
                                           :json-booleans-as-symbols t
                                           :json-nulls-as-keyword t)))
                 (loop for (path reply) in (list (list "inline" inline) (list "pooled" pooled))
                       collect (list path
                                     (gethash "structuredContent"
                                              (gethash "result"
                                                       (cl-mcp/src/test-runner::%publish-test-report
                                                        reply "2025-06-18"))))))))
      ;; Detailed: the first ones, each with one long field.  Then one test
      ;; failing five assertions, the long-named test failing again, and more
      ;; distinct tests than are indexed, the last failing twice.
      (let* ((failures
               (append
                (list (detail "pkg::long-description" "description" long-description)
                      (detail "pkg::long-form" "form" long-form)
                      (detail "pkg::long-value" "values" (vector "1" long-value))
                      (detail "pkg::long-error" "reason" long-reason "signalled" t
                              "error_frame" long-frame)
                      (detail long-name))
                (loop for i from 6 to detailed
                      collect (detail (format nil "pkg::detailed-~D" i)))
                (loop repeat 5 collect (detail "pkg::repeated"
                                               "source" (cl-mcp/src/tools/helpers:make-ht "file" "r.lisp" "line" 7)))
                (list (detail long-name))
                (loop for i from 1 to (+ last-listed 4)
                      collect (detail (format nil "pkg::undetailed-~D" i)))
                (list (detail (format nil "pkg::undetailed-~D" (+ last-listed 4))))))
             (total (length failures))
             (response (response failures))
             (text (text response))
             (index (gethash "failures_index" response))
             (rest (gethash "failures_index_rest" response)))
        (ok (= detailed (occurrences "     Form: " text))
            "the first failures are written out with their details")
        (ok (search (format nil "  ~D more failures without details, from:~%"
                            (- total detailed))
                    text)
            "the text says how many follow without details")
        (ok (search (format nil "  1. pkg::long-description [object-id: ") text)
            "detailed failures are numbered from one, and one with a cut field has an id")
        (ok (search (format nil "  ~D. pkg::detailed-~D~%" detailed detailed) text)
            "one with nothing cut has none")
        (ok (search (format nil "  5. ~A [object-id: " (cut long-name)) text)
            "a long name in the detailed part is cut")
        (let ((failure (object (id-after "  2. pkg::long-form" text))))
          (ok (eq failure (nth 1 failures))
              "the id of a cut failure is that failure")
          (ok (equal long-form (gethash "form" failure))
              "which holds the field whole"))
        (ok (= 1 (occurrences "    pkg::repeated (5 failures in all) [object-id: " text))
            "a test failing several assertions is listed once, with its count")
        (ok (search (format nil "    ~A (2 failures in all) [object-id: " (cut long-name))
                    text)
            "a detailed test failing again is listed, its name cut")
        (let ((both (object (id-after (format nil "    ~A" (cut long-name)) text))))
          (ok (and (= 2 (length both)) (eq (nth 4 failures) (aref both 0)))
              "its id holds its detailed failure too"))
        (ok (null (search (format nil "    pkg::detailed-~D [" detailed) text))
            "a test whose failures are all detailed is not listed again")
        (ok (search (format nil "    pkg::undetailed-~D [object-id: " last-listed) text)
            "the list reaches the index's limit")
        (ok (null (search (format nil "pkg::undetailed-~D " (1+ last-listed)) text))
            "and stops there")
        (ok (search (format nil "    ... and 5 more failures from 4 more tests [object-id: ")
                    text)
            "the rest are counted")
        (ok (search (format nil "  inspect-object an object-id to read those failures ~
                                 whole: a vector lists each failure's own id, a table ~
                                 each test's.~%")
                    text)
            "the text says how to read them")
        ;; One per indexed test and one for the rest; the cut detailed
        ;; failures reuse their tests' ids, but for the long-named test's,
        ;; whose test failed twice.
        (ok (= (cl-mcp/src/object-registry::registry-count) (+ indexed 2))
            "a run registers its tests, the rest, and a cut failure of a test with several")
        (ok (eq (nth 4 failures) (object (id-after "  5. " text)))
            "that cut failure's id is the failure itself, not its test's vector")
        (ok (equal (id-after "  1. pkg::long-description" text)
                   (gethash "object_id" (aref index 0)))
            "a cut failure that is its test's only one shares that test's id")
        (loop for (label whole) in (list (list "a description" long-description)
                                         (list "a form" long-form)
                                         (list "a value" (format nil "1, ~A" long-value))
                                         (list "an error" long-reason)
                                         (list "a frame" long-frame)
                                         (list "a detailed name" long-name))
              do (ok (search (cut whole) text)
                     (format nil "~A is cut at its middle, keeping both ends" label)))
        (ok (search (format nil "Error: ~A" (cut long-reason)) text)
            "an escaped error keeps its label")
        (ok (null (search (subseq long-form 0 (1+ half)) text))
            "nothing past a field's limit reaches the text")
        ;; The index.
        (ok (= indexed (length index)) "the index holds as many tests as it may")
        (let ((repeated (find "pkg::repeated" index
                              :key (lambda (e) (gethash "test_name" e)) :test #'equal)))
          (ok (eql 5 (gethash "failures" repeated)) "an entry counts its test's failures")
          (ok (equal "r.lisp" (gethash "file" (gethash "source" repeated)))
              "and says where the test is")
          (ok (equal (gethash "object_id" repeated) (id-after "    pkg::repeated" text))
              "under the id the text gives")
          (ok (equalp (coerce (subseq failures detailed (+ detailed 5)) 'vector)
                      (object (gethash "object_id" repeated)))
              "which holds those failures"))
        (ok (eq (nth 0 failures) (object (gethash "object_id" (aref index 0))))
            "a test with one failure is indexed as that failure")
        (let ((long-entry (aref index 4)))
          (ok (and (equal (cut long-name) (gethash "test_name" long-entry))
                   (eql 2 (gethash "failures" long-entry)))
              "an entry's name is cut, and its count covers detailed failures too"))
        (let ((table (object (gethash "object_id" rest))))
          (ok (and (= 4 (hash-table-count table))
                   (= 2 (length (gethash (format nil "pkg::undetailed-~D" (+ last-listed 4))
                                         table))))
              "the rest's id is a table from test name to its failures"))
        (ok (and (eql 5 (gethash "failures" rest)) (eql 4 (gethash "tests" rest))
                 (equal (gethash "object_id" rest)
                        (id-after "    ... and 5 more failures" text)))
            "the rest are counted under one id that holds them")
        (let ((kept (gethash "failed_tests" response)))
          (ok (= total (length kept)) "the result's failed_tests keeps every failure")
          (ok (equal long-form (gethash "form" (aref kept 1)))
              "and every field whole"))
        (loop for (path data) in (structured response)
              do (ok (equal text (gethash "summary" data))
                     (format nil "~A: the structured summary is the bounded text" path))
                 (ok (= indexed (length (gethash "failures_index" data)))
                     (format nil "~A: structuredContent carries the index" path))
                 (ok (gethash "failures_index_rest" data)
                     (format nil "~A: and the rest" path))
                 (ok (null (nth-value 1 (gethash "failed_tests" data)))
                     (format nil "~A: in place of failed_tests" path))
                 (ok (null (nth-value 1 (gethash "passed_tests" data)))
                     (format nil "~A: and without passed_tests" path))))
      (let* ((few (loop for i from 1 to detailed collect (detail (format nil "pkg::t~D" i))))
             (response (response few))
             (text (text response)))
        (ok (= detailed (occurrences "     Form: " text))
            "up to the limit every failure is written out")
        (ok (null (search "more failure" text))
            "and nothing is said to be left out")
        (ok (null (search "[object-id" text))
            "nor is an id given when nothing is cut")
        (ok (= detailed (length (gethash "failures_index" response)))
            "though the index lists every test"))
      (let ((just-over (make-string (1+ field-max) :initial-element #\j)))
        (ok (search (format nil "Form: ~A~%" just-over)
                    (text (response (list (detail "pkg::just-over" "form" just-over)))))
            "a field the marker would lengthen is left whole"))
      ;; A load or resolution failure is one synthetic failure whose reason is
      ;; the whole report. This one fits the larger budget and needs no index.
      (let ((report (concatenate 'string (make-string (* 2 field-max) :initial-element #\c)
                                 (format nil "~%~%Hint: fix the file it names."))))
        (dolist (framework '(:load-error :unresolved :timeout))
          (let ((response (response (list (detail "pkg::load" "reason" report))
                                    :framework framework)))
            (ok (search report (text response))
                (format nil "a ~(~A~) reason is written whole, hint and all" framework))
            (ok (null (gethash "failures_index" response))
                (format nil "a ~(~A~) report has no index" framework))
            (loop for (path data) in (structured response)
                  do (ok (and (search report (gethash "summary" data))
                              (null (nth-value 1 (gethash "failed_tests" data))))
                         (format nil "~A: its structured report has it whole in summary, ~
                                      and no failed_tests"
                                 path))))))
      ;; Rove names a test without its package: two packages' tests of one
      ;; name are told apart by their source files.  A test's own failures
      ;; come one after another, whatever source each assertion names.
      (flet ((in (file name)
               (detail name "source" (cl-mcp/src/tools/helpers:make-ht "file" file))))
        (let ((index (gethash "failures_index"
                              (response (list (in "a.lisp" "same") (detail "other")
                                              (in "b.lisp" "same"))))))
          (ok (= 3 (length index)) "tests of one name in two files are indexed apart"))
        (let ((index (gethash "failures_index"
                              (response (list (in "a.lisp" "mixed") (detail "mixed")
                                              (in "helper.lisp" "mixed"))))))
          (ok (and (= 1 (length index)) (eql 3 (gethash "failures" (aref index 0))))
              "one test's failures stay one entry, whatever their sources"))
        (let* ((cl-mcp/src/tools/response-builders::*failures-indexed* 1)
               (rest (gethash "failures_index_rest"
                              (response (list (detail "first") (in "a.lisp" "dup")
                                              (detail "between") (in "b.lisp" "dup")))))
               (table (object (gethash "object_id" rest))))
          (ok (and (eql 3 (gethash "tests" rest)) (= 3 (hash-table-count table))
                   (gethash "dup" table) (gethash "dup (b.lisp)" table))
              "past the index, a second test of one name keeps its own key")))
      (let ((text (text (response (loop for i from 1 to (1+ detailed)
                                        collect (detail (format nil "pkg::t~D" i)))))))
        (ok (search (format nil "    pkg::t~D [object-id: " (1+ detailed)) text)
            "the first failure past the detailed ones is listed"))
      (loop for (path data) in (structured (response '()))
            do (ok (null (nth-value 1 (gethash "failed_tests" data)))
                   (format nil "~A: a pass has no failed_tests either" path))))))

(deftest build-run-tests-response-writes-index-sources-relative-to-the-root
  ;; failures_index is what an agent reads on every failing run; an absolute
  ;; source path repeated the checkout's prefix in each of its entries.  It
  ;; names a file as clgrep-search does: a filesystem path, relative to the
  ;; project root under it.  failed_tests and the failures keep what Rove
  ;; recorded, SBCL's namestring, which escapes [ and * for the reader.
  (let ((recorded (lambda (native) (namestring (uiop:parse-native-namestring native))))
        (cl-mcp/src/object-registry::*object-registry*
          (cl-mcp/src/object-registry::make-object-registry)))
    (labels ((failure (name source)
               (let ((ht (cl-mcp/src/test-runner/result::make-failure-detail
                          :test-name name :form '(= 1 2) :values '(1 2))))
                 (setf (gethash "source" ht) source)
                 ht))
             (at (name native)
               (failure name (cl-mcp/src/tools/helpers:make-ht
                              "file" (funcall recorded native) "line" 3)))
             (index (failures root)
               (let ((cl-mcp/src/project-root:*project-root*
                       (and root (uiop:ensure-directory-pathname
                                  (uiop:parse-native-namestring root)))))
                 (map 'list (lambda (entry) (gethash "source" entry))
                      (gethash "failures_index"
                               (build-run-tests-response
                                (cl-mcp/src/test-runner/result::make-test-result
                                 :passed 0 :failed (length failures) :pending 0
                                 :failed-tests failures :framework :rove :duration 1))))))
             (files (sources)
               (mapcar (lambda (source) (gethash "file" source)) sources)))
      (ok (search "\\[" (funcall recorded "/srv/clmcp-index-root/tests/a[1]-test.lisp"))
          "Rove's file is a namestring escaped for the reader")
      (let* ((under (at "under" "/srv/clmcp-index-root/tests/a[1]-test.lisp"))
             (failures (list under
                             (at "outside" "/opt/clmcp-else[2]/star*.lisp")
                             (failure "relative" (cl-mcp/src/tools/helpers:make-ht
                                                  "file" "repl-eval" "line" 3))))
             (sources (index failures "/srv/clmcp-index-root/")))
        (ok (equal '("tests/a[1]-test.lisp" "/opt/clmcp-else[2]/star*.lisp" "repl-eval")
                   (files sources))
            "under the root relative, outside it absolute, both unescaped; a bare name kept")
        (ok (every (lambda (source) (eql 3 (gethash "line" source))) sources)
            "an entry's source keeps its line")
        (ok (equal (funcall recorded "/srv/clmcp-index-root/tests/a[1]-test.lisp")
                   (gethash "file" (gethash "source" under)))
            "the failure keeps its source as recorded, for failed_tests and its object-id"))
      (ok (equal '("tests/b.lisp")
                 (files (index (list (at "b" "/srv/clmcp[old]/tests/b.lisp"))
                               "/srv/clmcp[old]/")))
          "a root with [ in its name holds its files")
      (ok (equal '("/srv/clmcp-index-root/tests/a[1].lisp")
                 (files (index (list (at "a" "/srv/clmcp-index-root/tests/a[1].lisp")) nil)))
          "without a project root a file is absolute, unescaped")
      ;; An unbalanced [ does not parse as a namestring: the file is kept as
      ;; recorded rather than failing the response.
      (let ((unparsed "/srv/clmcp-index-root/tests/a[1.lisp"))
        (ok (equal (list unparsed)
                   (files (index (list (failure "unparsed" (cl-mcp/src/tools/helpers:make-ht
                                                            "file" unparsed)))
                                 "/srv/clmcp-index-root/")))
            "a file that does not parse is kept as recorded"))
      (ok (equal '("somewhere")
                 (index (list (failure "string" "somewhere")) "/srv/clmcp-index-root/"))
          "a source that is no table is kept"))))

;;; ---------------------------------------------------------------------------
;;; FiveAM Suite Matching
;;; ---------------------------------------------------------------------------

(defvar *fabricated-suite-packages* nil
  "Packages created by %FABRICATE-SUITE-SYMBOL, deleted on test cleanup.")

(defun %fabricate-suite-symbol (package-name symbol-name)
  "Intern SYMBOL-NAME in PACKAGE-NAME, creating that package when necessary.
A package created here is recorded in *FABRICATED-SUITE-PACKAGES* so
%DELETE-FABRICATED-PACKAGES can remove it; a package that already existed is
left alone.  Fabricating suite symbols this way exercises the FiveAM suite
matcher without requiring FiveAM to be loaded."
  (let ((package (find-package package-name)))
    (unless package
      (setf package (make-package package-name :use nil))
      (push package *fabricated-suite-packages*))
    (intern symbol-name package)))

(defun %delete-fabricated-packages ()
  "Delete and forget every package created by %FABRICATE-SUITE-SYMBOL."
  (dolist (package *fabricated-suite-packages*)
    (ignore-errors (delete-package package)))
  (setf *fabricated-suite-packages* nil))

(defun %suite-matches-system-p (package-name symbol-name system-name)
  "Return true when a fabricated suite PACKAGE-NAME::SYMBOL-NAME belongs to
SYSTEM-NAME, according to the internal FiveAM suite matcher."
  (cl-mcp/src/test-runner/fiveam::%fiveam-suite-matches-system-p
   (%fabricate-suite-symbol package-name symbol-name)
   system-name))

(deftest fiveam-suite-matcher-matches-suite-and-package-names
  (testing "a FiveAM suite is matched by its package name as well as its own name"
    (unwind-protect
         (progn
           ;; The reported regression: run-tests is called with the test system
           ;; name while the suite is an ordinary symbol interned in the
           ;; package-inferred test package, so its symbol name alone carries
           ;; no system information.
           (ok (%suite-matches-system-p "X/TESTS" "X-TESTS" "x/tests")
               "X/TESTS::X-TESTS belongs to system x/tests")
           (ok (%suite-matches-system-p "FA/TESTS" "ALL-TESTS" "fa/tests")
               "a plainly named suite is matched through its package name")
           ;; Classic layout: test system my-project/tests, suite symbol
           ;; MY-PROJECT-TESTS -- the system name written with dashes, which
           ;; is exactly the derived candidate.
           (ok (%suite-matches-system-p "SOME-OTHER-PKG" "MY-PROJECT-TESTS"
                                        "my-project/tests")
               "MY-PROJECT-TESTS belongs to system my-project/tests")
           ;; Pre-existing behaviour must survive the widening.
           (ok (%suite-matches-system-p "SOME-OTHER-PKG" "PLAIN-SYSTEM"
                                        "plain-system")
               "an exact suite-name match still works")
           ;; `(def-suite :my-project)` -- the dominant idiom in the wild.
           ;; A keyword suite has no package to fall back on, so the primary
           ;; system name must be an exact candidate.  A survey of 89 FiveAM
           ;; test systems from Quicklisp selected nothing for 69 of them
           ;; while it was missing.
           (ok (%suite-matches-system-p "KEYWORD" "MY-PROJECT"
                                        "my-project/tests")
               "a keyword suite named after the primary system is found")
           (ok (%suite-matches-system-p "KEYWORD" "CHANL" "chanl/tests")
               "the same for a real project's layout")
           ;; A deeper system still finds its own package and its own
           ;; dashed spelling; only the parent-derived names are dropped.
           (ok (%suite-matches-system-p "FOO/TESTS/UNIT" "ALL-TESTS"
                                        "foo/tests/unit")
               "a sub-system finds its own package")
           (ok (%suite-matches-system-p "SOMEWHERE" "FOO-TESTS-UNIT"
                                        "foo/tests/unit")
               "and its own dashed spelling")
           ;; A dot nests a package just as a slash does.
           (ok (%suite-matches-system-p "CL-YAML-TEST.PARSER" "PARSER"
                                        "cl-yaml-test")
               "a dot-nested sub-package belongs to the system")
           ;; An unqualified system still finds its conventionally named test
           ;; package, which is what the dash candidates exist for now that
           ;; "-" no longer grows a prefix.
           (ok (%suite-matches-system-p "FOO-TESTS" "ALL-TESTS" "foo")
               "system foo finds its FOO-TESTS package")
           (ok (%suite-matches-system-p "FOO/TESTS" "ALL-TESTS" "foo")
               "system foo finds its FOO/TESTS package")
           (ok (%suite-matches-system-p "SOME-OTHER-PKG" "FOO-TEST" "foo")
               "the singular FOO-TEST spelling is found too")
           (ok (%suite-matches-system-p "SOME-OTHER-PKG" "PLAIN-SYSTEM/UNIT"
                                        "plain-system")
               "a sub-system suite name still matches"))
      (%delete-fabricated-packages))))

(deftest fiveam-suite-matcher-rejects-unrelated-names
  (testing "suites belonging to unrelated systems are never swallowed"
    ;; FiveAM's suite registry is global: every suite of every system loaded
    ;; into the worker is a selection candidate, so an over-broad match runs
    ;; another project's tests and fires its fixtures.  Two earlier spellings
    ;; of this matcher got that wrong, and the negative tests of the day
    ;; passed only by accident of naming -- FABRIC fails against "fa" merely
    ;; because the next character is "B" rather than a separator.  The pairs
    ;; below are the ones that actually collided, including real upstream
    ;; project pairs, so keep names here that differ from the system in the
    ;; *separator* position.
    (unwind-protect
         (progn
           (ok (not (%suite-matches-system-p "XYLOPHONE/TESTS" "XYLOPHONE-TESTS"
                                             "x"))
               "system x must not match the unrelated xylophone/tests package")
           (ok (not (%suite-matches-system-p "FABRIC/TESTS" "FABRIC-TESTS"
                                             "fa/tests"))
               "a longer unrelated name is not a match")
           (ok (not (%suite-matches-system-p "OTHER/TESTS" "TESTS-SUITE"
                                             "fa/tests"))
               "a shared trailing segment (tests) is not a match candidate")
           ;; Wrong while the bare primary name was a candidate.
           (ok (not (%suite-matches-system-p "FOO-UTILS" "ALL-TESTS"
                                             "foo/tests"))
               "a sibling system's package must not match at the hyphen")
           (ok (not (%suite-matches-system-p "FOO/OTHER" "ALL-TESTS"
                                             "foo/tests"))
               "a sibling sub-system's package must not match at the slash")
           (ok (not (%suite-matches-system-p "SOME-OTHER-PKG" "FOO-UTILS-TESTS"
                                             "foo/tests"))
               "a sibling system's suite symbol must not match either")
           ;; Wrong while "-" still grew a prefix, which the slash-only fix
           ;; above did not reach: a system name carrying no slash was its own
           ;; sole candidate, so every sibling sharing the prefix matched.
           ;; These three are real upstream pairs.
           (ok (not (%suite-matches-system-p "LOCAL-TIME-DURATION" "ALL-TESTS"
                                             "local-time"))
               "local-time must not select local-time-duration's suite")
           (ok (not (%suite-matches-system-p "LOG4CL-EXTRAS/TESTS" "MAIN"
                                             "log4cl"))
               "log4cl must not select log4cl-extras's suite")
           (ok (not (%suite-matches-system-p "MITO-ATTACHMENT/TESTS" "ALL-TESTS"
                                             "mito"))
               "mito must not select mito-attachment's suite")
           (ok (not (%suite-matches-system-p "APP-SERVER" "MAIN" "app"))
               "an unqualified system must not swallow its prefix siblings")
           ;; The primary name is an *exact* candidate, never grown into, so
           ;; restoring it for keyword suites does not reopen any of the above.
           (ok (not (%suite-matches-system-p "COMPLETELY-UNRELATED" "FOO-BAR"
                                             "foo"))
               "an exact primary candidate must not grow across the dash")
           (ok (not (%suite-matches-system-p "SOME-VENDOR" "APP-SERVER-SUITE"
                                             "app"))
               "nor match a plugin that names its suite after the host")
           (ok (not (%suite-matches-system-p "APPLIANCE/TESTS" "MAIN" "app"))
               "nor a longer name that merely starts with the system name")
           ;; A deeper system is a component of the test system, not another
           ;; spelling of it.  Deriving primary-name candidates for it made
           ;; a request for one sub-system run the whole parent suite.
           (ok (not (%suite-matches-system-p "FOO/TESTS" "ALL-TESTS"
                                             "foo/tests/unit"))
               "a sub-system must not select its parent test system's suite")
           (ok (not (%suite-matches-system-p "KEYWORD" "FOO" "foo/tests/unit"))
               "nor the primary system's keyword suite"))
      (%delete-fabricated-packages))))

;;; ---------------------------------------------------------------------------
;;; Load-Lock Scope
;;; ---------------------------------------------------------------------------

(defparameter *load-lock-active-p* nil
  "True while the RUN-TESTS load-phase wrapper installed by
RUN-TESTS-LOAD-LOCK-WRAPPER-COVERS-LOAD-PHASE-ONLY is running its thunk.")

(defparameter *lock-state-at-load* :not-loaded
  "Value of *LOAD-LOCK-ACTIVE-P* observed while the probe system was loaded.")

(defparameter *lock-state-at-run* :not-run
  "Value of *LOAD-LOCK-ACTIVE-P* observed while the probe test executed.")

(deftest run-tests-accepts-a-symbol-system-designator
  (testing "a symbol names a system the same way it does for ASDF"
    ;; RUN-TESTS is exported and its own docstrings promise symbol support.
    ;; The entry point normalizes the designator so LOG-EVENT never sees a
    ;; symbol (yason cannot encode one), and normalizing with CL:STRING
    ;; instead of ASDF:COERCE-NAME upcased it -- ASDF downcases a symbol but
    ;; takes a string verbatim, so every symbol designator became
    ;; "Component ... not found".  Nothing covered this path, which is how it
    ;; shipped past a green suite.
    (let* ((tmp-dir
             (uiop:ensure-directory-pathname
              (uiop:merge-pathnames*
               (format nil "cl-mcp-symdesig-~A-~A/"
                       (get-universal-time) (random 100000))
               (uiop:temporary-directory))))
           (system-name "symdesig-probe-sys")
           (probe-package "SYMDESIG-PROBE-SYS")
           (asd-path (uiop:merge-pathnames* "symdesig-probe-sys.asd" tmp-dir))
           (src-path (uiop:merge-pathnames* "symdesig-body.lisp" tmp-dir)))
      (unwind-protect
           (progn
             (ensure-directories-exist tmp-dir)
             (with-open-file (s asd-path :direction :output :if-exists :supersede)
               (format s "(asdf:defsystem ~S~%  :depends-on (:rove)~%" system-name)
               (format s "  :components ((:file \"symdesig-body\")))~%"))
             (with-open-file (s src-path :direction :output :if-exists :supersede)
               (format s "(defpackage #:~A (:use #:cl #:rove))~%" probe-package)
               (format s "(in-package #:~A)~%" probe-package)
               (format s "(deftest symdesig-probe-test (ok t))~%"))
             (asdf:load-asd asd-path)
             (let ((result (run-tests (intern (string-upcase system-name)
                                              :keyword)
                                      :test (format nil "~A::SYMDESIG-PROBE-TEST"
                                                    probe-package))))
               (ok (not (string= "load-error" (gethash "framework" result)))
                   "a keyword designator must resolve, not fail to load")
               (ok (plusp (gethash "passed" result))
                   "and the addressed test must actually run")))
        (ignore-errors (asdf:clear-system system-name))
        (ignore-errors
          (let ((probe (find-package probe-package)))
            (when probe (delete-package probe))))
        (ignore-errors (uiop:delete-directory-tree tmp-dir :validate t))))))

(deftest run-tests-load-lock-wrapper-covers-load-phase-only
  (testing "*load-lock-wrapper* wraps the force-reload but not the framework run"
    ;; A throwaway system observes *load-lock-active-p* twice: once from a
    ;; top-level form (the ASDF load phase) and once from a deftest body (the
    ;; framework phase).  Holding a worker-global lock across the second one is
    ;; what deadlocked run-tests on tests/worker-init-hook-test.
    (let* ((tmp-dir
             (uiop:ensure-directory-pathname
              (uiop:merge-pathnames*
               (format nil "cl-mcp-lock-scope-~A-~A/"
                       (get-universal-time) (random 100000))
               (uiop:temporary-directory))))
           (system-name "lock-scope-probe-sys")
           (probe-package "LOCK-SCOPE-PROBE-SYS")
           (self "CL-MCP/TESTS/TEST-RUNNER-TEST")
           (asd-path (uiop:merge-pathnames* "lock-scope-probe-sys.asd" tmp-dir))
           (src-path (uiop:merge-pathnames* "lock-scope-probe-body.lisp" tmp-dir))
           (wrapper-calls 0))
      (setf *load-lock-active-p* nil
            *lock-state-at-load* :not-loaded
            *lock-state-at-run* :not-run)
      (unwind-protect
           (progn
             (ensure-directories-exist tmp-dir)
             (with-open-file (s asd-path :direction :output :if-exists :supersede)
               (format s "(asdf:defsystem ~S~%  :depends-on (:rove)~%"
                       system-name)
               (format s "  :components ((:file \"lock-scope-probe-body\")))~%"))
             (with-open-file (s src-path :direction :output :if-exists :supersede)
               (format s "(defpackage #:~A (:use #:cl #:rove))~%" probe-package)
               (format s "(in-package #:~A)~%" probe-package)
               (format s "(setf ~A::*lock-state-at-load* ~A::*load-lock-active-p*)~%"
                       self self)
               (format s "(deftest lock-scope-probe-test~%")
               (format s "  (setf ~A::*lock-state-at-run* ~A::*load-lock-active-p*)~%"
                       self self)
               (format s "  (ok t))~%"))
             (asdf:load-asd asd-path)
             (let ((result
                     (let ((cl-mcp/src/test-runner/reload::*load-lock-wrapper*
                             (lambda (thunk)
                               (incf wrapper-calls)
                               (setf *load-lock-active-p* t)
                               (unwind-protect (funcall thunk)
                                 (setf *load-lock-active-p* nil)))))
                       ;; Address the probe test by name.  Whole-system Rove
                       ;; discovery maps a system to its packages through
                       ;; ASDF metadata that a hand-written temp .asd loaded
                       ;; with LOAD-ASD does not carry, so it finds no suite
                       ;; here and the probe body never runs -- which would
                       ;; make *LOCK-STATE-AT-RUN* vacuously unobserved.  The
                       ;; selective path takes the symbol directly, and both
                       ;; paths go through the same load phase, which is what
                       ;; this test is about.
                       (run-tests system-name
                                  :test (format nil "~A::LOCK-SCOPE-PROBE-TEST"
                                                probe-package)))))
               (ok (= 1 wrapper-calls)
                   "the wrapper is applied exactly once, for the load phase")
               (ok (eq t *lock-state-at-load*)
                   "the system force-reload runs inside the wrapper")
               (ok (null *lock-state-at-run*)
                   "the test run happens after the wrapper has returned")
               (ok (plusp (gethash "passed" result))
                   "the probe test really executed")
               (ok (zerop (gethash "failed" result))
                   "the probe suite passes")))
        (setf *load-lock-active-p* nil)
        (ignore-errors (asdf:clear-system system-name))
        (ignore-errors
          (let ((probe (find-package probe-package)))
            (when probe (delete-package probe))))
        (ignore-errors (uiop:delete-directory-tree tmp-dir :validate t))))))

(deftest fiveam-reason-text-collapses-blank-line-runs
  ;; FiveAM builds its failure message by printing each fragment on its own
  ;; line with a blank line between, so "1200 /= 1201" arrives as ten lines.
  ;; The summary text is the only part of the response most clients render,
  ;; and every failure in a run pays that cost.
  (let ((collapse #'cl-mcp/src/test-runner/fiveam::%collapse-blank-lines))
    (testing "a run of blank lines becomes a single line break"
      (ok (equal (format nil "a~%b") (funcall collapse (format nil "a~%~%~%b")))))
    (testing "an ordinary line break is left alone"
      (ok (equal (format nil "a~%b") (funcall collapse (format nil "a~%b")))))
    (testing "leading and trailing blank lines are trimmed"
      (ok (equal "a" (funcall collapse (format nil "~%~%a~%~%")))))
    (testing "text without blank lines is returned unchanged"
      (ok (equal "plain" (funcall collapse "plain"))))
    (testing "a non-string passes through, so callers need no type check"
      (ok (null (funcall collapse nil))))))

(deftest fiveam-failure-detail-carries-the-tests-docstring
  ;; run-tests documents failed_tests[].description and the Rove backend fills
  ;; it in. The FiveAM backend left it empty even though FiveAM keeps the
  ;; test's docstring on the test-case object, so a FiveAM failure arrived
  ;; with no statement of what was being asserted -- and, having no source
  ;; location either, nothing to locate it by but the bare test name.
  ;;
  ;; FiveAM is resolved at run time rather than declared: cl-mcp's own suite
  ;; is a Rove suite, and its FiveAM backend is written for an image where
  ;; FiveAM may be absent.
  (if (null (asdf:find-system "fiveam" nil))
      (rove:skip "FiveAM is not installed; the FiveAM backend cannot run here")
      (let* ((tmp-dir (uiop:ensure-directory-pathname
                       (uiop:merge-pathnames*
                        (format nil "cl-mcp-fiveam-detail-~A-~A/"
                                (get-universal-time) (random 100000))
                        (uiop:temporary-directory))))
             (system "fiveam-detail-probe")
             (asd-path (uiop:merge-pathnames*
                        (format nil "~A.asd" system) tmp-dir)))
        (asdf:load-system "fiveam")
        (unwind-protect
             (progn
               (ensure-directories-exist tmp-dir)
               (with-open-file (s asd-path :direction :output
                                           :if-exists :supersede)
                 (format s "(asdf:defsystem ~S~%  :depends-on (\"fiveam\")~%~
                            ~2@T:components ((:file \"suite\")))~%"
                         system))
               (with-open-file (s (uiop:merge-pathnames* "suite.lisp" tmp-dir)
                                  :direction :output :if-exists :supersede)
                 (format s "(defpackage #:fiveam-detail-probe-suite~%~
                            ~2@T(:use #:cl #:fiveam))~%~
                            (in-package #:fiveam-detail-probe-suite)~%~
                            (def-suite :fiveam-detail-probe)~%~
                            (in-suite :fiveam-detail-probe)~%~
                            (test deliberate-failure~%~
                            ~2@T\"documented on purpose\"~%~
                            ~2@T(let ((probe-local 2))~%~
                            ~4@T(is (= 1 probe-local))))~%"))
               ;; On the central registry rather than only ASDF:LOAD-ASD'd:
               ;; RUN-TESTS force-reloads, and the CLEAR-SYSTEM that precedes
               ;; the reload drops a system ASDF cannot re-find from any
               ;; search path, which surfaces as MISSING-COMPONENT instead of
               ;; the failure this test is about.
               (let ((asdf:*central-registry*
                       (cons tmp-dir asdf:*central-registry*)))
                 (asdf:load-asd asd-path)
                 (let* ((result (run-tests system))
                        (failures (gethash "failed_tests" result))
                        (failure (and (plusp (length failures))
                                      (aref failures 0))))
                   (testing "the run is reported as a FiveAM failure"
                     ;; Quote the reason: when the probe system fails to load,
                     ;; every later assertion fails for that reason rather than
                     ;; for the one under test, and a bare framework mismatch
                     ;; says nothing about why.
                     (ok (equal "fiveam" (gethash "framework" result))
                         (format nil "framework=~A reason=~A"
                                 (gethash "framework" result)
                                 (and failure (gethash "reason" failure))))
                     (ok (= 1 (gethash "failed" result))))
                   (testing "the failure quotes the test's docstring"
                     (ok failure)
                     (ok (equal "documented on purpose"
                                (and failure (gethash "description" failure)))))
                   (testing "the form is printed as the test's own package reads it"
                     ;; It was printed from CL-USER, so the test's own local
                     ;; came out as FIVEAM-DETAIL-PROBE-SUITE::PROBE-LOCAL.
                     (ok (equal "(= 1 PROBE-LOCAL)"
                                (and failure (gethash "form" failure)))))
                   (testing "the reason carries no blank-line runs"
                     (let ((reason (and failure (gethash "reason" failure))))
                       (ok (stringp reason))
                       (ok (null (search (format nil "~%~%") reason))))))))
          (let ((var (uiop:find-symbol* '#:*toplevel-suites* :fiveam)))
            (setf (symbol-value var)
                  (remove :fiveam-detail-probe (symbol-value var))))
          (ignore-errors (asdf:clear-system system))
          (ignore-errors (uiop:delete-directory-tree tmp-dir :validate t))))))

(defun %write-fixture-file (directory name text)
  "Write TEXT to the file NAME under DIRECTORY, replacing it."
  (with-open-file (s (uiop:merge-pathnames* name directory)
                     :direction :output :if-exists :supersede)
    (write-string text s)))

(defun %call-with-fiveam-fixture (system files thunk)
  "Write SYSTEM's .asd -- a FiveAM system of FILES' components, in order -- and
FILES, a list of (NAME . TEXT), to a fresh directory on ASDF's central registry,
then call THUNK with that directory.  Clean up the system, its suites and the
directory afterwards.  NIL when FiveAM is not installed, after a skip."
  (if (null (asdf:find-system "fiveam" nil))
      (rove:skip "FiveAM is not installed; the FiveAM backend cannot run here")
      (let ((dir (uiop:ensure-directory-pathname
                  (uiop:merge-pathnames*
                   (format nil "cl-mcp-~A-~A-~A/" system (get-universal-time)
                           (random 100000))
                   (uiop:temporary-directory)))))
        (asdf:load-system "fiveam")
        (unwind-protect
             (progn
               (ensure-directories-exist dir)
               (%write-fiveam-fixture-asd dir system (mapcar #'car files))
               (dolist (file files)
                 (%write-fixture-file dir (car file) (cdr file)))
               (let ((asdf:*central-registry* (cons dir asdf:*central-registry*)))
                 (asdf:load-asd (uiop:merge-pathnames* (format nil "~A.asd" system) dir))
                 (funcall thunk dir)))
          (let ((var (uiop:find-symbol* '#:*toplevel-suites* :fiveam)))
            (setf (symbol-value var)
                  (remove-if (lambda (suite) (search (string-upcase system) (string suite)))
                             (symbol-value var))))
          (ignore-errors (asdf:clear-system system))
          (ignore-errors (uiop:delete-directory-tree dir :validate t))))))

(deftest rove-tracking-respects-fiveam-file-local-state
  (%call-with-fiveam-fixture
   "clmcp-flv"
   '(("a.lisp" . "(setf fiveam::*suite* nil)")
     ("b.lisp" . "(unless fiveam::*suite* (error \"Suite leaked across files\"))"))
   (lambda (directory)
     (declare (ignore directory))
     (let ((suite (uiop:find-symbol* '#:*suite* :fiveam)))
       (progv (list suite) (list (symbol-value suite))
         (let ((before (symbol-value suite)))
           (ok before)
           (ok (asdf:load-system "clmcp-flv"))
           (ok (eq before (symbol-value suite)))))))))

(defun %write-fiveam-fixture-asd (directory system file-names)
  "Write SYSTEM's .asd under DIRECTORY: FiveAM, then FILE-NAMES' components in
order, each with a :type when its extension is not lisp."
  (%write-fixture-file
   directory (format nil "~A.asd" system)
   (format nil "(asdf:defsystem ~S~%  :depends-on (\"fiveam\")~%  :components (~{~A~^ ~}))~%"
           system
           (mapcar (lambda (file)
                     (let ((type (pathname-type file)))
                       (format nil "(:file ~S~@[ :type ~S~])" (pathname-name file)
                               (and type (string/= type "lisp") type))))
                   file-names))))

(defun %fiveam-fixture-file (package suite tests &optional parent)
  "Return the text of a FiveAM test file: PACKAGE using FiveAM, the suite SUITE
(written as given, `:root' or `sub-suite') nested :in PARENT when that is
given, an IN-SUITE of it, and TESTS, each (NAME FORM)."
  (format nil "(defpackage #:~A (:use #:cl #:fiveam))~%(in-package #:~A)~%~
               (def-suite ~A~@[ :in ~A~])~%(in-suite ~A)~%~{~A~%~}"
          package package suite parent suite
          (mapcar (lambda (test) (format nil "(test ~A (is ~A))" (first test) (second test)))
                  tests)))

(defun %summary-text (result)
  "Return the content text run-tests' response would show for RESULT."
  (gethash "text" (aref (gethash "content" (build-run-tests-response result)) 0)))

(defun %headline (result)
  "Return the first line of RESULT's summary text: its verdict."
  (let ((text (%summary-text result)))
    (subseq text 0 (position #\Newline text))))

(deftest run-tests-recompiles-a-file-edited-in-the-second-of-its-compile
  ;; ASDF compares whole-second timestamps. Exercise same-second edits to
  ;; both the default .lisp source and a component declared with :type "cl".
  (dolist (file '("main.lisp" "main.cl"))
    (testing (format nil "a source named ~A" file)
      (flet ((main (form)
               (%fiveam-fixture-file "fiveam-stale-probe/main" ":fiveam-stale-probe"
                                     (list (list "stays-true" form)))))
        (%call-with-fiveam-fixture
         "fiveam-stale-probe"
         (list (cons file (main "(= 1 1)")))
         (lambda (dir)
           (ok (equal "✓ PASS" (%headline (run-tests "fiveam-stale-probe")))
               "the first run passes")
           (let* ((source (uiop:merge-pathnames* file dir))
                  (fasl (asdf:apply-output-translations (compile-file-pathname source))))
             (%write-fixture-file dir file (main "(= 1 2)"))
             ;; The edit's second is the compile's: give the source the fasl's date.
             (let ((unix (- (file-write-date fasl) (encode-universal-time 0 0 0 1 1 1970 0))))
               (sb-posix:utimes (namestring source) unix unix))
             (ok (= 1 (gethash "failed" (run-tests "fiveam-stale-probe")))
                 "the edited, failing test is what runs"))))))))

(deftest run-tests-recompiles-a-same-second-edit-in-a-package-inferred-project
  ;; The run clears the test system's subsystems from ASDF before reloading,
  ;; so a stale-fasl check that reads only registered components, run after
  ;; that clearing, missed this layout -- the scaffold's -- entirely.
  (if (null (asdf:find-system "fiveam" nil))
      (rove:skip "FiveAM is not installed; the FiveAM backend cannot run here")
      (let ((dir (uiop:ensure-directory-pathname
                  (uiop:merge-pathnames*
                   (format nil "cl-mcp-pi-stale-probe-~A-~A/" (get-universal-time)
                           (random 100000))
                   (uiop:temporary-directory)))))
        (asdf:load-system "fiveam")
        (flet ((test-file (form)
                 (%fiveam-fixture-file "pi-stale-probe/tests/main-test" ":pi-stale-probe"
                                       (list (list "stays-true" form)))))
          (unwind-protect
               (progn
                 (ensure-directories-exist (uiop:merge-pathnames* "tests/" dir))
                 (%write-fixture-file
                  dir "pi-stale-probe.asd"
                  ;; One system per .asd, named after it: run inside an ASDF
                  ;; session -- rove cl-mcp.asd's test-op -- a second system of
                  ;; the file is not defined again after run-tests clears it.
                  (format nil "(asdf:defsystem \"pi-stale-probe\" ~
                                 :class :package-inferred-system ~
                                 :depends-on (\"fiveam\" \"pi-stale-probe/tests/main-test\"))~%"))
                 (%write-fixture-file dir "tests/main-test.lisp" (test-file "(= 1 1)"))
                 (let ((asdf:*central-registry* (cons dir asdf:*central-registry*)))
                   (asdf:load-asd (uiop:merge-pathnames* "pi-stale-probe.asd" dir))
                   (let ((first (run-tests "pi-stale-probe")))
                     ;; Quote the reason: a fixture that fails to load fails
                     ;; every later step for that reason, not the one tested.
                     (ok (equal "✓ PASS" (%headline first))
                         (format nil "the first run passes (~A)"
                                 (let ((failures (gethash "failed_tests" first)))
                                   (and (plusp (length failures))
                                        (gethash "reason" (aref failures 0)))))))
                   (let* ((source (uiop:merge-pathnames* "tests/main-test.lisp" dir))
                          (fasl (asdf:apply-output-translations
                                 (compile-file-pathname source))))
                     (%write-fixture-file dir "tests/main-test.lisp" (test-file "(= 1 2)"))
                     (let ((unix (- (file-write-date fasl)
                                    (encode-universal-time 0 0 0 1 1 1970 0))))
                       (sb-posix:utimes (namestring source) unix unix))
                     (ok (= 1 (gethash "failed" (run-tests "pi-stale-probe")))
                         "the edited, failing test is what runs"))))
            (let ((var (uiop:find-symbol* '#:*toplevel-suites* :fiveam)))
              (setf (symbol-value var) (remove :pi-stale-probe (symbol-value var))))
            (dolist (system '("pi-stale-probe/tests/main-test" "pi-stale-probe"))
              (ignore-errors (asdf:clear-system system)))
            (ignore-errors (uiop:delete-directory-tree dir :validate t)))))))

(deftest run-tests-names-fiveam-suites-outside-the-root-suite
  ;; A suite declared without :in is run by run-tests, which runs every
  ;; top-level suite of the system, but not by a test-op that runs the root
  ;; suite -- the scaffold's runs (fiveam:run! :<name>).  run-tests reported
  ;; them as an ordinary pass, so nothing showed the two runs differed.
  (%call-with-fiveam-fixture
   "fiveam-orphan-probe"
   (list (cons "main.lisp" (%fiveam-fixture-file "fiveam-orphan-probe/main"
                                                 ":fiveam-orphan-probe"
                                                 '(("in-root" "(= 1 1)"))))
         (cons "orphan.lisp" (%fiveam-fixture-file "fiveam-orphan-probe/orphan" "orphan-suite"
                                                   '(("outside-root" "(= 1 1)")))))
   (lambda (dir)
     (declare (ignore dir))
     (let* ((result (run-tests "fiveam-orphan-probe"))
            (outside (gethash "suites_outside_root" result))
            (text (%summary-text result)))
       (ok (= 2 (gethash "passed" result)) "both suites still run")
       (ok (equal '("FIVEAM-ORPHAN-PROBE/ORPHAN::ORPHAN-SUITE") (coerce outside 'list))
           "the suite outside the root is named")
       (ok (search "⚠ PASS" text) "the headline is not a plain pass")
       (ok (search ":in" text) "and the text says how to nest it")
       ;; A suite that says :in the root but loaded before the root's file on
       ;; this worker is outside it too: that advice alone would be wrong.
       (ok (search "already says so" text) "and what to do when it already is")))))

(deftest run-tests-names-fiveam-tests-that-did-not-run
  ;; A file declaring its suite :in the root suite, loaded before the file that
  ;; defines the root on a worker that had loaded both: its suite joins the
  ;; previous root object, the new root replaces it, and its tests are reached
  ;; from no suite.  run-tests ran the rest and reported a pass, the tests just
  ;; gone.
  (%call-with-fiveam-fixture
   "fiveam-lost-probe"
   (list (cons "main.lisp" (%fiveam-fixture-file "fiveam-lost-probe/main" ":fiveam-lost-probe"
                                                 '(("in-root" "(= 1 1)"))))
         (cons "sub.lisp" (%fiveam-fixture-file "fiveam-lost-probe/sub" "sub-suite"
                                                '(("in-sub" "(= 1 1)"))
                                                ":fiveam-lost-probe")))
   (lambda (dir)
     (ok (= 2 (gethash "passed" (run-tests "fiveam-lost-probe"))) "in order, both run")
     (%write-fiveam-fixture-asd dir "fiveam-lost-probe" '("sub.lisp" "main.lisp"))
     (let* ((result (run-tests "fiveam-lost-probe"))
            (lost (coerce (gethash "unreached_tests" result) 'list))
            (text (%summary-text result)))
       (ok (equal '("FIVEAM-LOST-PROBE/SUB::IN-SUB") lost) "the lost test is named")
       (ok (search "⚠ PASS, BUT 1 TEST DID NOT RUN" text) "and the headline says so")
       (ok (search ":import-from" text) "with the way to fix the load order")
       (ok (search ":suite nil" text) "and the other cause, a test in no suite")))))

(deftest run-tests-sends-to-a-fresh-worker-only-for-the-workers-state
  ;; A missing dependency and a DEFCONSTANT given a list fell to "the worker
  ;; process may have a broken package state. Use pool-kill-worker".
  (flet ((reason (condition)
           (gethash "reason" (aref (gethash "failed_tests"
                                            (cl-mcp/src/test-runner-core:make-load-failure-result
                                             "fake-system/tests" condition))
                                   0))))
    (let ((text (reason (make-condition 'cl-mcp/src/test-runner/result::test-system-load-failed
                                        :kind :missing-dependency :detail "no-such-lib"
                                        :format-control "Component \"no-such-lib\" not found"
                                        :format-arguments '()))))
      (ok (search "no-such-lib" text))
      (ok (null (search "pool-kill-worker" text)) text))
    (let ((text (reason (make-condition 'cl-mcp/src/test-runner/result::test-system-load-failed
                                        :kind :defconstant
                                        :format-control "+STATES+ is being redefined"
                                        :format-arguments '()))))
      (ok (search "defparameter" text) text)
      (ok (null (search "pool-kill-worker" text))))))

(deftest run-tests-forgets-a-fiveam-test-deleted-from-its-file
  ;; FiveAM keeps every test it was given.  The reload re-created the suite
  ;; without a deleted test, which stayed registered on the worker, reached by
  ;; nothing: run-tests named it under "Did not run", with load-order advice.
  (%call-with-fiveam-fixture
   "fiveam-ghost-probe"
   (list (cons "main.lisp" (%fiveam-fixture-file "fiveam-ghost-probe/main" ":fiveam-ghost-probe"
                                                 '(("kept" "(= 1 1)") ("deleted" "(= 2 2)")))))
   (lambda (dir)
     (ok (= 2 (gethash "passed" (run-tests "fiveam-ghost-probe"))) "both tests run first")
     (%write-fixture-file dir "main.lisp"
                          (%fiveam-fixture-file "fiveam-ghost-probe/main" ":fiveam-ghost-probe"
                                                '(("kept" "(= 1 1)"))))
     (let ((result (run-tests "fiveam-ghost-probe")))
       (ok (= 1 (gethash "passed" result)) "only the test still in the file runs")
       (ok (null (gethash "unreached_tests" result))
           (format nil "the deleted test is not reported (~S)"
                   (gethash "unreached_tests" result)))
       (ok (equal "✓ PASS" (%headline result)) "a plain pass")))))

(deftest run-tests-forgets-a-suite-it-called-outside-once-it-is-nested
  ;; FiveAM never removes a name from *toplevel-suites*: a suite first defined
  ;; without :in stayed listed there after the file nested it, and run-tests
  ;; kept calling it outside the root suite, advice the file already followed --
  ;; and ran it twice, under its own name and under the root.
  (flet ((sub-file (parent &optional (check "(= 1 1)"))
           (%fiveam-fixture-file "fiveam-nest-probe/sub" "sub-suite"
                                 `(("sub-check" ,check)) parent)))
    (%call-with-fiveam-fixture
     "fiveam-nest-probe"
     (list (cons "main.lisp" (%fiveam-fixture-file "fiveam-nest-probe/main"
                                                   ":fiveam-nest-probe"
                                                   '(("main-check" "(= 1 1)"))))
           (cons "sub.lisp" (sub-file nil)))
     (lambda (dir)
       (ok (gethash "suites_outside_root" (run-tests "fiveam-nest-probe"))
           "a suite without :in is outside the root suite")
       (%write-fixture-file dir "sub.lisp" (sub-file ":fiveam-nest-probe"))
       (let ((result (run-tests "fiveam-nest-probe")))
         (ok (null (gethash "suites_outside_root" result))
             (format nil "nested now, it is not called outside: ~S"
                     (gethash "suites_outside_root" result)))
         (ok (equal "✓ PASS" (%headline result)) "a plain pass")
         (ok (eql 2 (gethash "passed" result))))
       (%write-fixture-file dir "sub.lisp" (sub-file ":fiveam-nest-probe" "(= 1 2)"))
       (let ((result (run-tests "fiveam-nest-probe")))
         (ok (eql 1 (length (gethash "failed_tests" result)))
             (format nil "the nested suite runs once: ~D failure entries"
                     (length (gethash "failed_tests" result)))))))))

(deftest run-tests-forgets-a-fiveam-test-a-repl-eval-compile-left
  ;; repl-eval compiles under a compilation unit whose source namestring is
  ;; "repl-eval", so a test loaded that way names "repl-eval" as its file and
  ;; the purge, which matches files, never forgot it once deleted.
  (%call-with-fiveam-fixture
   "fiveam-repl-probe"
   (list (cons "main.lisp" (%fiveam-fixture-file "fiveam-repl-probe/main" ":fiveam-repl-probe"
                                                 '(("kept" "(= 1 1)") ("deleted" "(= 2 2)")))))
   (lambda (dir)
     (let ((source (uiop:merge-pathnames* "main.lisp" dir)))
       (with-compilation-unit (:override t :source-namestring "repl-eval")
         (load (compile-file source :output-file (uiop:merge-pathnames* "repl.fasl" dir)
                                    :verbose nil :print nil))))
     (%write-fixture-file dir "main.lisp"
                          (%fiveam-fixture-file "fiveam-repl-probe/main" ":fiveam-repl-probe"
                                                '(("kept" "(= 1 1)"))))
     (let ((result (run-tests "fiveam-repl-probe")))
       (ok (= 1 (gethash "passed" result)) "the test still in the file runs")
       (ok (null (gethash "unreached_tests" result))
           (format nil "the deleted test is not reported (~S)"
                   (gethash "unreached_tests" result)))))))

(deftest run-tests-keeps-a-fiveam-test-of-another-file-in-the-package
  ;; Any relative source name was taken for repl-eval's, so a test of a file
  ;; loaded apart from the system -- named "external.lisp" -- went with the
  ;; package: its failure vanished and the run read as a pass.
  (%call-with-fiveam-fixture
   "fiveam-extern-probe"
   (list (cons "main.lisp" (%fiveam-fixture-file "fiveam-extern-probe/main"
                                                 ":fiveam-extern-probe"
                                                 '(("main-passes" "(= 1 1)")))))
   (lambda (dir)
     (run-tests "fiveam-extern-probe")
     (let ((external (uiop:merge-pathnames* "external.lisp" dir)))
       (%write-fixture-file
        dir "external.lisp"
        "(in-package #:fiveam-extern-probe/main)
(in-suite :fiveam-extern-probe)
(test external-fails (is (= 1 2)))
")
       (with-compilation-unit (:override t :source-namestring "external.lisp")
         (load (compile-file external :output-file (uiop:merge-pathnames* "ext.fasl" dir)
                                      :verbose nil :print nil))))
     (let ((result (run-tests "fiveam-extern-probe")))
       ;; Kept, it is counted or -- its suite made again by the reload, as
       ;; FiveAM does -- named as not run; either way never a plain pass.
       (ok (or (eql 1 (gethash "failed" result))
               (find "FIVEAM-EXTERN-PROBE/MAIN::EXTERNAL-FAILS"
                     (gethash "unreached_tests" result) :test #'equal))
           (format nil "the other file's failing test is kept: ~S failed, ~S unreached"
                   (gethash "failed" result) (gethash "unreached_tests" result)))
       (ok (not (equal "✓ PASS" (%headline result))) (%headline result))))))

(deftest run-tests-keeps-a-repl-eval-test-of-a-dependency-sharing-the-package
  ;; A test compiled under repl-eval names no file, so it was dropped whenever a
  ;; reloaded file defined its package -- a dependency's too, which the reload
  ;; does not make again: its failing test vanished and the run read as a pass.
  ;; The dependency's DEFPACKAGE may be wrapped in an EVAL-WHEN, too.
  (if (null (asdf:find-system "fiveam" nil))
      (rove:skip "FiveAM is not installed")
      (dolist (wrap '(nil t))
        (testing (format nil "the dependency's defpackage ~:[bare~;in an eval-when~]" wrap)
          (let ((dir (uiop:ensure-directory-pathname
                      (uiop:merge-pathnames*
                       (format nil "cl-mcp-fiveam-share-~A/" (random 1000000))
                       (uiop:temporary-directory))))
                (defpackage-text
                  "(defpackage #:fiveam-share-probe/tests (:use #:cl #:fiveam))")
                (in-package-text "
(in-package #:fiveam-share-probe/tests)
"))
            (asdf:load-system "fiveam")
            (unwind-protect
                 (progn
                   (ensure-directories-exist dir)
                   (%write-fixture-file
                    dir "fiveam-share-probe-dep.asd"
                    "(asdf:defsystem \"fiveam-share-probe-dep\" :depends-on (\"fiveam\")
  :components ((:file \"dep\")))")
                   (%write-fixture-file
                    dir "dep.lisp"
                    (concatenate 'string
                                 (if wrap
                                     (format nil "(eval-when (:compile-toplevel :load-toplevel ~
                                                  :execute)~%  ~A)" defpackage-text)
                                     defpackage-text)
                                 in-package-text
                                 "(def-suite :fiveam-share-probe)
(in-suite :fiveam-share-probe)
(test dep-fails (is (= 1 2)))
"))
                   (%write-fixture-file
                    dir "fiveam-share-probe.asd"
                    "(asdf:defsystem \"fiveam-share-probe\"
  :depends-on (\"fiveam\" \"fiveam-share-probe-dep\")
  :components ((:file \"main\")))")
                   (%write-fixture-file
                    dir "main.lisp"
                    (concatenate 'string defpackage-text in-package-text
                                 "(in-suite :fiveam-share-probe)
(test main-passes (is (= 1 1)))
"))
                   (let ((asdf:*central-registry* (cons dir asdf:*central-registry*)))
                     ;; FASLs written in the second of their sources are deleted
                     ;; by run-tests, which would reload the dependency too.
                     (sleep 1.5)
                     ;; Through repl-eval, as an agent would: its compilation
                     ;; unit names every function's source "repl-eval".
                     (cl-mcp/src/repl-core:repl-eval
                      "(asdf:load-system \"fiveam-share-probe\")")
                     (let ((result (run-tests "fiveam-share-probe")))
                       (ok (eql 1 (gethash "passed" result)))
                       (ok (eql 1 (gethash "failed" result))
                           (format nil "the dependency's failing test still counts: ~S failed"
                                   (gethash "failed" result))))))
              (let ((var (uiop:find-symbol* '#:*toplevel-suites* :fiveam)))
                (setf (symbol-value var) (remove :fiveam-share-probe (symbol-value var))))
              (dolist (name '("fiveam-share-probe" "fiveam-share-probe-dep"))
                (ignore-errors (asdf:clear-system name)))
              (ignore-errors (delete-package "FIVEAM-SHARE-PROBE/TESTS"))
              (ignore-errors (uiop:delete-directory-tree dir :validate t))))))))

(defun %call-with-inferred-test-fixture (primary framework file-text thunk)
  "Write a package-inferred PRIMARY to a fresh directory on ASDF's central
registry: it depends on FRAMEWORK and on the inferred PRIMARY/tests/a, whose
file holds FILE-TEXT.  Call THUNK with the directory, then forget the systems --
in ASDF and as left by a root change --, their packages and the directory."
  (let ((dir (uiop:ensure-directory-pathname
              (uiop:merge-pathnames*
               (format nil "cl-mcp-~A-~A-~A/" primary (get-universal-time)
                       (random 100000))
               (uiop:temporary-directory))))
        (sub (format nil "~A/tests/a" primary)))
    (unwind-protect
         (progn
           (ensure-directories-exist (uiop:merge-pathnames* "tests/" dir))
           ;; One system per .asd, named after it: inside an ASDF session --
           ;; rove cl-mcp.asd's test-op -- a second system of the file is not
           ;; defined again after run-tests clears it.
           (%write-fixture-file
            dir (format nil "~A.asd" primary)
            (format nil "(asdf:defsystem ~S :class :package-inferred-system~%  ~
                         :depends-on (~S ~S))~%"
                    primary framework sub))
           (%write-fixture-file dir "tests/a.lisp" file-text)
           (let ((asdf:*central-registry* (cons dir asdf:*central-registry*)))
             (asdf:load-asd (uiop:merge-pathnames* (format nil "~A.asd" primary) dir))
             (funcall thunk dir)))
      (let ((var (uiop:find-symbol* '#:*toplevel-suites* :fiveam nil)))
        (when (and var (boundp var))
          (setf (symbol-value var)
                (remove-if (lambda (suite) (search (string-upcase primary) (string suite)))
                           (symbol-value var)))))
      (dolist (name (list sub primary))
        (ignore-errors (asdf:clear-system name))
        (remhash name cl-mcp/src/project-root::*systems-left-by-root-change*))
      (let ((package (find-package (string-upcase sub)))
            (suites (uiop:find-symbol* '#:*package-suites* :rove/core/suite/package nil)))
        (when package
          (when (and suites (boundp suites))
            (remhash package (symbol-value suites)))
          (ignore-errors (delete-package package))))
      (ignore-errors (uiop:delete-directory-tree dir :validate t)))))

(deftest run-tests-preserves-print-case-in-rove-tests
  (%call-with-inferred-test-fixture
   "clmcp-print-case" "rove"
   "(defpackage #:clmcp-print-case/tests/a (:use #:cl #:rove))
(in-package #:clmcp-print-case/tests/a)
(defparameter *load-print-case* *print-case*)
(deftest observes-print-case
  (testing \"the test system and test body receive the caller's printer settings\"
    (ok (eq *load-print-case* :downcase))
    (ok (eq *print-case* :downcase))))
"
   (lambda (dir)
     (declare (ignore dir))
     (dolist (target '(nil "clmcp-print-case/tests/a::observes-print-case"))
       (testing (if target "selected test" "whole test system")
         (let ((*print-case* :downcase))
           (let ((result (run-tests "clmcp-print-case/tests/a" :test target)))
             (ok (= 1 (gethash "passed" result)))
             (ok (zerop (gethash "failed" result)))
             (ok (eq *print-case* :downcase)))))))))

(deftest run-tests-preflights-rove-selection
  (%call-with-inferred-test-fixture
   "clmcp-selection" "rove"
   "(defpackage #:clmcp-selection/tests/a (:use #:cl #:rove))
(in-package #:clmcp-selection/tests/a)
(defvar *runs* 0)
(deftest known (incf *runs*) (ok t))
"
   (lambda (dir)
     (declare (ignore dir))
     (let* ((system "clmcp-selection/tests/a")
            (known "clmcp-selection/tests/a::known")
            (unknown "clmcp-selection/tests/a::absent")
            (control (run-tests system :test known))
            (package (find-package (string-upcase system)))
            (runs (find-symbol "*RUNS*" package)))
       (ok (= 1 (gethash "passed" control)))
       (ok (= 1 (symbol-value runs)))
       (dolist (result (list (run-tests system :test unknown)
                             (run-tests system :tests (vector known unknown))
                             ;; A symbol in the package need not name a test.
                             (run-tests system :test "clmcp-selection/tests/a::*runs*")))
         (ok (equal "✗ UNRESOLVED" (%headline result)))
         (ok (equal "unresolved" (gethash "framework" result)))
         (ok (zerop (gethash "passed" result)))
         (ok (= 1 (gethash "failed" result)))
         (let ((failures (gethash "failed_tests" result)))
           (ok (= 1 (length failures)))
           (ok (equal "TEST-RESOLUTION" (gethash "test_name" (aref failures 0)))))
         (let ((reason (%first-failure-reason result)))
           (ok (search "reloaded" reason :test #'char-equal))
           (ok (search "KNOWN" reason :test #'char-equal))))
       (ok (= 1 (symbol-value runs)) "no test from the mixed selection ran")
       (ok (null (find-symbol "ABSENT" package)))))))

(deftest run-tests-reports-a-circular-value-of-a-failing-assertion
  ;; The run ends with the failure reported, instead of printing the value
  ;; until the run's deadline.
  (%call-with-inferred-test-fixture
   "clmcp-circular" "rove"
   "(defpackage #:clmcp-circular/tests/a (:use #:cl #:rove))
(in-package #:clmcp-circular/tests/a)
(defun circular () (let ((list (list 1 2 3))) (setf (cdr (last list)) list) list))
(deftest circular-value (ok (eq (circular) :nope)))
"
   (lambda (dir)
     (declare (ignore dir))
     (let ((result (%within-seconds
                    30 (lambda ()
                         (let ((*print-circle* nil) (*print-length* nil))
                           (run-tests "clmcp-circular/tests/a"))))))
       (ok (hash-table-p result) "the run ends")
       (when (hash-table-p result)
         (ok (= 1 (gethash "failed" result)) "with the failure counted")
         (let ((failure (aref (gethash "failed_tests" result) 0)))
           (ok (find "#1=(1 2 3 . #1#)" (gethash "values" failure) :test #'equal)
               "and its circular value printed as one")))))))

(deftest run-tests-reports-values-rove-could-not-print
  ;; Rove's own summary, which run-tests throws away, printed every failing
  ;; value (#418): one nested past what a thread's stack can print ended the
  ;; run without a report, and a second such run ended the worker; one whose
  ;; PRINT-OBJECT signalled turned the whole run into one "Test runner crashed",
  ;; the passing test counted failed.
  (%call-with-inferred-test-fixture
   "clmcp-unprintable" "rove"
   "(defpackage #:clmcp-unprintable/tests/a (:use #:cl #:rove))
(in-package #:clmcp-unprintable/tests/a)
(defclass widget () ((name :initarg :name)))
(defmethod print-object ((widget widget) stream)
  (print-unreadable-object (widget stream :type t)
    (princ (slot-value widget 'name) stream)))
(defun nested (levels)
  (let ((value :bottom)) (dotimes (i levels value) (setf value (list value)))))
(deftest passes (ok (= 1 1)))
(deftest fails-plainly (ok (= 1 2)))
(deftest fails-with-an-unprintable-value (ok (eq (make-instance 'widget) :widget)))
(deftest fails-with-a-deeply-nested-value (ok (equal (nested 3000) :flat)))
"
   (lambda (dir)
     (declare (ignore dir))
     (flet ((values-of (result)
              (loop for failure across (gethash "failed_tests" result)
                    append (coerce (gethash "values" failure) 'list))))
       (let ((result (%within-seconds
                      60 (lambda () (run-tests "clmcp-unprintable/tests/a")))))
         (ok (hash-table-p result) (format nil "the whole run reports: ~A" result))
         (when (hash-table-p result)
           (ok (eql 1 (gethash "passed" result)) "the passing test counts as passed")
           (ok (eql 3 (gethash "failed" result)) "each failing test as failed")
           (ok (find-if (lambda (value) (search "nested deeper than 500 levels" value))
                        (values-of result))
               "the deep value is printed to the level and cut")
           (ok (find-if (lambda (value) (search "UNBOUND-SLOT signalled" value))
                        (values-of result))
               "the value that does not print says why")))
       (let ((result (%within-seconds
                      60 (lambda ()
                           (run-tests "clmcp-unprintable/tests/a"
                                      :tests (list "clmcp-unprintable/tests/a::passes"
                                                   (concatenate
                                                    'string "clmcp-unprintable/tests/a::"
                                                    "fails-with-an-unprintable-value")))))))
         (ok (hash-table-p result) (format nil "a selection reports: ~A" result))
         (when (hash-table-p result)
           (ok (and (eql 1 (gethash "passed" result)) (eql 1 (gethash "failed" result)))
               "a selection counts the passing test as passed")))))))

(deftest run-tests-names-the-frame-of-a-function-cl-user-has-a-namesake-of
  ;; Rove prints a frame as the suite's package reads it. Read back in CL-USER,
  ;; which uses SB-EXT and its like, RESET was SBCL's own and passed over.
  (%call-with-inferred-test-fixture
   "clmcp-namesake" "rove"
   "(defpackage #:clmcp-namesake/tests/a (:use #:cl #:rove)
  (:shadowing-import-from #:clmcp-namesake/tests/app
                          #:reset #:exit #:delete #:deep-argument))
(in-package #:clmcp-namesake/tests/a)
(defun nested (levels)
  (let ((value (list :bottom))) (dotimes (i levels value) (setf value (list value)))))
(deftest in-reset (reset 1))
(deftest in-exit (exit 1))
(deftest in-delete (delete 1))
(deftest below-a-deep-argument (deep-argument (nested 30000)))
"
   (lambda (dir)
     (%write-fixture-file
      dir "tests/app.lisp"
      "(defpackage #:clmcp-namesake/tests/app (:use #:cl) (:shadow #:delete)
  (:export #:reset #:exit #:delete #:deep-argument))
(in-package #:clmcp-namesake/tests/app)
(declaim (optimize (debug 2)))
(defun reset (x)
  \"Signal an error naming X, in a namesake of SB-PROFILE:RESET.\"
  (list (error \"reset ~A\" x)))
(defun exit (x)
  \"Signal an error naming X, in a namesake of SB-EXT:EXIT.\"
  (list (error \"exit ~A\" x)))
(defun delete (x)
  \"Signal an error naming X, in a namesake of CL:DELETE.\"
  (list (error \"delete ~A\" x)))
(defun deep-argument (x)
  \"Signal an error while the list X is an argument on the stack.\"
  (list (error \"deep ~A\" (length x)) x))
(declaim (optimize (debug 1)))
")
     (unwind-protect
          (let* ((result (%within-seconds
                          60 (lambda () (run-tests "clmcp-namesake/tests/a"))))
                 (failures (and (hash-table-p result)
                                (coerce (gethash "failed_tests" result) 'list))))
            (ok (hash-table-p result) (format nil "the run reports: ~A" result))
            (loop for (test name) in '(("IN-RESET" "RESET") ("IN-EXIT" "EXIT")
                                       ("IN-DELETE" "DELETE")
                                       ("BELOW-A-DEEP-ARGUMENT" "DEEP-ARGUMENT"))
                  for failure = (find test failures
                                      :test #'equal
                                      :key (lambda (f) (gethash "test_name" f)))
                  for frame = (and failure (gethash "error_frame" failure))
                  do (ok (and frame (eql 0 (search name frame)))
                         (format nil "~A was signalled in ~A" test frame))))
       (ignore-errors (asdf:clear-system "clmcp-namesake/tests/app"))
       (ignore-errors (delete-package '#:clmcp-namesake/tests/a))
       (ignore-errors (delete-package '#:clmcp-namesake/tests/app))))))

(deftest run-tests-leaves-the-text-rove-makes-of-an-ordinary-value
  ;; A project testing its own Rove reporter reads these; only a value that
  ;; cannot be printed whole gets other text. A Rove without them passes.
  (%call-with-inferred-test-fixture
   "clmcp-rove-text" "rove"
   "(defpackage #:clmcp-rove-text/tests/a (:use #:cl #:rove))
(in-package #:clmcp-rove-text/tests/a)
(defun text (name package &rest arguments)
  (let ((function (uiop:find-symbol* name package nil)))
    (and function (apply function arguments))))
(deftest reads-roves-text
  (let ((capture (text '#:capture-value '#:rove/core/stats 'text))
        (diff (text '#:maybe-value-diff '#:rove/core/diff '(equal x y) '(\"aa\" \"bb\"))))
    (ok (or (null capture) (string= \"CLMCP-ROVE-TEXT/TESTS/A::TEXT\" capture)))
    (ok (or (null (find-package '#:rove/core/diff)) (search \"left:\" diff)))))
"
   (lambda (dir)
     (declare (ignore dir))
     (let ((result (run-tests "clmcp-rove-text/tests/a")))
       (ok (eql 1 (gethash "passed" result)))
       (ok (eql 0 (gethash "failed" result)))))))

(deftest run-tests-names-the-frame-whatever-package-is-current
  ;; Rove prints a frame in the package current where the error was signalled.
  ;; A test that binds it had SBCL's RUN-PROGRAM named as its own function, and
  ;; a test named by a keyword tells nothing of the package its suite is in: its
  ;; RESET was read in the caller's, a worker's CL-USER, as SBCL's own.  (That test
  ;; binds the suite's package as Rove does, but not for a run inside another.)
  (%call-with-inferred-test-fixture
   "clmcp-frame-package" "rove"
   "(defpackage #:clmcp-frame-package/tests/a (:use #:cl #:rove) (:shadow #:reset))
(in-package #:clmcp-frame-package/tests/a)
(declaim (optimize (debug 2)))
(defun runs-a-program () (list (sb-ext:run-program \"/nonexistent/program\" nil)))
(defun reset (x) (list (error \"reset ~A\" x)))
(defun |mixedFn| (x) (list (error \"mixed ~A\" x)))
(deftest binds-the-readtable
  (let ((*readtable* (copy-readtable nil)))
    (setf (readtable-case *readtable*) :invert)
    (|mixedFn| 1)))
(deftest binds-the-package
  (let ((*package* (find-package '#:cl-user))) (runs-a-program)))
(deftest :clmcp-keyword-test
  (let ((*package* (find-package '#:clmcp-frame-package/tests/a))) (reset 1)))
(declaim (optimize (debug 1)))
"
   (lambda (dir)
     (declare (ignore dir))
     (flet ((frame-of (&rest selection)
              (let ((result (let ((*package* (find-package '#:cl-user)))
                              (apply #'run-tests "clmcp-frame-package/tests/a" selection))))
                (loop for failure across (gethash "failed_tests" result)
                      when (gethash "error_frame" failure) return it))))
       (let ((frame (frame-of
                     :test "clmcp-frame-package/tests/a::binds-the-package")))
         (ok (eql 0 (search "RUNS-A-PROGRAM" frame)) (format nil "in ~A" frame)))
       (let ((frame (frame-of
                     :test "clmcp-frame-package/tests/a::binds-the-readtable")))
         (ok (eql 0 (search "|mixedFn|" frame)) (format nil "in ~A" frame)))
       (let ((frame (frame-of :test ":clmcp-keyword-test")))
         (ok (search "CLMCP-FRAME-PACKAGE/TESTS/A::RESET" frame) (format nil "in ~A" frame)))))))

(deftest run-tests-reports-an-error-whose-frames-cannot-be-printed
  ;; An argument whose PRINT-OBJECT prints the next one with FORMAT ~S adds no
  ;; level, so no *PRINT-LEVEL* bounds it while Rove prints the frames.  Run as the
  ;; worker runs it: on a plain thread, SBCL would keep the exhausted stack for a
  ;; later thread of this suite to die on.
  (%call-with-inferred-test-fixture
   "clmcp-frame-chain" "rove"
   "(defpackage #:clmcp-frame-chain/tests/a (:use #:cl #:rove))
(in-package #:clmcp-frame-chain/tests/a)
(declaim (optimize (debug 2)))
(defclass link () ((next :initarg :next :initform nil :reader next)))
(defmethod print-object ((link link) stream) (format stream \"<~S>\" (next link)))
(defun chain (length)
  (let ((link nil)) (dotimes (i length link) (setf link (make-instance 'link :next link)))))
(defun handle (link) (list (error \"cannot handle a ~A\" (type-of link)) link))
(deftest passes (ok (= 1 1)))
(deftest signals-below-a-chain (handle (chain 100000)))
(declaim (optimize (debug 1)))
"
   (lambda (dir)
     (declare (ignore dir))
     (let ((result (cl-mcp/src/test-runner-core:call-with-test-run-deadline
                    (lambda () (run-tests "clmcp-frame-chain/tests/a")) 60)))
       (ok (hash-table-p result) (format nil "the run reports: ~A" result))
       (when (hash-table-p result)
         (ok (eql 1 (gethash "passed" result)))
         (ok (eql 1 (gethash "failed" result)))
         (ok (search "cannot handle a"
                     (gethash "reason" (aref (gethash "failed_tests" result) 0)))))))))

(deftest run-tests-bounds-an-assertion-on-a-thread-the-test-starts
  ;; Rove records such an assertion since 2026-12, printing its values on that
  ;; thread; before, it recorded none, and there is nothing to report.
  (%call-with-inferred-test-fixture
   "clmcp-thread-values" "rove"
   "(defpackage #:clmcp-thread-values/tests/a (:use #:cl #:rove))
(in-package #:clmcp-thread-values/tests/a)
(defclass widget () ((name :initarg :name)))
(defmethod print-object ((widget widget) stream)
  (print-unreadable-object (widget stream :type t)
    (princ (slot-value widget 'name) stream)))
(defun nested (levels)
  (let ((value :bottom)) (dotimes (i levels value) (setf value (list value)))))
(defmacro on-a-thread (&body body)
  `(sb-thread:join-thread (sb-thread:make-thread (lambda () ,@body)) :default nil))
(deftest passes (ok (= 1 1)))
(deftest unprintable (on-a-thread (ok (equal (make-instance 'widget) :widget))))
(deftest deep (on-a-thread (on-a-thread (ok (equal (nested 100000) :flat)))))
"
   (lambda (dir)
     (declare (ignore dir))
     (let ((result (%within-seconds
                    60 (lambda () (run-tests "clmcp-thread-values/tests/a")))))
       (ok (hash-table-p result) (format nil "the run reports: ~A" result))
       (when (and (hash-table-p result)
                  (uiop:find-symbol* '#:capture-value '#:rove/core/stats nil))
         (ok (eql 1 (gethash "passed" result)))
         (ok (eql 2 (gethash "failed" result)))
         (loop for (test text) in '(("UNPRINTABLE" "UNBOUND-SLOT signalled")
                                    ("DEEP" "nested deeper than 500 levels"))
               for failure = (find test (gethash "failed_tests" result)
                                   :test #'equal
                                   :key (lambda (f) (gethash "test_name" f)))
               do (ok (and failure
                           (some (lambda (value) (search text value))
                                 (gethash "values" failure)))
                      (format nil "~A keeps its comparison and values" test))))))))

(deftest a-run-diffs-deep-values-while-printing-readably
  ;; bordeaux-threads' second API binds *PRINT-READABLY* to T on each thread it
  ;; makes.  *PRINT-LEVEL* counts for nothing then, and Rove's diff of two deep
  ;; values exhausted the stack; the second such thread ended the process.
  (let ((diff (uiop:find-symbol* '#:maybe-value-diff '#:rove/core/diff nil))
        (deep (let ((value :bottom))
                (dotimes (i 100000 value) (setf value (list value))))))
    (if (null diff)
        (rove:skip "this Rove makes no diff")
        (let ((text (cl-mcp/src/test-runner/rove::%call-with-bounded-rove-captures
                     (lambda ()
                       (let ((*print-readably* t))
                         (funcall diff '(equal a b) (list deep :flat)))))))
          (ok (stringp text) "a diff is made, so the stack was not exhausted")))))

(deftest rove-file-keys-move-from-the-worker-cache-to-the-source
  ;; Rove keys a test file's package by the FASL that was loading, turned back
  ;; into a source path only under ASDF:*USER-CACHE*; a worker's own cache left
  ;; the key inside it, and a classic system then ran no test.
  (let* ((cache #p"/var/clmcp-cache/1-ABC/")
         (cl-mcp/src/worker/fasl-cache:*worker-fasl-cache* cache)
         (rove/core/suite/file::*file-package* (make-hash-table :test 'equal))
         (table rove/core/suite/file::*file-package*)
         (package (find-package '#:cl-mcp/tests/test-runner-test)))
    (setf (gethash "/var/clmcp-cache/1-ABC/home/u/proj/tests/a.lisp" table) package
          (gethash "/home/u/other/b.lisp" table) package)
    (ok (= 1 (cl-mcp/src/test-runner/rove::%rove-key-files-by-source))
        "the one key inside the worker's cache moves")
    (ok (eq package (gethash "/home/u/proj/tests/a.lisp" table))
        "to the source path the cache mirrors")
    (ok (null (gethash "/var/clmcp-cache/1-ABC/home/u/proj/tests/a.lisp" table))
        "leaving no key in the cache")
    (ok (eq package (gethash "/home/u/other/b.lisp" table))
        "a key outside the cache is left alone")
    (let ((other (find-package '#:cl-user)))
      (setf (gethash "/var/clmcp-cache/1-ABC/home/u/proj/tests/a.lisp" table) other
            (gethash "/var/clmcp-cache/1-ABCD/home/u/proj/tests/c.lisp" table) other)
      (ok (= 1 (cl-mcp/src/test-runner/rove::%rove-key-files-by-source))
          "a sibling cache whose name begins the same is not this worker's")
      (ok (eq other (gethash "/home/u/proj/tests/a.lisp" table))
          "and a newer entry replaces the source key's older one"))
    (let ((cl-mcp/src/worker/fasl-cache:*worker-fasl-cache* nil))
      (setf (gethash "/var/clmcp-cache/1-ABC/x.lisp" table) package)
      (ok (zerop (cl-mcp/src/test-runner/rove::%rove-key-files-by-source))
          "outside a worker nothing moves"))))

(deftest run-tests-runs-a-classic-rove-system-compiled-into-the-worker-cache
  ;; End to end: a classic (not package-inferred) Rove system whose files a
  ;; worker compiles into its own cache runs its tests.
  (let* ((dir (uiop:ensure-directory-pathname
               (uiop:merge-pathnames* (format nil "cl-mcp-classic-~A-~A/" (get-universal-time)
                                              (random 100000))
                                      (uiop:temporary-directory))))
         (base (uiop:merge-pathnames* "cache-base/" dir))
         (root (uiop:merge-pathnames* "root/" dir))
         (saved (asdf/output-translations:output-translations)))
    (unwind-protect
         (let ((cl-mcp/src/worker/fasl-cache:*worker-fasl-cache* nil)
               (cl-mcp/src/worker/fasl-cache:*worker-cache-lock-fd* nil)
               (cl-mcp/src/worker/fasl-cache:*isolated-roots* '()))
           (ensure-directories-exist root)
           (%write-fixture-file root "clmcp-classic.asd"
                                "(asdf:defsystem \"clmcp-classic\"
  :depends-on (\"rove\") :components ((:file \"tests\")))
")
           (%write-fixture-file root "tests.lisp"
                                "(defpackage #:clmcp-classic-tests (:use #:cl #:rove))
(in-package #:clmcp-classic-tests)
(deftest passes (ok (= 1 1)))
(deftest fails (ok (= 1 2)))
")
           (unwind-protect
                (let ((own (cl-mcp/src/worker/fasl-cache:prepare-worker-fasl-cache base)))
                  (cl-mcp/src/worker/fasl-cache:isolate-project-fasls root)
                  (let ((asdf:*central-registry* (cons root asdf:*central-registry*))
                        (asdf/session:*asdf-session* nil))
                    (asdf:load-asd (uiop:merge-pathnames* "clmcp-classic.asd" root))
                    (ok (uiop:subpathp (asdf:apply-output-translations
                                        (uiop:merge-pathnames* "tests.fasl" (truename root)))
                                       own)
                        "the fixture compiles into the worker's own cache")
                    ;; Keyed as it loads, so (rove:run …) in repl-eval or a
                    ;; test-op finds it as well as run-tests.
                    (asdf:load-system "clmcp-classic")
                    (ok (eq (find-package '#:clmcp-classic-tests)
                            (rove/core/suite/file:file-package
                             (uiop:merge-pathnames* "tests.lisp" (truename root)) nil))
                        "a plain ASDF load leaves the file keyed by its source")
                    (let ((result (run-tests "clmcp-classic")))
                      (ok (equal '(1 1) (list (gethash "passed" result) (gethash "failed" result)))
                          (format nil "both tests ran: ~A passed, ~A failed"
                                  (gethash "passed" result) (gethash "failed" result))))))
             (when cl-mcp/src/worker/fasl-cache:*worker-cache-lock-fd*
               (sb-posix:close cl-mcp/src/worker/fasl-cache:*worker-cache-lock-fd*))))
      (setf (asdf/output-translations:output-translations) saved)
      (ignore-errors (asdf:clear-system "clmcp-classic"))
      (let ((package (find-package '#:clmcp-classic-tests)))
        (when package
          (remhash package rove/core/suite/package::*package-suites*)
          (ignore-errors (delete-package package))))
      (let ((table rove/core/suite/file::*file-package*))
        (loop for key in (loop for key being the hash-keys of table
                               when (search "cl-mcp-classic-" key) collect key)
              do (remhash key table)))
      (ignore-errors (uiop:delete-directory-tree dir :validate t)))))

(deftest run-tests-suggests-registered-fiveam-targets
  (%call-with-fiveam-fixture
   "clmcp-fiveam-selection"
   (list (cons "main.lisp" (%fiveam-fixture-file "clmcp-fiveam-selection" "suite"
                                                '(("known" "(= 1 1)")))))
   (lambda (dir)
     (declare (ignore dir))
     (let* ((system "clmcp-fiveam-selection")
            (known "clmcp-fiveam-selection::known")
            (absent (symbol-name (gensym "ABSENT-")))
            (selection (vector known (format nil "~A::~A" system absent)))
            (result (run-tests system :tests selection))
            (reason (%first-failure-reason result)))
       (ok (equal "✗ UNRESOLVED" (%headline result)))
       (ok (equal "unresolved" (gethash "framework" result)))
       (ok (zerop (gethash "passed" result)))
       (ok (= 1 (gethash "failed" result)))
       (ok (search absent reason :test #'char-equal))
       (ok (search "reloaded" reason :test #'char-equal))
       (ok (search "KNOWN" reason :test #'char-equal))
       (ok (null (find-symbol absent (string-upcase system))))
       (ok (= 1 (gethash "passed" (run-tests system :test known))))
       (ok (= 1 (gethash "passed" (run-tests system :test "clmcp-fiveam-selection::suite"))))))))

(deftest rove-purge-ghost-suites-reaches-systems-a-root-change-unregistered
  ;; A root change unregisters the systems under the old root while their
  ;; packages and Rove suites stay.  The purge walked registered systems only,
  ;; so an inferred test file's suite was never cleared, and a test deleted
  ;; from that file ran again on the next run-tests, and was counted.  The
  ;; purge itself is called here rather than run-tests: that would nest a
  ;; rove:run inside the Rove run of this suite, which shares its state.  The
  ;; FiveAM test below goes through run-tests end to end.
  (%call-with-inferred-test-fixture
   "rove-root-probe" "rove"
   "(defpackage #:rove-root-probe/tests/a (:use #:cl #:rove))
(in-package #:rove-root-probe/tests/a)
(deftest kept (ok t))
"
   (lambda (dir)
     (asdf:load-system "rove-root-probe")
     (progn
       (ok (equal '("KEPT") (%rove-suite-test-names "ROVE-ROOT-PROBE/TESTS/A"))
           "Rove holds the test file's suite")
       (cl-mcp/src/project-root::%clear-systems-under (truename dir))
       (ok (null (asdf:registered-system "rove-root-probe/tests/a"))
           "the root change unregistered the test file's system")
       (cl-mcp/src/test-runner/rove::%rove-purge-ghost-suites "rove-root-probe")
       (ok (null (%rove-suite-test-names "ROVE-ROOT-PROBE/TESTS/A"))
           "the purge empties the suite of a system the root change unregistered")))))

(deftest run-tests-forgets-a-fiveam-test-deleted-before-a-root-change
  ;; The FiveAM side of the same root change: the purge could not tell which
  ;; files the reload loads, so the deleted test stayed and was named under
  ;; "Did not run", with load-order advice that did not apply.
  (if (null (asdf:find-system "fiveam" nil))
      (rove:skip "FiveAM is not installed; the FiveAM backend cannot run here")
      (progn
        (asdf:load-system "fiveam")
        (%call-with-inferred-test-fixture
         "fiveam-root-probe" "fiveam"
         (%fiveam-fixture-file "fiveam-root-probe/tests/a" ":fiveam-root-probe"
                               '(("kept" "(= 1 1)") ("deleted" "(= 2 2)")))
         (lambda (dir)
           (let ((first (run-tests "fiveam-root-probe")))
             (ok (= 2 (gethash "passed" first))
                 (format nil "both tests run first (~A)"
                         (and (plusp (length (gethash "failed_tests" first)))
                              (%first-failure-reason first)))))
           (%write-fixture-file dir "tests/a.lisp"
                                (%fiveam-fixture-file "fiveam-root-probe/tests/a"
                                                      ":fiveam-root-probe"
                                                      '(("kept" "(= 1 1)"))))
           (cl-mcp/src/project-root::%clear-systems-under (truename dir))
           (let ((result (run-tests "fiveam-root-probe")))
             (ok (= 1 (gethash "passed" result)) "the test still in the file runs")
             (ok (null (gethash "unreached_tests" result))
                 (format nil "the deleted test is not reported (~S)"
                         (gethash "unreached_tests" result)))
             (ok (equal "✓ PASS" (%headline result)) "a plain pass")))))))

(deftest run-tests-keeps-fiveam-tests-of-packages-it-does-not-reload
  ;; Only a package the reload defines again loses its tests first: a test of
  ;; any other package would not come back, and would vanish from the run.
  (%call-with-fiveam-fixture
   "fiveam-keep-probe"
   (list (cons "main.lisp" (%fiveam-fixture-file "fiveam-keep-probe/main" ":fiveam-keep-probe"
                                                 '(("in-root" "(= 1 1)")))))
   (lambda (dir)
     ;; A file of the system's namespace that is none of its components.
     (%write-fixture-file dir "extra.lisp"
                          (format nil "(defpackage #:fiveam-keep-probe/extra ~
                                         (:use #:cl #:fiveam))~%~
                                       (in-package #:fiveam-keep-probe/extra)~%~
                                       (test (loaded-by-hand :suite nil) (is (= 1 1)))~%"))
     (unwind-protect
          (progn
            (load (uiop:merge-pathnames* "extra.lisp" dir))
            (let ((name (uiop:find-symbol* '#:loaded-by-hand '#:fiveam-keep-probe/extra)))
              (run-tests "fiveam-keep-probe")
              (ok (uiop:symbol-call :fiveam :get-test name)
                  "a test of a package the reload does not define stays registered")))
       (let ((name (ignore-errors
                    (uiop:find-symbol* '#:loaded-by-hand '#:fiveam-keep-probe/extra))))
         (when name (uiop:symbol-call :fiveam :rem-test name)))
       (ignore-errors (delete-package '#:fiveam-keep-probe/extra))))))

(deftest run-tests-keeps-a-dependency-fiveam-test-of-a-shared-package
  ;; Review of #219: a package is no proof a test comes back.  A dependency,
  ;; not reloaded, made a failing test in the package named like the system
  ;; under test; purging by package lost it, and the run went green.
  (%call-with-fiveam-fixture
   "fiveam-shared-probe"
   (list (cons "main.lisp" (format nil "(in-package #:fiveam-shared-probe)~%~
                                        (in-suite :fiveam-shared-probe)~%~
                                        (test in-main (is (= 1 1)))~%")))
   (lambda (dir)
     (%write-fixture-file dir "dep.lisp"
                          (format nil "(defpackage #:fiveam-shared-probe (:use #:cl #:fiveam))~%~
                                       (in-package #:fiveam-shared-probe)~%~
                                       (def-suite :fiveam-shared-probe)~%~
                                       (in-suite :fiveam-shared-probe)~%~
                                       (test from-dependency (is (= 1 2)))~%"))
     (%write-fixture-file dir "fiveam-shared-probe-dep.asd"
                          (format nil "(asdf:defsystem \"fiveam-shared-probe-dep\" ~
                                         :depends-on (\"fiveam\") ~
                                         :components ((:file \"dep\")))~%"))
     (%write-fixture-file dir "fiveam-shared-probe.asd"
                          (format nil "(asdf:defsystem \"fiveam-shared-probe\" ~
                                         :depends-on (\"fiveam\" \"fiveam-shared-probe-dep\") ~
                                         :components ((:file \"main\")))~%"))
     (unwind-protect
          (progn
            (asdf:load-asd (uiop:merge-pathnames* "fiveam-shared-probe-dep.asd" dir))
            (asdf:load-asd (uiop:merge-pathnames* "fiveam-shared-probe.asd" dir))
            (let ((first (run-tests "fiveam-shared-probe")))
              (ok (and (= 1 (gethash "passed" first)) (= 1 (gethash "failed" first)))
                  (format nil "the first run fails on the dependency's test (~D/~D)"
                          (gethash "passed" first) (gethash "failed" first))))
            ;; Older than its fasl, or the same-second check deletes that fasl
            ;; and the dependency is compiled and loaded again after all.
            (require :sb-posix)
            (let* ((source (uiop:merge-pathnames* "dep.lisp" dir))
                   (fasl (asdf:apply-output-translations (compile-file-pathname source)))
                   (unix (- (file-write-date fasl) 2
                            (encode-universal-time 0 0 0 1 1 1970 0))))
              (uiop:symbol-call :sb-posix :utimes (namestring source) unix unix))
            (let ((second (run-tests "fiveam-shared-probe")))
              (ok (= 1 (gethash "failed" second))
                  "a warm run still runs it, and still fails")))
       (ignore-errors (asdf:clear-system "fiveam-shared-probe-dep"))
       (ignore-errors (delete-package '#:fiveam-shared-probe))))))

(deftest reloaded-files-are-the-cleared-systems-own
  ;; The files of the cleared systems and their fasls; a dependency's are not
  ;; reloaded, so a test made by one of them would not come back.
  (let ((files (cl-mcp/src/test-runner/reload::%reloaded-files
                '("cl-mcp/tests/test-runner-test"))))
    (ok (find "test-runner-test.lisp" files :test #'search) "the system's own source")
    (ok (find "test-runner-test.fasl" files :test #'search) "and its fasl")
    (ok (not (find "test-runner-core" files :test #'search)) "not a dependency's")))

(deftest run-tests-counts-a-fiveam-dependency-as-run
  ;; Review of #218: a test the root suite reaches only as another test's
  ;; :depends-on -- FiveAM runs it on demand -- was listed as unreached
  ;; although it ran and passed.
  (%call-with-fiveam-fixture
   "fiveam-dependency-probe"
   (list (cons "main.lisp"
               (format nil "(defpackage #:fiveam-dependency-probe/main (:use #:cl #:fiveam))~%~
                            (in-package #:fiveam-dependency-probe/main)~%~
                            (def-suite :fiveam-dependency-probe)~%~
                            (in-suite :fiveam-dependency-probe)~%~
                            (test (prerequisite :suite nil) (is (= 1 1)))~%~
                            (test (root-test :depends-on (and prerequisite)) (is (= 2 2)))~%")))
   (lambda (dir)
     (declare (ignore dir))
     (let ((result (run-tests "fiveam-dependency-probe")))
       (ok (= 2 (gethash "passed" result)) "both tests ran")
       (ok (null (gethash "unreached_tests" result)) "and neither is called unreached")
       (ok (equal "✓ PASS" (%headline result)))))))

(deftest run-tests-names-a-fiveam-dependency-a-short-circuit-skipped
  ;; Second review of #218: walking :depends-on counted every name in the
  ;; expression as run, but (or prerequisite never-run) stops at the first
  ;; dependency that passes, so FiveAM never runs the second -- which was then
  ;; hidden behind a plain pass.  What ran is what produced results.
  (%call-with-fiveam-fixture
   "fiveam-short-probe"
   (list (cons "main.lisp"
               (format nil "(defpackage #:fiveam-short-probe/main (:use #:cl #:fiveam))~%~
                            (in-package #:fiveam-short-probe/main)~%~
                            (def-suite :fiveam-short-probe)~%~
                            (in-suite :fiveam-short-probe)~%~
                            (test (prerequisite :suite nil) (is (= 1 1)))~%~
                            (test (never-run :suite nil) (is (= 1 1)))~%~
                            (test (root-test :depends-on (or prerequisite never-run)) ~
                            (is (= 2 2)))~%")))
   (lambda (dir)
     (declare (ignore dir))
     (let ((result (run-tests "fiveam-short-probe")))
       (ok (= 2 (gethash "passed" result)) "root-test and prerequisite ran")
       (ok (equal '("FIVEAM-SHORT-PROBE/MAIN::NEVER-RUN")
                  (coerce (gethash "unreached_tests" result) 'list))
           "the dependency the OR never reached is named")))))

(deftest run-tests-keeps-what-ran-across-a-nested-fiveam-run
  ;; Third review of #218: a test that calls fiveam:run itself resets every
  ;; test's status, those that already ran included, so reading the statuses
  ;; after the run named a passed test unreached.  A suite's own entries, with
  ;; or without assertions, and every test a result came from count as run.
  (%call-with-fiveam-fixture
   "fiveam-nested-probe"
   (list (cons "main.lisp"
               (format nil "(defpackage #:fiveam-nested-probe/main (:use #:cl #:fiveam))~%~
                            (in-package #:fiveam-nested-probe/main)~%~
                            (def-suite :fiveam-nested-probe)~%~
                            (in-suite :fiveam-nested-probe)~%~
                            (test first-test (is (= 1 1)))~%~
                            (test no-checks)~%~
                            (test (helper :suite nil) (is (= 3 3)))~%~
                            (test (prerequisite :suite nil) (is (= 4 4)))~%~
                            (test (runs-nested :depends-on prerequisite) ~
                            (is (eq t (let ((*test-dribble* (make-broadcast-stream))) ~
                            (results-status (run 'helper))))))~%")))
   (lambda (dir)
     (declare (ignore dir))
     (let ((result (run-tests "fiveam-nested-probe")))
       ;; Count the no-error body, but keep the nested RUN's helper out
       ;; of the outer run's assertion and body counts.
       (ok (eql 4 (gethash "test_bodies_entered" result)))
       (ok (eql 3 (gethash "assertions_observed" result)))
       (ok (equalp #("FIVEAM-NESTED-PROBE/MAIN::NO-CHECKS") (gethash "empty_tests" result)))
       (ok (= 4 (gethash "passed" result)))
       (ok (null (gethash "unreached_tests" result))
           (format nil "nothing that ran is named unreached (~S)"
                   (gethash "unreached_tests" result)))))))

(deftest run-tests-keeps-a-setup-dependency-across-a-nested-fiveam-run
  ;; Fourth review of #218: a dependency in no suite that only prepares state
  ;; leaves FiveAM no result, and a fiveam:run inside a later test resets its
  ;; status -- so nothing recorded that it ran, although the test depending on
  ;; it checks that it did.  What a run starts is recorded as it starts.
  (%call-with-fiveam-fixture
   "fiveam-setup-probe"
   (list (cons "main.lisp"
               (format nil "(defpackage #:fiveam-setup-probe/main (:use #:cl #:fiveam))~%~
                            (in-package #:fiveam-setup-probe/main)~%~
                            (defvar *ready* nil)~%~
                            (def-suite :fiveam-setup-probe)~%~
                            (in-suite :fiveam-setup-probe)~%~
                            (test (setup :suite nil) (setf *ready* t))~%~
                            (test (uses-setup :depends-on setup) (is (eq t *ready*)))~%~
                            (test (helper :suite nil) (is (= 3 3)))~%~
                            (test runs-nested ~
                            (is (eq t (let ((*test-dribble* (make-broadcast-stream))) ~
                            (results-status (run 'helper))))))~%")))
   (lambda (dir)
     (declare (ignore dir))
     (let ((result (run-tests "fiveam-setup-probe")))
       (ok (= 3 (gethash "passed" result)) "setup, uses-setup and runs-nested pass")
       (ok (eql 2 (gethash "assertions_observed" result)))
       (ok (equalp #("FIVEAM-SETUP-PROBE/MAIN::SETUP") (gethash "empty_tests" result)))
       (ok (null (gethash "unreached_tests" result))
           (format nil "the setup that ran is not named unreached (~S)"
                   (gethash "unreached_tests" result)))))))

(deftest load-failure-hint-for-an-unknown-fiveam-suite-names-the-load-order
  ;; On a fresh worker the same mistake is loud -- `Unknown suite X' -- but the
  ;; hint blamed the worker's package state and sent the caller to replace it.
  (let* ((condition (make-condition 'simple-error :format-control "Unknown suite ~A."
                                                  :format-arguments '("PROBE")))
         (result (cl-mcp/src/test-runner-core:make-load-failure-result "probe/tests"
                                                                         condition))
         (reason (gethash "reason" (aref (gethash "failed_tests" result) 0))))
    (ok (search ":import-from" reason))
    (ok (not (search "pool-kill-worker" reason)))))

(defun %call-with-prove-fixture (thunk &key failing)
  "Write a prove-asdf test system with two test files -- one green, one with a
SUBTEST and, when FAILING, one wrong assertion -- then call THUNK with its name."
  (let* ((tmp-dir (uiop:ensure-directory-pathname
                   (uiop:merge-pathnames*
                    (format nil "cl-mcp-prove-~A-~A/" (get-universal-time) (random 100000))
                    (uiop:temporary-directory))))
         (system (format nil "prove-probe-~A" (random 1000000)))
         (asd-path (uiop:merge-pathnames* (format nil "~A.asd" system) tmp-dir)))
    (unwind-protect
         (progn
           (ensure-directories-exist tmp-dir)
           (with-open-file (s asd-path :direction :output :if-exists :supersede)
             (format s "(asdf:defsystem ~S~%  :defsystem-depends-on (\"prove-asdf\")~%~
                        ~2@T:depends-on (\"prove\")~%~
                        ~2@T:components ((:test-file \"first\") (:test-file \"second\"))~%~
                        ~2@T:perform (asdf:test-op (o c) ~
                        (uiop:symbol-call :prove-asdf :run-test-system c)))~%"
                     system))
           (with-open-file (s (uiop:merge-pathnames* "first.lisp" tmp-dir)
                              :direction :output :if-exists :supersede)
             (format s "(defpackage #:~A-first (:use #:cl #:prove))~%~
                        (in-package #:~A-first)~%~
                        (plan 2)~%(sleep 0.3)~%(ok t \"truth\")~%(is (+ 1 1) 2 \"adds\")~%~
                        (finalize)~%"
                     system system))
           (with-open-file (s (uiop:merge-pathnames* "second.lisp" tmp-dir)
                              :direction :output :if-exists :supersede)
             (format s "(defpackage #:~A-second (:use #:cl #:prove))~%~
                        (in-package #:~A-second)~%~
                        (plan 2)~%~
                        (subtest \"nested\" (ok t \"inner one\") (ok t \"inner two\"))~%~
                        (is (* 2 3) ~D \"multiplies\")~%(finalize)~%"
                     system system (if failing 7 6)))
           ;; On the central registry: RUN-TESTS force-reloads, and the
           ;; CLEAR-SYSTEM before the reload drops a system ASDF cannot re-find.
           (let ((asdf:*central-registry* (cons tmp-dir asdf:*central-registry*)))
             (asdf:load-asd asd-path)
             (funcall thunk system)))
      (ignore-errors (asdf:clear-system system))
      (ignore-errors (uiop:delete-directory-tree tmp-dir :validate t)))))

(deftest rove-index-separates-adjacent-tests-with-the-same-name
  (%call-with-sibling-rove-fixture
   (lambda (dir shared)
     (declare (ignore shared))
     (%write-fixture-file
      dir "clmcp-sib.asd"
      "(asdf:defsystem \"clmcp-sib\" :class :package-inferred-system
  :depends-on (\"rove\" \"clmcp-sib/tests/a\" \"clmcp-sib-other\"))")
     (%write-fixture-file
      dir "tests/a.lisp"
      "(defpackage #:clmcp-sib/tests/a (:use #:cl #:rove))
(in-package #:clmcp-sib/tests/a)
(deftest dup (ok (= 1 2)) (testing \"nested\" (ok (= 2 3))))")
     (%write-fixture-file
      dir "other.lisp"
      "(defpackage #:clmcp-sib-other (:use #:cl #:rove))
(in-package #:clmcp-sib-other)
(deftest dup (ok (= 4 5)))")
     (let ((ids '("CLMCP-SIB/TESTS/A::DUP" "CLMCP-SIB-OTHER::DUP")))
       (dolist (tests (list nil ids))
         (let* ((raw (run-tests "clmcp-sib" :tests tests))
                (report (build-run-tests-response raw))
                (index (gethash "failures_index" report))
                (details (gethash "failed_tests" report))
                (text (%summary-text raw)))
           (ok (eql 2 (gethash "failed" report)) text)
           (ok (= 3 (length details)) text)
           (ok (= 2 (length index)) text)
           (loop for id in ids
                 for count in '(2 1)
                 for file in '("a.lisp" "other.lisp")
                 for entry = (find id index :test #'equal :key (lambda (e) (gethash "test_id" e)))
                 do (ok (search id text) text)
                    (ok (= count (count id details :test #'equal
                                        :key (lambda (d) (gethash "test_id" d)))))
                    (ok (and entry (equal "DUP" (gethash "test_name" entry))
                             (eql count (gethash "failures" entry))))
                    (ok (and entry (gethash "source" entry)
                             (search file (gethash "file" (gethash "source" entry))))))))))))

(deftest rove-identifies-an-imported-test-by-its-suite
  (%call-with-sibling-rove-fixture
   (lambda (dir shared)
     (declare (ignore shared))
     (%write-fixture-file
      dir "clmcp-sib.asd"
      "(asdf:defsystem \"clmcp-sib\" :class :package-inferred-system
  :depends-on (\"rove\" \"clmcp-sib/tests/a\" \"clmcp-sib-other\"))")
     (%write-fixture-file
      dir "tests/a.lisp"
      "(defpackage #:clmcp-sib/tests/a (:use #:cl #:rove) (:export #:round-trip #:empty-body))
(in-package #:clmcp-sib/tests/a)
(deftest round-trip (ok (= 1 2) \"first body\") (skip \"first skip\"))
(deftest unrelated (ok (= 2 3) \"unrelated\"))
(deftest empty-body (values))")
     (%write-fixture-file
      dir "other.lisp"
      "(defpackage #:clmcp-sib-other (:use #:cl #:rove)
  (:import-from #:clmcp-sib/tests/a #:round-trip #:empty-body))
(in-package #:clmcp-sib-other)
(deftest round-trip (testing \"nested\" (ok (= 4 5) \"second body\")) (skip \"second skip\"))
(deftest empty-body (values))")
     (let ((first "CLMCP-SIB/TESTS/A::ROUND-TRIP")
           (second "CLMCP-SIB-OTHER::ROUND-TRIP"))
       (dolist (tests (list nil (list second first)))
         (let* ((raw (run-tests "clmcp-sib" :tests tests))
                (report (build-run-tests-response raw))
                (index (gethash "failures_index" report)))
           (ok (eql (if tests 2 3) (gethash "failed" report)) (%summary-text raw))
           (ok (= (if tests 2 3) (length index)))
           (unless tests
             (ok (equal '("CLMCP-SIB-OTHER::EMPTY-BODY" "CLMCP-SIB/TESTS/A::EMPTY-BODY")
                        (sort (coerce (gethash "empty_tests" report) 'list) #'string<))))
           (flet ((by-id (id field)
                    (find id (gethash field report) :test #'equal
                          :key (lambda (entry) (gethash "test_id" entry)))))
             (loop for id in (list first second)
                   for file in '("a.lisp" "other.lisp")
                   for body in '("first body" "second body")
                   for reason in '("first skip" "second skip")
                   for entry = (by-id id "failures_index")
                   for detail = (by-id id "failed_tests")
                   for skip = (by-id id "skipped_tests")
                   do (ok (and entry (eql 1 (gethash "failures" entry))
                               (equal file (file-namestring
                                            (gethash "file" (gethash "source" entry))))) id)
                      (ok (and detail (equal body (gethash "description" detail))) id)
                      (ok (and skip (find reason (gethash "reasons" skip) :test #'equal))
                          id)))))))))

(deftest fiveam-index-separates-test-packages-without-a-source
  (%call-with-fiveam-fixture
   "clmcp-fiveam-index"
   (list (cons "a.lisp" (%fiveam-fixture-file
                         "clmcp-fiveam-index/a" ":clmcp-fiveam-index" '(("dup" "(= 1 2)"))))
         (cons "b.lisp" "(defpackage #:clmcp-fiveam-index/b (:use #:cl #:fiveam))
(in-package #:clmcp-fiveam-index/b)
(in-suite :clmcp-fiveam-index)
(test dup (is (= 3 4)))"))
   (lambda (dir)
     (declare (ignore dir))
     (let ((ids '("CLMCP-FIVEAM-INDEX/A::DUP" "CLMCP-FIVEAM-INDEX/B::DUP")))
       (dolist (tests (list nil ids))
         (let* ((raw (run-tests "clmcp-fiveam-index" :tests tests))
                (index (gethash "failures_index" (build-run-tests-response raw))))
           (ok (eql 2 (gethash "failed" raw)) (%summary-text raw))
           (ok (equal ids (sort (map 'list (lambda (e) (gethash "test_id" e)) index)
                                #'string<)))))))))

(deftest failure-identity-survives-helpers-and-the-index-cutoff
  (let ((cl-mcp/src/object-registry::*object-registry*
          (cl-mcp/src/object-registry::make-object-registry))
        (cl-mcp/src/tools/response-builders::*failures-indexed* 1)
        (cl-mcp/src/tools/response-builders::*failures-detailed* 1))
    (flet ((detail (package file)
             (cl-mcp/src/test-runner/result:make-failure-detail
              :test-name "DUP" :package (find-package package) :form '(= 1 2)
              :source (list file 1))))
      (let* ((first (detail :cl-user "a.lisp"))
             (second (detail :rove "a.lisp"))
             (third (detail :asdf "a.lisp"))
             (helper (detail :cl-user "helper.lisp"))
             (raw (cl-mcp/src/test-runner/result:make-test-result
                   :framework :rove :failed 3 :failed-tests (list first second third helper)))
             (response (build-run-tests-response raw))
             (index (gethash "failures_index" response))
             (rest (gethash "failures_index_rest" response))
             (table (and rest (cl-mcp/src/object-registry::lookup-object
                               (gethash "object_id" rest)))))
        (ok (equal (package-name (find-package :cl-user)) (gethash "package" first)))
        (ok (eql 2 (gethash "failures" (aref index 0))))
        (ok (equalp (vector first helper)
                    (cl-mcp/src/object-registry::lookup-object
                     (gethash "object_id" (aref index 0)))))
        (ok (search "COMMON-LISP-USER::DUP (2 failures in all)" (%summary-text raw)))
        (ok (and rest (eql 2 (gethash "tests" rest)) (eql 2 (gethash "failures" rest))))
        (ok (and table (= 2 (hash-table-count table))))
        (dolist (detail (list second third))
          (let ((id (gethash "test_id" detail)))
            (ok (and id table (equalp (vector detail) (gethash id table))))))))))

(deftest fiveam-preserves-the-printer-in-test-bodies
  (%call-with-fiveam-fixture
   "clmcp-fiveam-printer"
   '(("cases.lisp" . "(defpackage #:clmcp-fiveam-printer (:use #:cl #:fiveam))
(in-package #:clmcp-fiveam-printer)
(def-suite :clmcp-fiveam-printer)
(in-suite :clmcp-fiveam-printer)
(test shared-list
  (let ((s (list 1)))
    (is (string= \"((1) (1))\" (prin1-to-string (list s s))))))
(test same-literal
  (is (string= \"(\\\"a\\\" \\\"a\\\")\" (prin1-to-string (list \"a\" \"a\")))))
(test gensym-twice
  (let ((g (make-symbol \"X\")))
    (is (string= \"(#:X #:X)\" (prin1-to-string (list g g))))))
(test short-list (is (string= \"(1 2 ...)\" (prin1-to-string (list 1 2 3)))))"))
   (lambda (dir)
     (declare (ignore dir))
     (let ((*print-circle* nil) (*print-length* 2) (*print-gensym* t) (*print-case* :upcase))
       (dolist (tests '(nil ("clmcp-fiveam-printer::shared-list"
                             "clmcp-fiveam-printer::short-list")))
         (let ((raw (run-tests "clmcp-fiveam-printer" :tests tests)))
           (ok (eql (if tests 2 4) (gethash "passed" raw)) (%summary-text raw))
           (ok (eql 0 (gethash "failed" raw)))))))))

(deftest fiveam-formats-errors-escaping-the-test-body
  ;; Bound the length so a regression repeats the list instead of hanging.
  (%call-with-fiveam-fixture
   "clmcp-fiveam-escape"
   '(("errors.lisp" . "(defpackage #:clmcp-fiveam-escape (:use #:cl #:fiveam))
(in-package #:clmcp-fiveam-escape)
(def-suite :clmcp-fiveam-escape)
(in-suite :clmcp-fiveam-escape)
(defun ring () (let ((x (list 1 2 3))) (setf (cdr (last x)) x) x))
(test escapes (is (string= (string-upcase (ring)) \"X\")))
(test unexpected (signals division-by-zero (string-upcase (ring))))
(test unfinished (finishes (string-upcase (ring))))
(test expected (signals type-error (string-upcase (ring))))
(test after (is (null *print-circle*)))"))
   (lambda (dir)
     (declare (ignore dir))
     (let ((*print-circle* nil) (*print-length* 12))
       (dolist (tests '(nil ("clmcp-fiveam-escape::escapes" "clmcp-fiveam-escape::expected")))
         (let ((raw (run-tests "clmcp-fiveam-escape" :tests tests))
               (failed (if tests 1 3)))
           (ok (eql (if tests 1 2) (gethash "passed" raw)) (%summary-text raw))
           (ok (eql failed (gethash "failed" raw)))
           (ok (= failed (count-if (lambda (detail)
                                     (search "#1=(1 2 3 . #1#)" (gethash "reason" detail)))
                                   (gethash "failed_tests" raw)))
               (%summary-text raw))))))))

(deftest fiveam-formats-a-circular-failure-and-keeps-the-other-tests
  (%call-with-fiveam-fixture
   "clmcp-fiveam-ring"
   '(("ring.lisp" . "(defpackage #:clmcp-fiveam-ring (:use #:cl #:fiveam))
(in-package #:clmcp-fiveam-ring)
(def-suite :clmcp-fiveam-ring)
(in-suite :clmcp-fiveam-ring)
(test circle
  (let ((ring (list 1 2 3)) (*print-length* 12))
    (setf (cdr (last ring)) ring)
    (is (eq ring :nope))))
(test also-fails (is (= 3 4) \"another failure\"))
(test passes (is (= 1 1)))"))
   (lambda (directory)
     (declare (ignore directory))
     ;; The fixture's length limit makes a regression truncate instead of hang.
     (let ((*print-circle* nil))
       (dolist (tests '(nil ("clmcp-fiveam-ring::circle" "clmcp-fiveam-ring::also-fails"
                            "clmcp-fiveam-ring::passes")))
         (let* ((result (run-tests "clmcp-fiveam-ring" :tests tests))
                (text (%summary-text result)))
           (ok (eql 1 (gethash "passed" result)))
           (ok (eql 2 (gethash "failed" result)))
           (ok (search "#1=(1 2 3 . #1#)" text))
           (ok (search "another failure" text))
           (ok (null *print-circle*))))))))

(defun %call-with-prove-sources (first second thunk)
  "Run THUNK with two Prove test files containing FIRST and SECOND."
  (if (null (asdf:find-system "prove-asdf" nil))
      (rove:skip "Prove is not installed")
      (progn
        (asdf:load-system "prove-asdf")
        (asdf:load-system "prove")
        (%call-with-prove-fixture
         (lambda (system)
           (let ((dir (asdf:system-source-directory system)))
             (%write-fixture-file dir "first.lisp" first)
             (%write-fixture-file dir "second.lisp" second)
             (funcall thunk system)))))))

(deftest prove-preserves-the-printer-in-test-bodies
  (%call-with-prove-sources
   "(prove:plan 3)
(let ((s (list 1)))
  (prove:is (prin1-to-string (list s s)) \"((1) (1))\" \"shared list\")
  (prove:is-print (prin1 (list s s)) \"((1) (1))\" \"printed twice\"))
(prove:is-print (prin1 (list 1 2 3)) \"(1 2 ...)\" \"short list\")
(prove:finalize)"
   "(prove:plan nil)"
   (lambda (system)
     (let ((*print-circle* nil) (*print-length* 2))
       (let ((raw (run-tests system)))
         (ok (eql 3 (gethash "passed" raw)) (%summary-text raw))
         (ok (eql 0 (gethash "failed" raw))))))))

(deftest prove-formats-a-circular-failure-and-continues
  ;; Limit the printer inside the fixture so a regression fails without hanging.
  (%call-with-prove-sources
   "(prove:plan 2)
(let ((ring (list 1 2 3)) (*print-length* 12))
  (setf (cdr (last ring)) ring)
  (prove:is ring :nope))
(prove:ok t \"after the ring\")
(prove:finalize)"
   "(prove:plan 1) (prove:fail \"another failure\") (prove:finalize)"
   (lambda (system)
     (let ((*print-circle* nil))
       (let ((result (run-tests system)))
         (ok (eql 1 (gethash "passed" result)))
         (ok (eql 2 (gethash "failed" result)))
         (ok (search "#1=(1 2 3 . #1#)" (gethash "stdout" result)))
         (ok (search "another failure" (%summary-text result))))
       (ok (null *print-circle*))))))

(deftest rove-keeps-the-report-when-an-error-frame-holds-a-cycle
  (%call-with-inferred-test-fixture
   "clmcp-frame-ring" "rove"
   "(defpackage #:clmcp-frame-ring/tests/a (:use #:cl #:rove))
(in-package #:clmcp-frame-ring/tests/a)
(defun ring () (let ((x (list 1 2 3))) (setf (cdr (last x)) x) x))
(deftest frame (ok (string= (string-upcase (ring)) \"X\")))
(deftest other (ok (= 1 2) \"another failure\"))
(deftest passes (ok t))"
   (lambda (directory)
     (declare (ignore directory))
     (let ((*print-circle* nil) (*print-length* 12))
       (dolist (tests '(nil ("clmcp-frame-ring/tests/a::frame"
                             "clmcp-frame-ring/tests/a::other"
                             "clmcp-frame-ring/tests/a::passes")))
         (let* ((result (run-tests "clmcp-frame-ring/tests/a" :tests tests))
                (text (%summary-text result)))
           (ok (eql 1 (gethash "passed" result)))
           (ok (eql 2 (gethash "failed" result)))
           (ok (search "TYPE-ERROR" text :test #'char-equal))
           (ok (search "another failure" text))
           (ok (null *print-circle*))))))))

(deftest framework-diagnostics-outlive-a-short-repl-print-length
  (flet ((check (system field)
           (let* ((*print-length* 2)
                  (result (run-tests system))
                  (failure (aref (gethash "failed_tests" result) 0)))
             (ok (eql 1 (gethash "failed" result)))
             (ok (search "314159" (if field (gethash field failure) (gethash "stdout" result))))
             (ok (eql 2 *print-length*)))))
    (%call-with-inferred-test-fixture
     "clmcp-rove-length" "rove"
     "(defpackage #:clmcp-rove-length/tests/a (:use #:cl #:rove))
(in-package #:clmcp-rove-length/tests/a)
(deftest long-form (ok (equal (list 1 2 314159) nil)))"
     (lambda (dir)
       (declare (ignore dir))
       (check "clmcp-rove-length/tests/a" "description")))
    (%call-with-fiveam-fixture
     "clmcp-fiveam-length"
     (list (cons "length.lisp"
                 (%fiveam-fixture-file "clmcp-fiveam-length" ":clmcp-fiveam-length"
                                       '(("long-form" "(equal (list 1 2 314159) nil)")))))
     (lambda (dir)
       (declare (ignore dir))
       (check "clmcp-fiveam-length" "reason")))
    (%call-with-prove-sources
     "(prove:plan 1) (prove:is (list 1 2 314159) nil) (prove:finalize)"
     "(prove:plan 0) (prove:finalize)"
     (lambda (system) (check system nil)))))

(defun %check-test-observations (system package)
  "Exercise the same body, check and skip counts on both named-test backends."
  (flet ((id (name) (format nil "~A::~A" package name)))
    (dolist (tests (list nil (mapcar #'id '("GUARDED" "ONLY-SKIPS" "PARTIAL" "EARLY" "RED"))))
      (let* ((result (run-tests system :tests tests))
             (report (build-run-tests-response result))
             (skips (gethash "skipped_tests" report))
             (mixed (find (id "PARTIAL") skips :test #'equal
                          :key (lambda (entry) (gethash "test_id" entry))))
             (text (%summary-text result)))
        (ok (equal "fail" (gethash "verdict" report)) text)
        (ok (eql 2 (gethash "passed" report)))
        (ok (eql 2 (gethash "failed" report)))
        (ok (eql 1 (gethash "pending" report)))
        (ok (eql 5 (gethash "test_bodies_entered" report)))
        (ok (eql 3 (gethash "assertions_observed" report)) "two passes and one failure")
        (ok (eql 3 (gethash "skips_observed" report)))
        (ok (eql 2 (gethash "partial_skips" report)))
        (ok (eql 1 (gethash "empty_test_count" report)))
        (ok (equalp (vector (id "GUARDED")) (gethash "empty_tests" report)))
        (ok (and mixed (equal "passed" (gethash "status" mixed))
                 (gethash "partial" mixed)))
        (ok (search (id "ONLY-SKIPS") text))
        (ok (search "missing fixture" text))
        (ok (search "skip after failure" text))
        (ok (search "early error" text))
        (ok (search "real failure" text))))
    (let* ((raw (run-tests system :test (id "GUARDED")))
           (report (build-run-tests-response raw)))
      (ok (equal "pass" (gethash "verdict" report)) "a no-error test may be intentional")
      (ok (eql 1 (gethash "test_bodies_entered" report)))
      (ok (eql 0 (gethash "assertions_observed" report)))
      (ok (search "Assertions observed: 0" (%summary-text raw)))
      (ok (search (id "GUARDED") (%summary-text raw))))
    (dolist (case '(("ONLY-SKIPS" "all-skipped" 0)
                    ("PARTIAL" "pass" 2)
                    ("EARLY" "fail" 0)))
      (destructuring-bind (name verdict count) case
        (let ((report (build-run-tests-response (run-tests system :test (id name)))))
          (ok (equal verdict (gethash "verdict" report)))
          (ok (eql count (gethash "assertions_observed" report)))
          (ok (eql 0 (gethash "empty_test_count" report)))
          (ok (eql 1 (gethash "test_bodies_entered" report))))))))

(deftest rove-observes-checks-across-testing-blocks-and-selectors
  (%call-with-inferred-test-fixture
   "clmcp-rove-observe" "rove"
   "(defpackage #:clmcp-rove-observe/tests/a (:use #:cl #:rove))
(in-package #:clmcp-rove-observe/tests/a)
(deftest guarded (testing \"guard\" (when (member :audit-never *features*) (ok nil))))
(deftest only-skips (testing \"nested\" (skip \"missing fixture\")))
(deftest partial (ok t) (testing \"nested\" (ok t) (skip \"offline\")))
(deftest early (error \"early error\"))
(deftest red (testing \"red\" (ok nil \"real failure\") (skip \"skip after failure\")))"
   (lambda (directory)
     (declare (ignore directory))
     (%check-test-observations "clmcp-rove-observe/tests/a" "CLMCP-ROVE-OBSERVE/TESTS/A"))))

(deftest fiveam-observes-checks-across-bodies-and-selectors
  (%call-with-fiveam-fixture
   "clmcp-fiveam-observe"
   '(("cases.lisp" . "(defpackage #:clmcp-fiveam-observe (:use #:cl #:fiveam))
(in-package #:clmcp-fiveam-observe)
(def-suite :clmcp-fiveam-observe)
(in-suite :clmcp-fiveam-observe)
(test guarded (when (member :audit-never *features*) (fail)))
(test only-skips (skip \"missing fixture\"))
(test partial (pass) (pass) (skip \"offline\"))
(test early (error \"early error\"))
(test red (fail \"real failure\") (skip \"skip after failure\"))"))
   (lambda (directory)
     (declare (ignore directory))
     (%check-test-observations "clmcp-fiveam-observe" "CLMCP-FIVEAM-OBSERVE"))))

(deftest prove-plans-count-top-level-checks-even-without-finalize
  (%call-with-prove-sources
   "(prove:plan 2) (prove:ok t \"first\") (prove:finalize)"
   "(prove:plan 0) (prove:diag \"note\") (prove:ok t \"extra\")"
   (lambda (system)
     (let* ((result (run-tests system))
            (report (build-run-tests-response result))
            (mismatches (gethash "plan_mismatches" report))
            (text (%summary-text result)))
       (ok (equal "pass-incomplete" (gethash "verdict" report)) text)
       (ok (eql 2 (gethash "plan_mismatch_count" report)))
       (ok (eql 2 (gethash "assertions_observed" report)))
       (ok (not (nth-value 1 (gethash "test_bodies_entered" report))))
       (ok (equal '(("first.lisp" 2 1) ("second.lisp" 0 1))
                  (map 'list (lambda (entry)
                               (list (gethash "file" entry) (gethash "planned" entry)
                                     (gethash "observed" entry)))
                       mismatches)))
       (ok (search "first.lisp" text))
       (ok (search "planned 2, observed 1" text))
       (ok (search "planned 0, observed 1" text)))))
  (%call-with-prove-sources
   "(prove:plan 2)
(prove:subtest \"nested\" (prove:ok t) (prove:ok t))
(prove:skip 1 \"offline service\") (prove:finalize)"
   "(prove:plan nil) (prove:ok t) (prove:finalize)"
   (lambda (system)
     (let* ((raw (run-tests system))
            (report (build-run-tests-response raw)))
       (ok (equal "pass" (gethash "verdict" report)) (%summary-text raw))
       (ok (eql 0 (gethash "plan_mismatch_count" report)))
       (ok (eql 3 (gethash "assertions_observed" report)))
       (ok (eql 1 (gethash "skips_observed" report)))
       (ok (eql 1 (gethash "pending" report)))
       (ok (search "offline service" (%summary-text raw)))))))

(deftest prove-checks-every-plan-in-a-file
  (%call-with-prove-sources
   "(prove:plan 5) (prove:ok t \"first\") (prove:finalize)
(prove:plan 1) (prove:ok t \"second\") (prove:finalize)"
   "(prove:plan nil)"
   (lambda (system)
     (let* ((raw (run-tests system))
            (report (build-run-tests-response raw)))
       (ok (equal "pass-incomplete" (gethash "verdict" report)) (%summary-text raw))
       (ok (eql 2 (gethash "passed" report)))
       (ok (eql 2 (gethash "assertions_observed" report)))
       (ok (eql 1 (gethash "plan_mismatch_count" report)))
       (ok (search "planned 5, observed 1" (%summary-text raw))))))
  ;; No FINALIZE between plans. A subtest's plan belongs to its own suite.
  (%call-with-prove-sources
   "(prove:plan 2)
(prove:plan 0) (prove:ok t)
(prove:plan 2) (prove:skip 1 \"offline\")
(prove:subtest \"nested\" (prove:plan 2) (prove:ok t) (prove:ok t))"
   "(prove:plan nil) (prove:ok t) (prove:plan 0)"
   (lambda (system)
     (let* ((raw (run-tests system))
            (report (build-run-tests-response raw)))
       (ok (eql 4 (gethash "passed" report)) (%summary-text raw))
       (ok (eql 1 (gethash "pending" report)))
       (ok (eql 1 (gethash "partial_skips" report)))
       (ok (eql 2 (gethash "plan_mismatch_count" report)))
       (ok (equal '(("first.lisp" 2 0) ("first.lisp" 0 1))
                  (map 'list (lambda (entry)
                               (list (gethash "file" entry) (gethash "planned" entry)
                                     (gethash "observed" entry)))
                       (gethash "plan_mismatches" report))))))))

(deftest prove-retains-early-failures-and-skips-across-plan-resets
  (%call-with-prove-sources
   "(prove:plan 2) (prove:fail \"early failure\") (prove:skip 1 \"offline\") (prove:finalize)
(prove:plan 1) (prove:pass \"later pass\") (prove:finalize)"
   "(prove:plan 1) (prove:ok t) (prove:plan 1) (prove:ok t)"
   (lambda (system)
     (let* ((raw (run-tests system))
            (report (build-run-tests-response raw)))
       (ok (equal "fail" (gethash "verdict" report)) (%summary-text raw))
       (ok (eql 1 (gethash "failed" report)))
       (ok (eql 3 (gethash "passed" report)))
       (ok (eql 4 (gethash "assertions_observed" report)))
       (ok (eql 1 (gethash "skips_observed" report)))
       (ok (eql 1 (gethash "partial_skips" report)))
       (ok (eql 0 (gethash "plan_mismatch_count" report)))
       (ok (search "early failure" (%summary-text raw)))
       (ok (search "offline" (%summary-text raw)))))))

(deftest prove-keeps-an-early-error-and-a-zero-observation
  (%call-with-prove-sources
   "(prove:plan 1) (error \"file broke\")"
   "(prove:plan nil) (prove:finalize)"
   (lambda (system)
     (let* ((raw (run-tests system))
            (report (build-run-tests-response raw)))
       (ok (equal "fail" (gethash "verdict" report)))
       (ok (eql 1 (gethash "failed" report)))
       (ok (eql 0 (gethash "assertions_observed" report)))
       (ok (search "file broke" (%summary-text raw)))
       (ok (search "planned 1, observed 0" (%summary-text raw))))))
  (let ((fallback (build-run-tests-response
                   (cl-mcp/src/tools/helpers:make-ht "framework" "asdf"))))
    (dolist (key '("test_bodies_entered" "assertions_observed" "skips_observed"
                   "partial_skips" "empty_test_count" "plan_mismatch_count"))
      (ok (not (nth-value 1 (gethash key fallback)))))))

(deftest fiveam-body-count-excludes-blocked-dependents
  (%call-with-fiveam-fixture
   "clmcp-fiveam-blocked"
   '(("cases.lisp" . "(defpackage #:clmcp-fiveam-blocked (:use #:cl #:fiveam))
(in-package #:clmcp-fiveam-blocked)
(def-suite :clmcp-fiveam-blocked)
(in-suite :clmcp-fiveam-blocked)
(test (gate :suite nil) (fail \"gate failed\"))
(test (blocked :depends-on gate) (pass))"))
   (lambda (directory)
     (declare (ignore directory))
     ;; A caller already running under FiveAM must see the requested outer run.
     (progv (list (uiop:find-symbol* "CURRENT-TEST" :fiveam)) (list :caller)
       (let ((raw (run-tests "clmcp-fiveam-blocked")))
         (ok (eql 1 (gethash "test_bodies_entered" raw)))
         (ok (eql 1 (gethash "assertions_observed" raw)))
         (ok (eql 1 (gethash "pending" raw)))
         (ok (eql 1 (gethash "failed" raw)))
         (ok (search "Dependencies not satisfied" (%summary-text raw))))))))

(deftest prove-unavailable-top-level-count-is-not-a-zero
  (%call-with-prove-sources
   "(prove:plan 2) (prove:pass \"recorded\")
(slot-makunbound (prove.suite:current-suite) 'prove.suite:test-count)"
   "(prove:plan 1) (prove:ok t)"
   (lambda (system)
     (let ((report (build-run-tests-response (run-tests system))))
       (ok (eql 2 (gethash "assertions_observed" report)))
       (ok (not (nth-value 1 (gethash "plan_mismatch_count" report))))
       (ok (not (gethash "plan_mismatches" report)))))))

(deftest prove-suites-are-counted-per-assertion
  ;; #131: the :prove branch fell through to the ASDF fallback, which counts
  ;; nothing and took "asdf:test-system did not signal" for success -- and
  ;; prove reports failure by return value -- so a red prove suite read as
  ;; ✓ PASS, 0/0.  Prove is resolved at run time, as FiveAM is.
  (if (null (asdf:find-system "prove-asdf" nil))
      (rove:skip "prove is not installed; the prove backend cannot run here")
      (progn
        (asdf:load-system "prove-asdf")
        (asdf:load-system "prove")
        (testing "a green suite reports its real counts"
          (%call-with-prove-fixture
           (lambda (system)
             (let ((result (run-tests system)))
               (ok (equal "prove" (gethash "framework" result))
                   (format nil "framework=~A" (gethash "framework" result)))
               ;; truth, adds, the subtest's two, multiplies.
               (ok (= 5 (gethash "passed" result)) (format nil "passed=~A" (gethash "passed" result)))
               (ok (= 0 (gethash "failed" result)))
               ;; The first file sleeps 0.3s: the duration is the run's, not
               ;; the ~100ms the fallback reported for a 25s suite.
               (ok (>= (gethash "duration_ms" result) 250)
                   (format nil "duration_ms=~A" (gethash "duration_ms" result)))
               (ok (search "✓ PASS" (gethash "text" (aref (gethash "content"
                                                                    (build-run-tests-response result))
                                                          0))))))))
        (testing "a failing assertion is a failure, with its detail"
          (%call-with-prove-fixture
           (lambda (system)
             (let* ((result (run-tests system))
                    (failures (gethash "failed_tests" result))
                    (failure (and (plusp (length failures)) (aref failures 0)))
                    (text (gethash "text" (aref (gethash "content"
                                                         (build-run-tests-response result))
                                                0))))
               (ok (= 4 (gethash "passed" result)))
               (ok (= 1 (gethash "failed" result)))
               (ok (search "✗ FAIL" text) "the banner is a failure, not a pass")
               (ok (and failure (search "multiplies" (gethash "test_name" failure)))
                   "the failure names the assertion")
               (ok (and failure (equal "multiplies" (gethash "description" failure))))
               (ok (and failure (search "expected 7" (gethash "reason" failure)))
                   (and failure (gethash "reason" failure)))))
           :failing t)))))

(deftest asdf-fallback-does-not-call-a-silent-run-a-pass
  (testing "a test-op that reports failure by return value is not reported green"
    ;; The hazard #131 names beyond prove: the fallback took "no condition
    ;; signalled" for success, so any runner that reports failure by its
    ;; return value rendered as ✓ PASS.
    (let* ((tmp-dir (uiop:ensure-directory-pathname
                     (uiop:merge-pathnames*
                      (format nil "cl-mcp-silent-~A-~A/" (get-universal-time) (random 100000))
                      (uiop:temporary-directory))))
           (system (format nil "silent-probe-~A" (random 1000000)))
           (asd-path (uiop:merge-pathnames* (format nil "~A.asd" system) tmp-dir)))
      (unwind-protect
           (progn
             (ensure-directories-exist tmp-dir)
             (with-open-file (s asd-path :direction :output :if-exists :supersede)
               ;; Chatty on purpose: more than *MAX-TEST-OUTPUT-LENGTH* before
               ;; the summary, so the bounded head of stdout does not reach it.
               (format s "(asdf:defsystem ~S~%  :perform (asdf:test-op (o c) ~
                          (format t \"~~A~~%1 of 1 tests failed~~%\" ~
                          (make-string 60000 :initial-element #\\x)) nil))~%"
                       system))
             (let ((asdf:*central-registry* (cons tmp-dir asdf:*central-registry*)))
               (asdf:load-asd asd-path)
               (let* ((result (run-tests system :framework "asdf"))
                      (response (build-run-tests-response result))
                      (text (gethash "text" (aref (gethash "content" response) 0))))
                 (ok (not (search "✓ PASS" text)) text)
                 (ok (search "RESULT UNKNOWN" text))
                 ;; The runner's own words are the fallback's only verdict,
                 ;; and content[].text is all a client renders.
                 (ok (search "1 of 1 tests failed" text)
                     "the text carries the tail of what the runner printed")
                 (ok (eq 'yason:false (gethash "counts_available" response))
                     "counts_available says no counts were taken")
                 ;; The structured field must not say what the banner denies.
                 (multiple-value-bind (success presentp) (gethash "success" response)
                   (ok (and presentp (null success))
                       (format nil "success is null (unknown), not true: ~S" success))))))
        (ignore-errors (asdf:clear-system system))
        (ignore-errors (uiop:delete-directory-tree tmp-dir :validate t))))))

(deftest run-tests-auto-selects-asdf-without-a-declared-framework
  (testing "a registered system with its own test-op runs in a warm Rove image"
    (uiop:with-temporary-file (:stream stream :pathname asd-path
                               :prefix "cl-mcp-plain-asdf-" :type "asd")
      (format stream "(asdf:defsystem ~S~%  :perform (asdf:test-op (o c) ~
                      (format t \"plain ASDF test-op ran~~%\")))~%"
              (pathname-name asd-path))
      :close-stream
      (let ((system (pathname-name asd-path))
            (marker "plain ASDF test-op ran"))
        (unwind-protect
             (progn
               (asdf:load-asd asd-path)
               (ok (asdf:registered-system system))
               (ok (find-package :rove))
               (let* ((result (run-tests system))
                      (response (build-run-tests-response result)))
                 (ok (string= "asdf" (gethash "framework" response)))
                 (ok (search marker (gethash "stdout" response "")))
                 (ok (search "RAN, RESULT UNKNOWN" (%headline result)))
                 (ok (eq 'yason:false (gethash "counts_available" response)))))
          (asdf:clear-system system))))))

(deftest run-tests-finds-an-unregistered-asd-under-the-project-root
  (testing "a test system whose .asd nobody registered yet is found, as load-system finds it"
    ;; Found dogfooding v3.0.1: a freshly written .asd made run-tests stop at
    ;; MISSING-COMPONENT while load-system found the same system unprompted.
    (let* ((root (uiop:ensure-directory-pathname (asdf:system-source-directory :cl-mcp)))
           (system (format nil "discover-probe-~A" (random 1000000)))
           (dir (uiop:merge-pathnames* (format nil "tests/tmp/~A/" system) root)))
      (unwind-protect
           (progn
             (ensure-directories-exist dir)
             (with-open-file (s (uiop:merge-pathnames* (format nil "~A.asd" system) dir)
                                :direction :output :if-exists :supersede)
               (format s "(asdf:defsystem ~S :perform (asdf:test-op (o c) ~
                          (format t \"probe ran~~%\")))~%" system))
             (ok (null (asdf:find-system system nil)) "precondition: ASDF does not know it")
             ;; Bound first: the discovery searches *PROJECT-ROOT*.
             (let ((cl-mcp/src/project-root:*project-root* root))
               (let ((result (run-tests system :framework "asdf")))
                 (ok (equal "asdf" (gethash "framework" result))
                     (format nil "it ran instead of failing to load: framework=~A"
                             (gethash "framework" result))))))
        (ignore-errors (asdf:clear-system system))
        (ignore-errors (uiop:delete-directory-tree dir :validate t))))))

(deftest run-tests-on-an-unknown-system-does-not-blame-the-worker
  (testing "a name ASDF cannot find says so, rather than advising pool-kill-worker"
    (let* ((system (format nil "no-such-system-~A" (random 1000000)))
           (result (let ((cl-mcp/src/project-root:*project-root*
                           (asdf:system-source-directory :cl-mcp)))
                     (run-tests system)))
           (reason (gethash "reason" (aref (gethash "failed_tests" result) 0))))
      (ok (equal "load-error" (gethash "framework" result)))
      (ok (search "Check the name" reason) reason)
      (ok (not (search "pool-kill-worker" reason)) "the worker is not to blame"))))

(deftest output-tail-keeps-the-last-lines
  (let ((tail #'cl-mcp/src/tools/response-builders::%output-tail))
    (ok (null (funcall tail "")) "empty is NIL")
    (ok (null (funcall tail nil)) "absent is NIL")
    (ok (equal "a" (funcall tail (format nil "a~%~%"))) "trailing blank lines dropped")
    (ok (equal (format nil "c~%d") (funcall tail (format nil "a~%b~%c~%d~%") :max-lines 2))
        "the last N lines")
    (ok (equal "xyz" (funcall tail "uvwxyz" :max-chars 3)) "and at most N characters")))

(deftest fiveam-captures-output-from-a-suite-with-threads-and-sockets
  ;; In SBCL, a new thread starts with the global values of the standard
  ;; streams. Exercise printing threads and a real accept loop while output
  ;; capture binds the streams on the test runner thread.
  (if (null (asdf:find-system "fiveam" nil))
      (rove:skip "FiveAM is not installed; the FiveAM backend cannot run here")
      (let* ((tmp-dir (uiop:ensure-directory-pathname
                       (uiop:merge-pathnames*
                        (format nil "cl-mcp-fiveam-threads-~A-~A/"
                                (get-universal-time) (random 100000))
                        (uiop:temporary-directory))))
             (system "fiveam-thread-probe")
             (asd-path (uiop:merge-pathnames*
                        (format nil "~A.asd" system) tmp-dir)))
        (asdf:load-system "fiveam")
        (unwind-protect
             (progn
               (ensure-directories-exist tmp-dir)
               (with-open-file (s asd-path :direction :output
                                           :if-exists :supersede)
                 (write-string
                  "(asdf:defsystem \"fiveam-thread-probe\"
  :depends-on (\"fiveam\" \"usocket\" \"bordeaux-threads\")
  :components ((:file \"suite\")))
"
                  s))
               (with-open-file (s (uiop:merge-pathnames* "suite.lisp" tmp-dir)
                                  :direction :output :if-exists :supersede)
                 (write-string
                  "(defpackage #:fiveam-thread-probe-suite (:use #:cl #:fiveam))
(in-package #:fiveam-thread-probe-suite)
(def-suite :fiveam-thread-probe)
(in-suite :fiveam-thread-probe)

(test spawns-threads-that-print
  (format t \"parent-line~%\")
  (let ((threads (loop repeat 8
                       collect (bordeaux-threads:make-thread
                                (lambda ()
                                  (dotimes (i 20)
                                    (format t \"child-line ~A~%\" i)))))))
    (dolist (th threads) (bordeaux-threads:join-thread th)))
  (is (= 1 1)))

(test opens-a-real-socket
  (let* ((server (usocket:socket-listen \"127.0.0.1\" 0 :reuse-address t))
         (port (usocket:get-local-port server)))
    (unwind-protect
         (let ((acceptor (bordeaux-threads:make-thread
                          (lambda ()
                            (let ((c (usocket:socket-accept server)))
                              (format t \"accepted~%\")
                              (usocket:socket-close c))))))
           (usocket:socket-close (usocket:socket-connect \"127.0.0.1\" port))
           (bordeaux-threads:join-thread acceptor))
      (usocket:socket-close server))
    (is (= 2 2))))
"
                  s))
               (let ((asdf:*central-registry*
                       (cons tmp-dir asdf:*central-registry*)))
                 (asdf:load-asd asd-path)
                 ;; Bound so a regression shows up as a failure here instead
                 ;; of hanging the whole suite.
                 (let ((result (sb-ext:with-timeout 120
                                 (run-tests system))))
                   (testing "the run completes rather than blocking"
                     (ok (equal "fiveam" (gethash "framework" result))
                         (format nil "framework=~A" (gethash "framework" result)))
                     (ok (= 2 (gethash "passed" result)))
                     (ok (= 0 (gethash "failed" result))))
                   (testing "and its standard output is captured"
                     (let ((stdout (gethash "stdout" result)))
                       (ok (stringp stdout) "stdout is reported")
                       (ok (search "parent-line" (or stdout ""))
                           "output written by the test itself is captured"))))))
          (let ((var (uiop:find-symbol* '#:*toplevel-suites* :fiveam)))
            (setf (symbol-value var)
                  (remove :fiveam-thread-probe (symbol-value var))))
          (ignore-errors (asdf:clear-system system))
          (ignore-errors (uiop:delete-directory-tree tmp-dir :validate t))))))
