(defpackage #:cl-mcp/tests
  (:use #:cl)
  (:import-from #:rove)
  (:import-from #:cl-mcp/tests/bridge-test)
  (:import-from #:cl-mcp/tests/request-lifecycle-test)
  (:import-from #:cl-mcp/tests/reset-events-test)
  (:import-from #:cl-mcp/tests/clhs-test)
  (:import-from #:cl-mcp/tests/code-test)
  (:import-from #:cl-mcp/tests/code-refs-core-test)
  (:import-from #:cl-mcp/tests/code-refs-scan-test)
  (:import-from #:cl-mcp/tests/clos-core-test)
  (:import-from #:cl-mcp/tests/clos-verify-core-test)
  (:import-from #:cl-mcp/tests/clos-response-builders-test)
  (:import-from #:cl-mcp/tests/core-test)
  (:import-from #:cl-mcp/tests/fs-test)
  (:import-from #:cl-mcp/tests/frame-inspector-test)
  (:import-from #:cl-mcp/tests/inspect-test)
  (:import-from #:cl-mcp/tests/logging-test)
  (:import-from #:cl-mcp/tests/worker-client-test)
  (:import-from #:cl-mcp/tests/protocol-test)
  (:import-from #:cl-mcp/tests/nesting-test)
  (:import-from #:cl-mcp/tests/transport-encoding-test)
  (:import-from #:cl-mcp/tests/session-project-root-test)
  (:import-from #:cl-mcp/tests/server-instructions-test)
  (:import-from #:cl-mcp/tests/proxy-test)
  (:import-from #:cl-mcp/tests/repl-test)
  (:import-from #:cl-mcp/tests/repl-error-context-test)
  (:import-from #:cl-mcp/tests/repl-inspect-integration-test)
  (:import-from #:cl-mcp/tests/cst-test)
  (:import-from #:cl-mcp/tests/source-document-test)
  (:import-from #:cl-mcp/tests/roswell-script-test)
  (:import-from #:cl-mcp/tests/coalton-provider-test)
  (:import-from #:cl-mcp/tests/lisp-read-file-test)
  (:import-from #:cl-mcp/tests/lisp-edit-form-test)
  (:import-from #:cl-mcp/tests/lisp-patch-form-test)
  (:import-from #:cl-mcp/tests/lenient-read-test)
  (:import-from #:cl-mcp/tests/object-registry-test)
  (:import-from #:cl-mcp/tests/package-context-test)
  (:import-from #:cl-mcp/tests/response-builders-test)
  (:import-from #:cl-mcp/tests/test-runner-test)
  (:import-from #:cl-mcp/tests/test-runner/rove-test)
  (:import-from #:cl-mcp/tests/test-runner/fiveam-test)
  (:import-from #:cl-mcp/tests/test-runner/reload-test)
  (:import-from #:cl-mcp/tests/test-runner-protocol-test)
  (:import-from #:cl-mcp/tests/tools-helpers-test)
  (:import-from #:cl-mcp/tests/utils/paths-test)
  (:import-from #:cl-mcp/tests/project-files-test)
  (:import-from #:cl-mcp/tests/utils/paths-specs-test)
  (:import-from #:cl-mcp/tests/write-path-specs-test)
  (:import-from #:cl-mcp/tests/utils-bounded-stream-test)
  (:import-from #:cl-mcp/tests/utils-request-debugger-boundary-test)
  (:import-from #:cl-mcp/tests/utils-wait-until-test)
  (:import-from #:cl-mcp/tests/validate-test)
  (:import-from #:cl-mcp/tests/tools-test)
  (:import-from #:cl-mcp/tests/define-tool-test)
  (:import-from #:cl-mcp/tests/extension-registry-test)
  (:import-from #:cl-mcp/tests/phase1-layers-test)
  (:import-from #:cl-mcp/tests/integration-test)
  (:import-from #:cl-mcp/tests/parinfer-test)
  (:import-from #:cl-mcp/tests/paren-diagnostics-test)
  (:import-from #:cl-mcp/tests/clgrep-utils-test)
  (:import-from #:cl-mcp/tests/clgrep-test)
  (:import-from #:cl-mcp/tests/inline-cancel-test)
  (:import-from #:cl-mcp/tests/utils/strings-test)
  (:import-from #:cl-mcp/tests/utils-hash-test)
  (:import-from #:cl-mcp/tests/utils-printing-test)
  (:import-from #:cl-mcp/tests/utils/sanitize-test)
  (:import-from #:cl-mcp/tests/utils-system-test)
  (:import-from #:cl-mcp/tests/utils-random-test)
  (:import-from #:cl-mcp/tests/yason-compat-test)
  (:import-from #:cl-mcp/tests/system-loader-test)
  (:import-from #:cl-mcp/tests/worker-init-hook-test)
  (:import-from #:cl-mcp/tests/pool-env-config-test)
  (:import-from #:cl-mcp/tests/pool-status-test)
  (:import-from #:cl-mcp/tests/project-scaffold-test)
  (:import-from #:cl-mcp/tests/spec-adapter-core-test)
  (:import-from #:cl-mcp/tests/spec-core-record-test)
  (:import-from #:cl-mcp/tests/spec-adapter-report-test)
  (:import-from #:cl-mcp/tests/check-verdict-test)
  (:import-from #:cl-mcp/tests/check-routing-test)
  (:import-from #:cl-mcp/tests/suite-judge-test)
  (:import-from #:cl-mcp/tests/spec-inspection-test)
  (:import-from #:cl-mcp/tests/tools/spec-response-builders-test)
  (:import-from #:cl-mcp/tests/tools/spec-response-builders-scenarios-test)
  (:import-from #:cl-mcp/tests/spec-tools-test)
  (:import-from #:cl-mcp/tests/spec-integration-test)
  (:import-from #:cl-mcp/tests/spec-discovery-views-test)
  (:import-from #:cl-mcp/tests/spec-input-test)
  (:import-from #:cl-mcp/tests/spec-around-test)
  (:import-from #:cl-mcp/tests/spec-batch-test)
  (:import-from #:cl-mcp/tests/lisp-macroexpand-test)
  (:import-from #:cl-mcp/tests/source-snapshot-test))

(in-package #:cl-mcp/tests)

(defparameter *process-tier-suites*
  '("cl-mcp/tests/pool-test"
    "cl-mcp/tests/worker-leaked-thread-test"
    "cl-mcp/tests/pool-ownership-test"
    "cl-mcp/tests/session-sources-test"
    "cl-mcp/tests/debugger-boundary-worker-test"
    "cl-mcp/tests/debugger-stdio-test"
    "cl-mcp/tests/spec-worker-test"
    "cl-mcp/tests/extension-wire-test"
    "cl-mcp/tests/startup-profile-test"
    "cl-mcp/tests/spec-workflow-wire-test"
    "cl-mcp/tests/pool-kill-worker-test"
    "cl-mcp/tests/pool-startup-latency-test"
    "cl-mcp/tests/concurrency-test"
    "cl-mcp/tests/http-test"
    "cl-mcp/tests/pool-init-config-test"
    "cl-mcp/tests/worker-test"
    "cl-mcp/tests/lisp-macroexpand-worker-test"
    "cl-mcp/tests/clos-describe-integration-test"
    "cl-mcp/tests/tcp-test"
    "cl-mcp/tests/cancel-test"
    "cl-mcp/tests/test-runner-deadline-test"
    "cl-mcp/tests/test-runner/batch-test"
    "cl-mcp/tests/clean-tests-test"
    "cl-mcp/tests/worker-fasl-cache-test"
    "cl-mcp/tests/coalton-reader-test"
    "cl-mcp/tests/coalton-edit-test"
    "cl-mcp/tests/coalton-search-test"
    "cl-mcp/tests/coalton-instances-test")
  "Suites that start worker processes or network servers, or wait out real
deadlines.  Together they take most of a full run (about twelve of fourteen
minutes, measured 2026-10-03), so the quick tier leaves them out.

They are deliberately NOT in this system's :import-from list: run-tests on
cl-mcp/tests runs the suites that list names, so keeping these out of it is
what makes that run the quick tier too.  The test-op below still loads and
compiles them in every tier, so a compile error in one is caught either way,
and runs them in the full tier. The Coalton suites run in that tier with
CL_MCP_TEST_COALTON=1. Running a suite by name runs it independently.

A new suite that spawns workers or servers goes here instead of into the
:import-from list.")

(defun %full-process-tier-suites ()
  "Select the full tier's process suites, with Coalton when explicitly requested."
  (if (equal (uiop:getenv "CL_MCP_TEST_COALTON") "1")
      (progn
        (asdf:load-system "coalton/library")
        *process-tier-suites*)
      (remove-if (lambda (suite) (uiop:string-prefix-p "cl-mcp/tests/coalton-" suite))
                 *process-tier-suites*)))

(defun test-tier ()
  "Return :FULL when CL_MCP_TEST_TIER is \"full\" (any case), else :QUICK.

Quick is the default for development. CI runs the standard full tier.
In the full tier, CL_MCP_TEST_COALTON=1 adds the optional Coalton process suites."
  (let ((value (uiop:getenv "CL_MCP_TEST_TIER")))
    (if (and value (string-equal value "full")) :full :quick)))

(defparameter *pool-part-suites*
  '("cl-mcp/tests/pool-test"
    "cl-mcp/tests/worker-leaked-thread-test"
    "cl-mcp/tests/pool-ownership-test"
    "cl-mcp/tests/pool-kill-worker-test"
    "cl-mcp/tests/pool-startup-latency-test"
    "cl-mcp/tests/concurrency-test"
    "cl-mcp/tests/pool-init-config-test")
  "The suites of a full run's `pool' part, about half of its time (measured
2026-12-27).  Only the balance between CI's two jobs depends on this list: a
suite it does not name runs in the `rest' part.")

(defparameter *coalton-gated-suites*
  '("cl-mcp/tests/project-scaffold-test")
  "Suites outside cl-mcp/tests/coalton-* with tests that run only while
CL_MCP_TEST_COALTON is 1.  The `coalton' part runs these and coalton-*.  Name a
suite here when it gains such a test: otherwise no pull request runs that test,
only the coalton job on main.")

(defun test-part ()
  "Return the part of the full tier CL_MCP_TEST_PART asks for.

  :ALL      unset, empty or \"all\": every suite.
  :POOL     \"pool\": *POOL-PART-SUITES*.
  :REST     \"rest\": every other suite.
  :COALTON  \"coalton\": the suites with tests that need Coalton.

Any other value is an error, so that a misspelt part cannot pass for a run."
  (let ((value (uiop:getenv "CL_MCP_TEST_PART")))
    (cond ((or (null value) (string= value "") (string-equal value "all")) :all)
          ((string-equal value "pool") :pool)
          ((string-equal value "rest") :rest)
          ((string-equal value "coalton") :coalton)
          (t (error "CL_MCP_TEST_PART must be pool, rest, coalton or all, not ~S." value)))))

(defun suites-of-part (part suites)
  "Return the members of SUITES that PART, a value of TEST-PART, runs.
:POOL and :REST divide SUITES between them.  Signal an error when SUITES lacks a
suite that *POOL-PART-SUITES* or *COALTON-GATED-SUITES* names: one renamed only
elsewhere would leave its part unnoticed."
  (let ((unknown (set-difference (append *pool-part-suites* *coalton-gated-suites*)
                                 suites :test #'string=)))
    (when unknown
      (error "The parts of the full tier name suites it does not have: ~{~A~^, ~}" unknown)))
  (flet ((poolp (suite)
           (member suite *pool-part-suites* :test #'string=))
         (coaltonp (suite)
           (or (uiop:string-prefix-p "cl-mcp/tests/coalton-" suite)
               (member suite *coalton-gated-suites* :test #'string=))))
    (ecase part
      (:all suites)
      (:pool (remove-if-not #'poolp suites))
      (:rest (remove-if #'poolp suites))
      (:coalton (remove-if-not #'coaltonp suites)))))

(defun check-test-part (tier part)
  "Signal an error when PART cannot be run in TIER, or without Coalton."
  (when (and (not (eq part :all)) (not (eq tier :full)))
    (error "CL_MCP_TEST_PART divides the full tier: set CL_MCP_TEST_TIER=full too."))
  (when (and (eq part :coalton)
             (not (equal (uiop:getenv "CL_MCP_TEST_COALTON") "1")))
    (error "CL_MCP_TEST_PART=coalton needs CL_MCP_TEST_COALTON=1.")))

(defmethod asdf:perform :after ((op asdf:test-op) (system (eql (asdf:find-system :cl-mcp/tests))))
  (let ((quick (remove-if-not
                (lambda (dep)
                  (and (stringp dep)
                       (uiop:string-prefix-p "cl-mcp/tests/" dep)))
                (asdf:system-depends-on system)))
        (missing (remove-if (lambda (suite) (asdf:find-system suite nil))
                            *process-tier-suites*))
        (tier (test-tier))
        (part (test-part)))
    (check-test-part tier part)
    ;; A renamed or removed suite would otherwise drop out of the full tier
    ;; without a word.
    (when missing
      (error "*PROCESS-TIER-SUITES* names suites ASDF cannot find: ~{~A~^, ~}" missing))
    ;; Loaded, and so compiled, in both tiers: a compile error in one of them
    ;; is caught by a quick run too.
    (dolist (suite *process-tier-suites*)
      (asdf:load-system suite))
    ;; Both tiers say what they run before and after the run, so that a partial
    ;; run does not read as a whole one, and on *ERROR-OUTPUT*: the rove command
    ;; discards *STANDARD-OUTPUT* while tests run.
    (flet ((run (suites notice)
             (funcall notice)
             (prog1 (rove:run suites)
               (funcall notice))))
      (let ((passed
              (if (eq tier :full)
                  (let* ((all (append quick (%full-process-tier-suites)))
                         (suites (suites-of-part part all)))
                    (run suites
                         (lambda ()
                           (format *error-output* "~&;; Full tier, part ~(~A~): ~D of ~D suites.~%"
                                   part (length suites) (length all)))))
                  (run quick
                       (lambda ()
                         (format *error-output* "~&;; Quick tier: ~D of ~D suites; the ~D that ~
                                    start worker processes or servers were skipped.~%;; CI uses ~
                                    CL_MCP_TEST_TIER=full for the standard full tier.~%;; Add ~
                                    CL_MCP_TEST_COALTON=1 to include the Coalton process suites.~%"
                                 (length quick)
                                 (+ (length quick) (length *process-tier-suites*))
                                 (length *process-tier-suites*)))))))
        (unless passed
          (error "Rove reported failures in the ~(~A~) test tier for ~A."
                 tier (asdf:component-name system)))))))
