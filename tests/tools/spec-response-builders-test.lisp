;;;; tests/tools/spec-response-builders-test.lisp
;;;;
;;;; The cl-spec tool responses, checked for the two things that actually
;;;; reach a client: the structured fields, and the content text.  An MCP
;;;; client renders only content[].text, so anything a caller must not miss --
;;;; a zero-property selection, a timeout, a definition mismatch -- has to be
;;;; in the text as well as in the payload.

(defpackage #:cl-mcp/tests/tools/spec-response-builders-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:yason
                #:false)
  (:import-from #:cl-mcp/src/spec-core-record
                #:project-core-record)
  (:import-from #:cl-mcp/src/tools/spec-response-builders
                #:build-spec-list-response
                #:build-spec-symbol-response
                #:build-spec-describe-response
                #:build-spec-check-response
                #:%projection-issue-ht))

(in-package #:cl-mcp/tests/tools/spec-response-builders-test)

(deftest core-schema-is-distinct-from-mcp-schema
  (let* ((metadata '(:schema-version 1 :record-kind :definition :entity-kind :spec
                     :definition-digest "core" :definition-digest-complete t
                     :definition-digest-covers :declaration-and-registered-dependencies
                     :capabilities (:generation :available :shrinking :none
                                    :instrumentation :unavailable)))
         (response (build-spec-describe-response
                    (list :status :ok :kind "spec" :core-schema metadata)))
         (core (gethash "core_schema" response)))
    (ok (equal "1" (gethash "schema_version" response)))
    (ok (hash-table-p core))
    (when core
      (ok (eql 1 (gethash "schema_version" core)))
      (ok (equal "spec" (gethash "entity_kind" core)))
      (ok (equal "core" (gethash "definition_digest" core)))
      (ok (equal "none" (gethash "shrinking" (gethash "capabilities" core)))))))

(defun first-text (response)
  "Pull the text of the first content part out of RESPONSE, or NIL."
  (let ((content (gethash "content" response)))
    (when (and (vectorp content) (plusp (length content)))
      (gethash "text" (aref content 0)))))

(defparameter *environment*
  (list :cl-spec-loaded t :cl-spec-status :ok :cl-spec-version "0.1.0"
        :cl-spec-system-directory "/tmp/cl-spec/"
        :generator-backend "CL-SPEC/SRC/BACKENDS/CHECK-IT:CHECK-IT-BACKEND"
        :backend-available t :registry "#<HASH-TABLE-REGISTRY>"
        :missing nil :lisp "SBCL 2.4.0")
  "A healthy environment plist, shared by the cases that are not about it.")

(defun %symbol-data (package name)
  "Return the symbol plist for PACKAGE and NAME."
  (list :package package :name name
        :qualified (format nil "~A::~A" package name)))

(defun %contract-check-report (&key failure-reason failure-reason-readable
                                    rejected-overcounted (rejected 3)
                                    (effective-trials 27)
                                    (precondition-p t)
                                    (rejection-status :usable))
  "Return a completed contract check report whose single result failed."
  (list :status :completed
        :verified nil
        ;; "contract", the mode %SELECT-NAMED actually emits for a function
        ;; selection -- %SELECTION-NOUN keys on it, and "function" here sent
        ;; every test built on this fixture down the property branch.
        :selection (list :mode "contract" :kind :contract :count 1
                         :selected (list (%symbol-data "PROBE" "WIDEN"))
                         :source "explicit function argument"
                         :coverage "Only the contract named.")
        :results
        (list (list :property (%symbol-data "PROBE" "WIDEN")
                    :kind :contract
                    :status :failed
                    :trials (list :executed 30 :budget 30
                                  :budget-source "requested")
                    :contract (list :rejected rejected
                                    :rejection-status rejection-status
                                    :precondition-p precondition-p
                                    :rejected-measured t
                                    :rejected-overcounted rejected-overcounted
                                    :effective-trials effective-trials
                                    :failure-reason failure-reason
                                    :failure-reason-readable
                                    failure-reason-readable)
                    ;; No :PROFILE: a contract run has none, and production
                    ;; now leaves the key out rather than publishing the
                    ;; :NORMAL that leaks off cl-spec's synthetic property.
                    :seed "7"
                    :counterexample nil
                    :counterexample-status :present
                    :shrunk-counterexample nil
                    :shrink-status :present
                    :definition-match :not-checked))
        :counts (list :selected 1 :passed 0 :failed 1
                      :errored 0 :timed-out 0 :not-run 0)
        :environment *environment*))

(defun %no-precondition-contract (&key effective-trials failure-reason
                                       explanation)
  "Return the :CONTRACT plist a real run of a contract without :PRE produces.

Every contract fixture below carries one, and that is the point.  A result
built without it sends %FORMAT-CONTRACT down its early return, so the whole
eight-branch rejection CASE, the broken-half line and the return-value line
are unreachable -- and a test asserting that some string is absent from the
text passes because a third of the renderer never ran, not because the
renderer is right.  %CONTRACT-PLIST (SRC/SPEC-ADAPTER-REPORT.LISP) fills these
keys on every contract result cl-spec answers for, and a run of the fixture
contracts in TESTS/FIXTURES/SPEC-FIXTURE-CONTRACTS.LISP -- none of which
declares a :PRE -- reports exactly this :NO-PRECONDITION status."
  (list :rejected 0
        :rejection-status :no-precondition
        :precondition-p nil
        :rejected-measured t
        :rejected-overcounted nil
        :effective-trials effective-trials
        :failure-reason failure-reason
        :failure-reason-readable t
        :explanation explanation
        :explanation-complete (when explanation t)
        :explanation-omitted-chars (when explanation 0)))

(defun %contract-check-report-with-cases ()
  "Return a completed contract report whose second declared case was never
reached.

Measured shape: cl-spec's CASE-RUN-REPORT records every declared case, so a
run that exercises only one of two marks the other :NEVER-CALLED rather than
omitting it -- the same shape TESTS/SPEC-CORE-RECORD-TEST.LISP's own
*PASSING-RESULT* fixture uses."
  (let* ((record
           (list :schema-version 1 :record-kind :result
                 :entity-kind :function-spec
                 :definition-digest "digest-remaining-balance"
                 :definition-digest-complete t
                 :definition-digest-covers
                 :declaration-and-registered-dependencies
                 :capabilities (list :generation :available :shrinking
                                     :available :instrumentation :unavailable)
                 :name 'remaining-balance :status :passed :trials 2 :budget 2
                 :rejected 0 :seed 1 :profile :normal :options nil
                 :counterexample nil :shrunk-counterexample nil
                 :shrunk-outcome nil :shrink-report :not-collected
                 :generation-report :not-collected
                 :failure-phase nil :failure-reason nil
                 :case-report
                 (list :selection :exclusive :unit :normal-trials
                       :declared-cases '(:sufficient-funds :insufficient-funds)
                       :cases
                       (list (list :name :sufficient-funds :documentation nil
                                   :called 2 :passed 2 :failed 0 :error 0)
                             (list :name :insufficient-funds :documentation nil
                                   :called 0 :passed 0 :failed 0 :error 0))
                       :case-selection-errors 0 :capture-errors 0
                       :never-called '(:insufficient-funds))
                 :failure nil :shrunk-failure nil :elapsed 0.01))
         (core-record (project-core-record record :result-data
                                            :expected-record-kind :result)))
    (list :status :completed
          :verified nil
          :selection
          (list :mode "contract" :kind :contract :count 1
                :selected (list (%symbol-data "PROBE" "REMAINING-BALANCE"))
                :source "explicit function argument"
                :coverage "Only the contract named.")
          :results
          (list (list :property (%symbol-data "PROBE" "REMAINING-BALANCE")
                      :kind :contract
                      :status :passed
                      :trials (list :executed 2 :budget 2
                                    :budget-source "requested")
                      :contract (%no-precondition-contract :effective-trials 2)
                      :seed "1"
                      :declares-cases t
                      :core-record core-record))
          :counts (list :selected 1 :passed 1 :failed 0
                        :errored 0 :timed-out 0 :not-run 0)
          :environment *environment*)))

(defun %state-post-check-report ()
  "Return a completed contract report whose target returned and left state
wrong.

Measured shape: a real cl-spec checkout's SRC/FUNCTION-SPEC.LISP records
:STATE-STATUS :VIOLATION on a failed state-post, never :VIOLATED, and
CAPTURE-EVIDENCE's :VALUES is an array of tagged availability records
(:NAME N :AVAILABILITY :COLLECTED :VALUE V) / (... :UNAVAILABLE :REASON ...
:TYPE ...).  The
shrink-report's :STATE-RESTORATION-UNAVAILABLE termination and its
:CANDIDATES 0 come from SRC/BACKENDS/CHECK-IT.LISP's shrink suppression for a
state-observing contract.  The outer result's :SHRINK-STATUS :NONE stands for
what a reading made without the record would have reported -- exactly the
contradiction this task exists to stop."
  (let* ((record
           (list :schema-version 1 :record-kind :result
                 :entity-kind :function-spec
                 :definition-digest "digest-withdraw-without-recording"
                 :definition-digest-complete t
                 :definition-digest-covers
                 :declaration-and-registered-dependencies
                 :capabilities (list :generation :available :shrinking
                                     :available :instrumentation :unavailable)
                 :name 'withdraw-without-recording! :status :failed
                 :trials 1 :budget 1 :rejected 0 :seed 1 :profile :normal
                 :options nil :counterexample nil :shrunk-counterexample nil
                 :shrunk-outcome nil
                 :shrink-report (list :candidates 0 :budget 200 :termination
                                       :state-restoration-unavailable)
                 :generation-report :not-collected
                 :failure-phase :state-post
                 :failure-reason :state-postcondition
                 :case-report
                 (list :selection :exclusive :unit :normal-trials
                       :declared-cases '(:sufficient-funds)
                       :cases (list (list :name :sufficient-funds
                                          :documentation nil :called 1
                                          :passed 0 :failed 1 :error 0))
                       :case-selection-errors 0 :capture-errors 0
                       :never-called nil)
                 :failure
                 (list :arguments (list 100 30) :status :failed
                       :reason :state-postcondition
                       :signature (list :case :sufficient-funds
                                        :state-postcondition 0)
                       :explanation
                       (list :kind :state-postcondition
                             :function 'withdraw-without-recording!
                             :case :sufficient-funds :index 0
                             :form '(= (purse-balance purse)
                                     (- balance-before amount)))
                       :outcome (list :kind :returned :values '(100))
                       :value 100 :case :sufficient-funds
                       :condition-report nil
                       :state
                       (list :capture
                             (list :status :completed
                                   :declared '(balance-before id-before)
                                   :values
                                   (list (list :name 'balance-before
                                               :availability :collected
                                               :value 100)
                                         (list :name 'id-before
                                               :availability :collected
                                               :value 7))
                                   :error nil)
                             :state-post
                             (list :status :violation :reason nil
                                   :case :sufficient-funds :index 0
                                   :form '(= (purse-balance purse)
                                           (- balance-before amount))
                                   :condition-type nil)))
                 :shrunk-failure nil :elapsed 0.02))
         (core-record (project-core-record record :result-data
                                            :expected-record-kind :result)))
    (list :status :completed
          :verified nil
          :selection
          (list :mode "contract" :kind :contract :count 1
                :selected (list (%symbol-data "PROBE"
                                              "WITHDRAW-WITHOUT-RECORDING!"))
                :source "explicit function argument"
                :coverage "Only the contract named.")
          :results
          (list (list :property (%symbol-data "PROBE"
                                              "WITHDRAW-WITHOUT-RECORDING!")
                      :kind :contract
                      :status :failed
                      :trials (list :executed 1 :budget 1
                                    :budget-source "requested")
                      :contract (%no-precondition-contract
                                 :effective-trials 1
                                 :failure-reason :state-postcondition
                                 :explanation "(:KIND :STATE-POSTCONDITION ...)")
                      :seed "1"
                      :shrink-status :none
                      :declares-cases t
                      :core-record core-record))
          :counts (list :selected 1 :passed 0 :failed 1
                        :errored 0 :timed-out 0 :not-run 0)
          :environment *environment*)))

(defun %generation-exhausted-check-report ()
  "Return a completed contract report whose generation budget ran out.

Measured shape: a real cl-spec checkout's SRC/GENERATION-REQUEST.LISP's
GENERATION-REQUEST-REPORT and SRC/BACKENDS/CHECK-IT.LISP's generation-
exhaustion branch, whose outcome carries :FAILURE-PHASE :GENERATION,
:FAILURE-REASON :GENERATION-BUDGET-EXHAUSTED and no :FAILURE observation at
all -- the target was never called, so there is nothing here to blame on it."
  (let* ((record
           (list :schema-version 1 :record-kind :result
                 :entity-kind :function-spec
                 :definition-digest "digest-magnitude-of-impossible"
                 :definition-digest-complete t
                 :definition-digest-covers
                 :declaration-and-registered-dependencies
                 :capabilities (list :generation :available :shrinking
                                     :unknown :instrumentation :unavailable)
                 :name 'magnitude-of-impossible :status :error
                 :trials 0 :budget 50 :rejected 0 :seed 1 :profile :normal
                 :options nil :counterexample nil :shrunk-counterexample nil
                 :shrunk-outcome nil :shrink-report :not-collected
                 :generation-report
                 (list :scope :request :unit :bounded-filter-source-call
                       :policy :and-single-source-v1 :budget 50000
                       :budget-source :default :default-coefficient 1000
                       :requested-values 50 :generated-values 0
                       :attempts 50000 :rejections 50000
                       :phases
                       (list :generation
                             (list :attempts 50000 :rejections 50000)
                             :shrinking (list :attempts 0 :rejections 0))
                       :termination :budget-exhausted
                       :exhaustion-phase :generation :exhausted-at nil)
                 :failure-phase :generation
                 :failure-reason :generation-budget-exhausted
                 :case-report :not-collected
                 :failure nil :shrunk-failure nil :elapsed 0.9))
         (core-record (project-core-record record :result-data
                                            :expected-record-kind :result)))
    (list :status :incomplete
          :verified nil
          :verification-gaps '(:generation-incomplete :input-coverage-unmeasured)
          :selection
          (list :mode "contract" :kind :contract :count 1
                :selected (list (%symbol-data "PROBE"
                                              "MAGNITUDE-OF-IMPOSSIBLE"))
                :source "explicit function argument"
                :coverage "Only the contract named.")
          :results
          (list (list :property (%symbol-data "PROBE"
                                              "MAGNITUDE-OF-IMPOSSIBLE")
                      :kind :contract
                      :status :error
                      :trials (list :executed 0 :budget 50
                                    :budget-source "requested")
                      ;; A real run of MAGNITUDE-OF-IMPOSSIBLE carries this,
                      ;; and carrying it is what makes the assertions below
                      ;; about the text mean anything: without it
                      ;; %FORMAT-CONTRACT returns before writing a line.
                      :contract (%no-precondition-contract
                                 :effective-trials 0
                                 :failure-reason :generation-budget-exhausted)
                      :core-record core-record))
          :counts (list :selected 1 :passed 0 :failed 0
                        :errored 1 :timed-out 0 :not-run 0)
          :environment *environment*)))

(defun %property-check-report-with-not-collected-outcome ()
  "Return a completed property report whose observation records no target
outcome.

Measured shape: TESTS/SPEC-CORE-RECORD-TEST.LISP's
A-NOT-COLLECTED-OUTCOME-DOES-NOT-CRASH-THE-WALK, confirmed there against a
real cl-spec run of CL-MCP/TESTS/FIXTURES/SPEC-FIXTURE::CLAMP-IS-WRONG-ON-
PURPOSE: an ordinary property's failing observation carries a bare :OUTCOME
:NOT-COLLECTED, cl-spec's own answer for \"the target was never classified\"
-- not evidence that the property body did not run."
  (let* ((record
           (list :schema-version 1 :record-kind :result :entity-kind :property
                 :definition-digest "digest-clamp-is-wrong-on-purpose"
                 :definition-digest-complete t
                 :definition-digest-covers
                 :declaration-and-registered-dependencies
                 :capabilities (list :generation :available :shrinking
                                     :available :instrumentation :unavailable)
                 :name 'clamp-is-wrong-on-purpose :status :failed
                 :trials 4 :budget 20 :rejected 0 :seed 1 :profile :normal
                 :options nil :counterexample nil :shrunk-counterexample nil
                 :shrunk-outcome nil :shrink-report :not-collected
                 :generation-report :not-collected
                 :failure-phase nil :failure-reason :predicate-false
                 :case-report :not-collected
                 :failure
                 (list :arguments '(4) :status :failed
                       :reason :predicate-false
                       :signature '(:property-false) :explanation nil
                       :outcome :not-collected :value nil :case nil
                       :condition-report nil)
                 :shrunk-failure nil :elapsed 0.01))
         (core-record (project-core-record record :result-data
                                            :expected-record-kind :result)))
    (list :status :completed
          :verified nil
          :selection
          (list :mode "explicit" :kind :property :count 1
                :selected (list (%symbol-data "PROBE"
                                              "CLAMP-IS-WRONG-ON-PURPOSE"))
                :source "explicit property argument"
                :coverage "Only the property named.")
          :results
          (list (list :property (%symbol-data "PROBE"
                                              "CLAMP-IS-WRONG-ON-PURPOSE")
                      :kind :property
                      :status :failed
                      :trials (list :executed 4 :budget 20
                                    :budget-source "profile default")
                      :seed "1"
                      :core-record core-record))
          :counts (list :selected 1 :passed 0 :failed 1
                        :errored 0 :timed-out 0 :not-run 0)
          :environment *environment*)))

(defun %case-selection-check-report ()
  "Return a completed contract report whose case selection was ambiguous, so
the target was never called.

Measured shape: a real cl-spec checkout's SRC/FUNCTION-SPEC.LISP
FUNCTION-CASE-SELECT signals :AMBIGUOUS-CASE when more than one case's guard
matches -- exactly TESTS/FIXTURES/SPEC-FIXTURE-CONTRACTS.LISP's
OVERLAPPING-BALANCE contract with equal :BALANCE/:AMOUNT args, the scenario
Task 10's REAL-CASE-SELECTION-ERROR-DOES-NOT-BLAME-THE-TARGET exercises for
real.  CASE-SELECTION-ERROR-DATA (SRC/CONDITIONS.LISP) fixes the explanation
shape; OBSERVE-TRIAL never assigns a target outcome for a selection failure,
so OBSERVED-OUTCOME-DATA's answer is the bare :NOT-COLLECTED keyword."
  (let* ((record
           (list :schema-version 1 :record-kind :result
                 :entity-kind :function-spec
                 :definition-digest "digest-overlapping-balance"
                 :definition-digest-complete t
                 :definition-digest-covers
                 :declaration-and-registered-dependencies
                 :capabilities (list :generation :available :shrinking
                                     :available :instrumentation :unavailable)
                 :name 'overlapping-balance :status :error
                 :trials 1 :budget 1 :rejected 0 :seed 1 :profile :normal
                 :options nil :counterexample nil :shrunk-counterexample nil
                 :shrunk-outcome nil :shrink-report :not-collected
                 :generation-report :not-collected
                 :failure-phase :case-selection :failure-reason :contract-error
                 :case-report
                 (list :selection :exclusive :unit :normal-trials
                       :declared-cases '(:at-least :at-most)
                       :cases (list (list :name :at-least :documentation nil
                                          :called 0 :passed 0 :failed 0
                                          :error 0)
                                    (list :name :at-most :documentation nil
                                          :called 0 :passed 0 :failed 0
                                          :error 0))
                       :case-selection-errors 1 :capture-errors 0
                       :never-called '(:at-least :at-most))
                 :failure
                 (list :arguments (list 5 5) :status :error
                       :reason :contract-error
                       :signature (list :case-selection :ambiguous-case)
                       :explanation
                       (list :kind :case-selection-error
                             :case-error :ambiguous-case
                             :function 'overlapping-balance
                             :cases '(:at-least :at-most)
                             :case nil :condition-type nil
                             :condition-report nil)
                       :outcome :not-collected :value nil :case nil
                       :condition-report nil)
                 :shrunk-failure nil :elapsed 0.01))
         (core-record (project-core-record record :result-data
                                            :expected-record-kind :result)))
    (list :status :completed
          :verified nil
          :selection
          (list :mode "contract" :kind :contract :count 1
                :selected (list (%symbol-data "PROBE" "OVERLAPPING-BALANCE"))
                :source "explicit function argument"
                :coverage "Only the contract named.")
          :results
          (list (list :property (%symbol-data "PROBE" "OVERLAPPING-BALANCE")
                      :kind :contract
                      :status :error
                      :trials (list :executed 1 :budget 1
                                    :budget-source "requested")
                      :contract (%no-precondition-contract
                                 :effective-trials 1
                                 :failure-reason :contract-error
                                 :explanation
                                 "(:KIND :CASE-SELECTION-ERROR ...)")
                      :seed "1"
                      :declares-cases t
                      :core-record core-record))
          :counts (list :selected 1 :passed 0 :failed 0
                        :errored 1 :timed-out 0 :not-run 0)
          :environment *environment*)))

(defun %unknown-shrink-termination-check-report ()
  "Return a completed property report whose shrink termination is
:VALIDATION-ERROR.

+SHRINK-TERMINATIONS+ is deliberately open, not a closed enumeration.
:VALIDATION-ERROR is a real cl-spec shrink termination
(SRC/BACKENDS/CHECK-IT.LISP's shrink-custom-arguments, re-validating a
shrunk candidate against the whole spec) that this adapter's wording table
does not carry, on purpose -- this exercises the \"printed as itself\"
fallback rather than a table hit."
  (let* ((record
           (list :schema-version 1 :record-kind :result :entity-kind :property
                 :definition-digest "digest-shrink-unknown-termination"
                 :definition-digest-complete t
                 :definition-digest-covers
                 :declaration-and-registered-dependencies
                 :capabilities (list :generation :available :shrinking
                                     :available :instrumentation :unavailable)
                 :name 'clamp-is-wrong-on-purpose :status :failed
                 :trials 3 :budget 20 :rejected 0 :seed 1 :profile :normal
                 :options nil :counterexample nil :shrunk-counterexample nil
                 :shrunk-outcome nil
                 :shrink-report (list :candidates 2 :budget 50
                                       :termination :validation-error)
                 :generation-report :not-collected
                 :failure-phase nil :failure-reason :predicate-false
                 :case-report :not-collected
                 :failure
                 (list :arguments '(4) :status :failed
                       :reason :predicate-false
                       :signature '(:property-false) :explanation nil
                       :outcome :not-collected :value nil :case nil
                       :condition-report nil)
                 :shrunk-failure nil :elapsed 0.01))
         (core-record (project-core-record record :result-data
                                            :expected-record-kind :result)))
    (list :status :completed
          :verified nil
          :selection
          (list :mode "explicit" :kind :property :count 1
                :selected (list (%symbol-data "PROBE"
                                              "CLAMP-IS-WRONG-ON-PURPOSE"))
                :source "explicit property argument"
                :coverage "Only the property named.")
          :results
          (list (list :property (%symbol-data "PROBE"
                                              "CLAMP-IS-WRONG-ON-PURPOSE")
                      :kind :property
                      :status :failed
                      :trials (list :executed 3 :budget 20
                                    :budget-source "profile default")
                      :seed "1"
                      :core-record core-record))
          :counts (list :selected 1 :passed 0 :failed 1
                        :errored 0 :timed-out 0 :not-run 0)
          :environment *environment*)))

(defun %signals-with-state-post-check-report ()
  "Return a completed contract report whose :SIGNALS case signalled correctly
and whose :STATE-POST clause still failed.

Measured shape: cl-spec's DSL explicitly allows a :SIGNALS case to carry a
:STATE-POST clause (SRC/DSL.LISP: \"a :state-post is a separate clause and is
allowed here\"), and CLASSIFY-TARGET-OUTCOME (SRC/FUNCTION-SPEC.LISP) passes
a matched :SIGNALS case through to CLASSIFY-STATE-POST the same as a
:RETURNS case.  OBSERVED-OUTCOME-DATA's outcome for that trial is therefore
(:KIND :SIGNALED ...), never :RETURNED -- the case this adapter's
failure-phase gloss must not contradict."
  (let* ((record
           (list :schema-version 1 :record-kind :result
                 :entity-kind :function-spec
                 :definition-digest "digest-withdraw-with-audit"
                 :definition-digest-complete t
                 :definition-digest-covers
                 :declaration-and-registered-dependencies
                 :capabilities (list :generation :available :shrinking
                                     :available :instrumentation :unavailable)
                 :name 'withdraw-with-audit! :status :failed
                 :trials 1 :budget 1 :rejected 0 :seed 1 :profile :normal
                 :options nil :counterexample nil :shrunk-counterexample nil
                 :shrunk-outcome nil
                 :shrink-report (list :candidates 0 :budget 200 :termination
                                       :state-restoration-unavailable)
                 :generation-report :not-collected
                 :failure-phase :state-post
                 :failure-reason :state-postcondition
                 :case-report
                 (list :selection :exclusive :unit :normal-trials
                       :declared-cases '(:insufficient-funds)
                       :cases (list (list :name :insufficient-funds
                                          :documentation nil :called 1
                                          :passed 0 :failed 1 :error 0))
                       :case-selection-errors 0 :capture-errors 0
                       :never-called nil)
                 :failure
                 (list :arguments (list 100 200) :status :failed
                       :reason :state-postcondition
                       :signature (list :case :insufficient-funds
                                        :state-postcondition 0)
                       :explanation
                       (list :kind :state-postcondition
                             :function 'withdraw-with-audit!
                             :case :insufficient-funds :index 0
                             :form '(= audit-count (1+ audit-count-before)))
                       :outcome (list :kind :signaled
                                      :condition-type 'insufficient-funds
                                      :condition-report
                                      "Cannot withdraw 200 from 100.")
                       :value nil :case :insufficient-funds
                       :condition-report nil
                       :state
                       (list :capture
                             (list :status :completed
                                   :declared '(audit-count-before)
                                   :values (list (list :name 'audit-count-before
                                                       :availability :collected
                                                       :value 3))
                                   :error nil)
                             :state-post
                             (list :status :violation :reason nil
                                   :case :insufficient-funds :index 0
                                   :form '(= audit-count
                                           (1+ audit-count-before))
                                   :condition-type nil)))
                 :shrunk-failure nil :elapsed 0.02))
         (core-record (project-core-record record :result-data
                                            :expected-record-kind :result)))
    (list :status :completed
          :verified nil
          :selection
          (list :mode "contract" :kind :contract :count 1
                :selected (list (%symbol-data "PROBE"
                                              "WITHDRAW-WITH-AUDIT!"))
                :source "explicit function argument"
                :coverage "Only the contract named.")
          :results
          (list (list :property (%symbol-data "PROBE" "WITHDRAW-WITH-AUDIT!")
                      :kind :contract
                      :status :failed
                      :trials (list :executed 1 :budget 1
                                    :budget-source "requested")
                      :contract (%no-precondition-contract
                                 :effective-trials 1
                                 :failure-reason :state-postcondition
                                 :explanation "(:KIND :STATE-POSTCONDITION ...)")
                      :seed "1"
                      :declares-cases t
                      :core-record core-record))
          :counts (list :selected 1 :passed 0 :failed 1
                        :errored 0 :timed-out 0 :not-run 0)
          :environment *environment*)))

(defun %shrink-exhausted-check-report ()
  "Return a completed contract report whose generation budget ran out while
the shrinker was searching.

Measured shape: cl-spec's SRC/GENERATION-REQUEST.LISP records
:EXHAUSTION-PHASE :SHRINKING when the request-owned budget is denied during
shrinking, and GENERATION-REPORT-P requires ATTEMPTS = BUDGET and the two
phase counts to sum to the totals, which these do.  The run still returns its
original failure -- SRC/BACKENDS/CHECK-IT.LISP catches that exhaustion and
falls through to the ordinary failing return -- so the finding stands and only
the reduction is unfinished.  That is the one distinction this fixture exists
for: an exhaustion in the generation phase means nothing was learned about the
code, and an exhaustion in the shrinking phase means the opposite."
  (let* ((record
           (list :schema-version 1 :record-kind :result
                 :entity-kind :function-spec
                 :definition-digest "digest-grow-by-nothing"
                 :definition-digest-complete t
                 :definition-digest-covers
                 :declaration-and-registered-dependencies
                 :capabilities (list :generation :available :shrinking
                                     :available :instrumentation :unavailable)
                 :name 'grow-by-nothing :status :failed
                 :trials 1 :budget 30 :rejected 0 :seed 1 :profile :normal
                 :options nil :counterexample '(value 37)
                 :shrunk-counterexample nil
                 :shrunk-outcome :none :shrink-report :not-collected
                 :generation-report
                 (list :scope :request :unit :bounded-filter-source-call
                       :policy :and-single-source-v1 :budget 5000
                       :budget-source :default :default-coefficient 1000
                       :requested-values 30 :generated-values 3
                       :attempts 5000 :rejections 4900
                       :phases
                       (list :generation
                             (list :attempts 1000 :rejections 900)
                             :shrinking (list :attempts 4000 :rejections 4000))
                       :termination :budget-exhausted
                       :exhaustion-phase :shrinking :exhausted-at nil)
                 :failure-phase nil :failure-reason :postcondition
                 :case-report :not-collected
                 :failure
                 (list :arguments '(37) :status :failed
                       :reason :postcondition
                       ;; The shape FAILURE-SIGNATURE builds for an ordinary
                       ;; postcondition failure
                       ;; (cl-spec/src/function-spec.lisp:1335): three
                       ;; elements under a :RETURN-VALUE head, and the third
                       ;; is the explanation, not failure-shape data.
                       :signature (list :return-value :postcondition
                                        (list :post-form 0))
                       :explanation (list :post-form 0)
                       :outcome (list :kind :returned :values '(37))
                       :value 37 :case nil :condition-report nil)
                 :shrunk-failure nil :elapsed 0.4))
         (core-record (project-core-record record :result-data
                                            :expected-record-kind :result)))
    (list :status :completed
          :verified nil
          :selection
          (list :mode "contract" :kind :contract :count 1
                :selected (list (%symbol-data "PROBE" "GROW-BY-NOTHING"))
                :source "explicit function argument"
                :coverage "Only the contract named.")
          :results
          (list (list :property (%symbol-data "PROBE" "GROW-BY-NOTHING")
                      :kind :contract
                      :status :failed
                      :trials (list :executed 1 :budget 30
                                    :budget-source "cl-spec result")
                      :contract (%no-precondition-contract
                                 :effective-trials 1
                                 :failure-reason :postcondition)
                      :seed "1"
                      :counterexample (list (list :variable
                                                  (%symbol-data "PROBE" "VALUE")
                                                  :value (list :printed "37")))
                      :counterexample-status :present
                      :shrunk-counterexample nil
                      :shrink-status :none
                      :core-record core-record))
          :counts (list :selected 1 :passed 0 :failed 1
                        :errored 0 :timed-out 0 :not-run 0)
          :environment *environment*)))

(defun %circular-value-check-report (value)
  "Return a contract report whose target returned VALUE and captured it too.

VALUE stands for anything the code under test can hand back.  cl-spec's
SNAPSHOT-VALUE (cl-spec/src/execution.lisp:138-139) is documented to copy
conses and arrays \"preserving cycles and sharing\", so whatever the target
returned reaches :OUTCOME's :VALUES and CAPTURE-EVIDENCE's :VALUES with its
structure intact -- a circular value included."
  (let* ((record
           (list :schema-version 1 :record-kind :result
                 :entity-kind :function-spec
                 :definition-digest "digest-returns-a-ring"
                 :definition-digest-complete t
                 :definition-digest-covers
                 :declaration-and-registered-dependencies
                 :capabilities (list :generation :available :shrinking
                                     :available :instrumentation :unavailable)
                 :name 'returns-a-ring :status :failed
                 :trials 1 :budget 1 :rejected 0 :seed 1 :profile :normal
                 :options nil :counterexample nil :shrunk-counterexample nil
                 :shrunk-outcome nil
                 :shrink-report (list :candidates 0 :budget 200 :termination
                                      :state-restoration-unavailable)
                 :generation-report :not-collected
                 :failure-phase :state-post
                 :failure-reason :state-postcondition
                 :case-report :not-collected
                 :failure
                 (list :arguments (list 1) :status :failed
                       :reason :state-postcondition
                       :signature (list :state-postcondition 0)
                       :explanation (list :kind :state-postcondition
                                          :function 'returns-a-ring
                                          :case nil :index 0 :form '(ringp x))
                       :outcome (list :kind :returned :values (list value))
                       :value nil :case nil :condition-report nil
                       :state
                       (list :capture
                             (list :status :completed
                                   :declared '(ring)
                                   :values (list (list :name 'ring
                                                       :availability :collected
                                                       :value value))
                                   :error nil)
                             :state-post
                             (list :status :violation :reason nil :case nil
                                   :index 0 :form '(ringp x)
                                   :condition-type nil)))
                 :shrunk-failure nil :elapsed 0.01))
         (core-record (project-core-record record :result-data
                                            :expected-record-kind :result)))
    (list :status :completed
          :verified nil
          :selection
          (list :mode "contract" :kind :contract :count 1
                :selected (list (%symbol-data "PROBE" "RETURNS-A-RING"))
                :source "explicit function argument"
                :coverage "Only the contract named.")
          :results
          (list (list :property (%symbol-data "PROBE" "RETURNS-A-RING")
                      :kind :contract
                      :status :failed
                      :trials (list :executed 1 :budget 1
                                    :budget-source "requested")
                      :contract (%no-precondition-contract
                                 :effective-trials 1
                                 :failure-reason :state-postcondition)
                      :seed "1"
                      :shrink-status :none
                      :core-record core-record))
          :counts (list :selected 1 :passed 0 :failed 1
                        :errored 0 :timed-out 0 :not-run 0)
          :environment *environment*)))

(deftest not-loaded-response-says-what-to-load
  (testing "the cl-spec-not-loaded answer is actionable in the text itself"
    (let* ((response (build-spec-symbol-response
                      (list :status :cl-spec-not-loaded
                            :message "cl-spec is not loaded ... load-system ..."
                            :environment (list :cl-spec-loaded nil
                                               :cl-spec-status :not-loaded
                                               :lisp "SBCL 2.4.0"))))
           (text (first-text response)))
      (ok (string= "cl-spec-not-loaded" (gethash "status" response)))
      (ok (search "load-system" text)))))

(deftest symbol-response-lists-properties-in-text
  (testing "the property names reach the text, not only the payload"
    (let* ((response (build-spec-symbol-response
                      (list :status :ok
                            :symbol (%symbol-data "PROBE" "ADD")
                            :runtime (list :type "function" :arglist "(A B)"
                                           :documentation nil
                                           :source-file "probe.lisp"
                                           :source-line 42)
                            :registry (list :spec nil :function-spec nil
                                            :property nil
                                            :properties-about
                                            (list (%symbol-data "PROBE"
                                                                "ADD-COMMUTES")))
                            :properties
                            (list (list :name (%symbol-data "PROBE" "ADD-COMMUTES")
                                        :kind :commutativity
                                        :tags (list :math)
                                        :documentation "Addition commutes."
                                        :definition-digest "a41f9c2b7d0e5518"
                                        :body-forms 1 :body-omitted t
                                        :shrink-enabled t))
                            :nothing-registered nil
                            :notes (list (concatenate
                                          'string
                                          "properties_about lists direct "
                                          "(:about ...) registrations only"))
                            :environment *environment*)))
           (text (first-text response)))
      (ok (string= "ok" (gethash "status" response)))
      (ok (search "PROBE::ADD-COMMUTES" text))
      (ok (search "commutativity" text))
      (ok (search "a41f9c2b7d0e5518" text))
      (testing "and the omission of the body is stated"
        (ok (search "spec-describe" text)))
      (testing "the payload keeps package and name apart"
        (ok (string= "PROBE" (gethash "package" (gethash "symbol" response))))
        (ok (string= "ADD" (gethash "name" (gethash "symbol" response))))))))

(deftest symbol-response-nothing-registered
  (testing "an empty registry answer says it is not a clean bill of health"
    (let* ((response (build-spec-symbol-response
                      (list :status :ok
                            :symbol (%symbol-data "PROBE" "HELPER")
                            :runtime nil
                            :runtime-unavailable-reason "not fbound"
                            :registry (list :spec nil :function-spec nil
                                            :property nil :properties-about nil)
                            :properties nil
                            :nothing-registered t
                            :environment *environment*)))
           (text (first-text response)))
      (ok (eq t (gethash "nothing_registered" response)))
      (ok (search "Nothing is registered" text))
      (ok (search "not evidence" text)))))

(deftest check-response-zero-properties-warns-in-text
  (testing "a zero selection is loud in the text, not only in a status field"
    (let* ((response (build-spec-check-response
                      (list :status :no-properties
                            :verified nil
                            :selection (list :mode "about"
                                             :requested (list :symbol (%symbol-data
                                                                       "PROBE" "HELPER"))
                                             :selected nil :count 0
                                             :source "cl-spec:semantic-data -> :properties-about"
                                             :coverage "Direct (:about ...) registrations only.")
                            :results nil
                            :counts (list :selected 0 :passed 0 :failed 0
                                          :errored 0 :timed-out 0 :not-run 0)
                            :message (concatenate
                                      'string
                                      "0 properties selected -- this is "
                                      "NOT a successful verification.")
                            :environment *environment*)))
           (text (first-text response)))
      (ok (string= "no-properties" (gethash "status" response)))
      (ok (eq yason:false (gethash "verified" response)))
      (ok (search "NO PROPERTIES" text))
      (ok (search "NOT a successful verification" text)))))

(deftest check-response-failure-shows-both-counterexamples
  (testing "original and shrunk arguments both reach the text"
    (let* ((response (build-spec-check-response
                      (list :status :completed
                            :verified nil
                            :selection (list :mode "explicit"
                                             :selected (list (%symbol-data
                                                              "PROBE" "ADD-IS-WRONG"))
                                             :count 1
                                             :source "explicit property argument"
                                             :coverage "Only the property named.")
                            :results
                            (list (list :property (%symbol-data "PROBE" "ADD-IS-WRONG")
                                        :status :failed
                                        :trials (list :executed 1 :budget 100
                                                      :budget-source "backend-default")
                                        :seed "3963993791726803706"
                                        :profile :normal
                                        :counterexample
                                        (list (list :variable (%symbol-data "PROBE" "A")
                                                    :value (list :printed "68"
                                                                 :printed-complete t
                                                                 :omitted-chars 0
                                                                 :type "integer"
                                                                 :object-id nil)))
                                        :shrunk-counterexample
                                        (list (list :variable (%symbol-data "PROBE" "A")
                                                    :value (list :printed "0"
                                                                 :printed-complete t
                                                                 :omitted-chars 0
                                                                 :type "integer"
                                                                 :object-id nil)))
                                        :counterexample-status :present
                                        :shrink-status :present
                                        :shrink-note "Backend-searched reduction."
                                        :definition-digest "a41f9c2b7d0e5518"
                                        :definition-digest-complete t
                                        :definition-match :not-checked))
                            :counts (list :selected 1 :passed 0 :failed 1
                                          :errored 0 :timed-out 0 :not-run 0)
                            :profile :normal :timeout-seconds 60
                            :thread-leaked nil :elapsed 0.02
                            :reproduction-faithful :not-checked
                            :environment *environment*)))
           (text (first-text response)))
      (ok (search "FAILED" text))
      (ok (search "A = 68" text))
      (ok (search "A = 0" text))
      (ok (search "3963993791726803706" text))
      (testing "and the replay call is spelled out"
        (ok (search "spec-check" text))
        (ok (search "expect_definition_digest" text)))
      (testing "seed stays a string in the payload"
        (let ((result (aref (gethash "results" response) 0)))
          (ok (stringp (gethash "seed" result))))))))

(deftest check-response-timeout-is-not-a-pass
  (testing "a timeout is named in the text and never counted as passing"
    (let* ((response (build-spec-check-response
                      (list :status :incomplete
                            :verified nil
                            :selection (list :mode "explicit" :count 1
                                             :selected (list (%symbol-data
                                                              "PROBE" "SLOW"))
                                             :source "explicit property argument"
                                             :coverage "Only the property named.")
                            :results
                            (list (list :property (%symbol-data "PROBE" "SLOW")
                                        :status :timeout
                                        :timeout-seconds 0.3
                                        :thread-leaked t
                                        :counterexample-status :unavailable
                                        :counterexample-unavailable-reason
                                        "the run did not reach a verdict within its deadline"
                                        :shrink-status :unavailable
                                        :trials (list :budget 100
                                                      :budget-source "backend-default")
                                        :message "could not be stopped ... pool-kill-worker ..."))
                            :counts (list :selected 1 :passed 0 :failed 0
                                          :errored 0 :timed-out 1 :not-run 0)
                            :thread-leaked t
                            :worker-reuse :unsafe
                            :worker-reuse-message
                            "still executing ... use pool-kill-worker ..."
                            :verification-gaps (list :timeout)
                            :environment *environment*)))
           (text (first-text response)))
      (ok (string= "incomplete" (gethash "status" response)))
      (ok (eq yason:false (gethash "verified" response)))
      (ok (search "TIMEOUT" (string-upcase text)))
      (ok (search "pool-kill-worker" text))
      (testing "and the headline separates it from a falsified property"
        (ok (search "NOT VERIFIED" text))
        (ok (not (search "FAILED" text)))))))

(deftest check-response-headline-says-when-a-contract-was-not-run
  (testing "a passing :about selection that left a contract unrun says so up front"
    ;; Without this the first line of a run over a broken function reads
    ;; "✓ VERIFIED": the properties do hold, and the note saying the contract
    ;; was never executed sits several lines below a reader who has already
    ;; stopped.
    (let* ((response (build-spec-check-response
                      (list :status :completed
                            :verified t
                            :selection (list :mode "about" :count 1
                                             :selected (list (%symbol-data "PROBE" "GOOD"))
                                             :contract-not-run (%symbol-data "PROBE" "CLAMP")
                                             :source "cl-spec:semantic-data -> :properties-about"
                                             :coverage "Direct (:about ...) registrations only.")
                            :results
                            (list (list :property (%symbol-data "PROBE" "GOOD")
                                        :status :passed
                                        :trials (list :executed 100 :budget 100
                                                      :budget-source "backend-default")
                                        :seed "111" :profile :normal
                                        :definition-match :not-checked))
                            :counts (list :selected 1 :passed 1 :failed 0
                                          :errored 0 :timed-out 0 :not-run 0)
                            :environment *environment*)))
           (text (first-text response))
           (headline (subseq text 0 (or (position #\Newline text) (length text)))))
      (ok (search "VERIFIED" headline))
      (ok (search "properties only" headline))
      (ok (search "NOT run" headline))
      (testing "and a consumer reading the payload gets the name, not prose"
        (ok (string= "PROBE::CLAMP"
                     (gethash "qualified"
                              (gethash "contract_not_run"
                                       (gethash "selection" response))))))))
  (testing "a selection with no contract behind it keeps the bare headline"
    (let* ((response (build-spec-check-response
                      (list :status :completed
                            :verified t
                            :selection (list :mode "about" :count 1
                                             :selected (list (%symbol-data "PROBE" "GOOD"))
                                             :source "cl-spec:semantic-data -> :properties-about"
                                             :coverage "Direct (:about ...) registrations only.")
                            :results
                            (list (list :property (%symbol-data "PROBE" "GOOD")
                                        :status :passed
                                        :trials (list :executed 100 :budget 100
                                                      :budget-source "backend-default")
                                        :seed "111" :profile :normal
                                        :definition-match :not-checked))
                            :counts (list :selected 1 :passed 1 :failed 0
                                          :errored 0 :timed-out 0 :not-run 0)
                            :environment *environment*)))
           (text (first-text response))
           (headline (subseq text 0 (or (position #\Newline text) (length text)))))
      (ok (search "VERIFIED" headline))
      (ok (not (search "properties only" headline))))))

(deftest check-response-replays-the-failure-not-the-first-run
  (testing "the replay line names the property that did not pass"
    (let* ((response (build-spec-check-response
                      (list :status :completed
                            :verified nil
                            :selection (list :mode "about" :count 2
                                             :selected (list (%symbol-data "PROBE" "GOOD")
                                                             (%symbol-data "PROBE" "BAD"))
                                             :source "cl-spec:semantic-data -> :properties-about"
                                             :coverage "Direct (:about ...) registrations only.")
                            :results
                            (list (list :property (%symbol-data "PROBE" "GOOD")
                                        :status :passed
                                        :trials (list :executed 100 :budget 100
                                                      :budget-source "backend-default")
                                        :seed "111" :profile :normal
                                        :definition-digest "aaaaaaaaaaaaaaaa"
                                        :definition-match :not-checked)
                                  (list :property (%symbol-data "PROBE" "BAD")
                                        :status :failed
                                        :trials (list :executed 3 :budget 100
                                                      :budget-source "backend-default")
                                        :seed "222" :profile :normal
                                        :definition-digest "bbbbbbbbbbbbbbbb"
                                        :definition-match :not-checked))
                            :counts (list :selected 2 :passed 1 :failed 1
                                          :errored 0 :timed-out 0 :not-run 0)
                            :environment *environment*)))
           (text (first-text response)))
      (ok (search "property=PROBE::BAD" text))
      (ok (search "seed=222" text))
      (testing "and not the one that already holds"
        (ok (not (search "seed=111" text)))))))

(deftest check-response-distinguishes-empty-from-unavailable
  (testing "a zero-argument failure and a timeout do not read the same"
    (let* ((response (build-spec-check-response
                      (list :status :incomplete
                            :verified nil
                            :selection (list :mode "about" :count 2
                                             :selected nil
                                             :source "cl-spec:semantic-data -> :properties-about"
                                             :coverage "Direct (:about ...) registrations only.")
                            :results
                            (list (list :property (%symbol-data "PROBE" "NO-ARGS")
                                        :status :failed
                                        :trials (list :executed 1 :budget 100)
                                        :seed "7" :profile :normal
                                        :counterexample nil
                                        :counterexample-status :present
                                        :shrunk-counterexample nil
                                        :shrink-status :present
                                        :definition-match :not-checked)
                                  (list :property (%symbol-data "PROBE" "SLOW")
                                        :status :timeout
                                        :trials (list :budget 100)
                                        :counterexample nil
                                        :counterexample-status :unavailable
                                        :counterexample-unavailable-reason
                                        "the run did not reach a verdict within its deadline"
                                        :shrunk-counterexample nil
                                        :shrink-status :unavailable
                                        :definition-match :not-checked))
                            :counts (list :selected 2 :passed 0 :failed 1
                                          :errored 0 :timed-out 1 :not-run 0)
                            :worker-reuse :unknown
                            :worker-reuse-message "state unknown; replace the worker"
                            :verification-gaps (list :timeout
                                                     :rejection-counts-unmeasured)
                            :environment *environment*)))
           (text (first-text response))
           (results (gethash "results" response)))
      (testing "the empty counterexample is reported as present, not missing"
        (ok (string= "present" (gethash "counterexample_status" (aref results 0))))
        (ok (search "generates no arguments" text)))
      (testing "the timeout says why there is nothing to show"
        (ok (string= "unavailable"
                     (gethash "counterexample_status" (aref results 1))))
        (ok (search "UNAVAILABLE" text)))
      (testing "the worker is not silently assumed reusable"
        (ok (string= "unknown" (gethash "worker_reuse" response)))
        (ok (search "worker_reuse: unknown" text)))
      (testing "and the gaps are named"
        (ok (search "rejection-counts-unmeasured" text))))))

(deftest check-response-carries-a-schema-version
  (testing "every response names the version of the shape it is in"
    (let ((response (build-spec-check-response
                     (list :status :no-properties :verified nil
                           :selection (list :mode "about" :count 0
                                            :source "s" :coverage "c")
                           :results nil
                           :counts (list :selected 0 :passed 0 :failed 0
                                         :errored 0 :timed-out 0 :not-run 0)
                           :message "0 properties selected"
                           :environment *environment*))))
      (ok (stringp (gethash "schema_version" response))))))

(deftest value-response-separates-complete-from-restorable
  (testing "complete text is not the same claim as readable-back text"
    (let* ((response (build-spec-check-response
                      (list :status :completed :verified nil
                            :selection (list :mode "explicit" :count 1
                                             :source "s" :coverage "c")
                            :results
                            (list (list :property (%symbol-data "PROBE" "P")
                                        :status :failed
                                        :trials (list :executed 1 :budget 100)
                                        :counterexample-status :present
                                        :counterexample
                                        (list (list :variable (%symbol-data "PROBE" "OBJ")
                                                    :value (list :printed "#<THING {1004}>"
                                                                 :printed-complete t
                                                                 :omitted-chars 0
                                                                 :restorable nil
                                                                 :print-level 12
                                                                 :print-length 200
                                                                 :type "thing"
                                                                 :object-id "o-abc-7")))
                                        :shrink-status :none
                                        :definition-match :not-checked))
                            :counts (list :selected 1 :passed 0 :failed 1
                                          :errored 0 :timed-out 0 :not-run 0)
                            :environment *environment*)))
           (value (gethash "value"
                           (aref (gethash "counterexample"
                                          (aref (gethash "results" response) 0))
                                 0))))
      (ok (eq t (gethash "printed_complete" value)))
      (ok (eq yason:false (gethash "restorable" value)))
      (ok (= 12 (gethash "print_level" value)))
      (ok (equal "o-abc-7" (gethash "object_id" value))))))

(deftest check-response-renders-every-status-in-the-tally
  (testing "a status with no field of its own still reaches the summary line"
    (let* ((response (build-spec-check-response
                      (list :status :incomplete :verified nil
                            :selection (list :mode "explicit" :count 1
                                             :source "s" :coverage "c")
                            :results
                            (list (list :property (%symbol-data "PROBE" "P")
                                        :status :generator-error
                                        :trials (list :budget 100)
                                        :counterexample-status :unavailable
                                        :shrink-status :unavailable
                                        :definition-match :not-checked))
                            :counts (list :selected 1 :passed 0 :failed 0
                                          :errored 0 :timed-out 0 :not-run 0
                                          :other 1
                                          :by-status '((:generator-error . 1)))
                            :environment *environment*)))
           (text (first-text response))
           (counts (gethash "counts" response)))
      (ok (= 1 (gethash "other" counts)))
      (ok (= 1 (gethash "generator-error" (gethash "by_status" counts))))
      (testing "and the text does not say zero of everything"
        (ok (search "1 generator-error" text))
        (ok (not (search "0 errored" text)))))))

(deftest check-response-not-checked-is-not-unfaithful
  (testing "an absent reproduction verdict is not-checked"
    (let ((response (build-spec-check-response
                     (list :status :completed :verified t
                           :selection (list :mode "explicit" :count 1
                                            :source "s" :coverage "c")
                           :results
                           (list (list :property (%symbol-data "PROBE" "P")
                                       :status :passed
                                       :trials (list :executed 100 :budget 100)
                                       :counterexample-status :not-applicable
                                       :shrink-status :not-applicable
                                       :definition-match :not-checked))
                           :counts (list :selected 1 :passed 1 :failed 0
                                         :errored 0 :timed-out 0 :not-run 0
                                         :other 0 :by-status '((:passed . 1)))
                           :environment *environment*))))
      (ok (string= "not-checked" (gethash "reproduction_faithful" response)))))
  (testing "an unreadable digest is unknown, and a real disagreement unfaithful"
    (flet ((faithful (value)
             (gethash "reproduction_faithful"
                      (build-spec-check-response
                       (list :status :completed :verified nil
                             :selection (list :mode "explicit" :count 1
                                              :source "s" :coverage "c")
                             :results nil
                             :counts (list :selected 0 :passed 0 :failed 0
                                           :errored 0 :timed-out 0 :not-run 0
                                           :other 0 :by-status nil)
                             :reproduction-faithful value
                             :environment *environment*)))))
      (ok (string= "unknown" (faithful :unknown)))
      (ok (string= "unfaithful" (faithful :false)))
      (ok (string= "faithful" (faithful :true))))))

(deftest value-response-carries-no-truncation-note
  (testing "the printed value is the value, not the sink's commentary"
    (let* ((response (build-spec-check-response
                      (list :status :completed :verified nil
                            :selection (list :mode "explicit" :count 1
                                             :source "s" :coverage "c")
                            :results
                            (list (list :property (%symbol-data "PROBE" "P")
                                        :status :failed
                                        :trials (list :executed 1 :budget 100)
                                        :counterexample-status :present
                                        :counterexample
                                        (list (list :variable (%symbol-data "PROBE" "V")
                                                    :value (list :printed "(1 2 3"
                                                                 :printed-complete nil
                                                                 :omitted-chars 900
                                                                 :restorable nil
                                                                 :print-level 12
                                                                 :print-length 200
                                                                 :type "cons"
                                                                 :object-id "o-abc-3")))
                                        :shrink-status :none
                                        :definition-match :not-checked))
                            :counts (list :selected 1 :passed 0 :failed 1
                                          :errored 0 :timed-out 0 :not-run 0
                                          :other 0 :by-status '((:failed . 1)))
                            :environment *environment*)))
           (text (first-text response)))
      (ok (search "V = (1 2 3" text))
      (testing "the whole value sits on the counterexample line"
        (let* ((start (search "counterexample:" text))
               (end (or (position #\Newline text :start start) (length text)))
               (line (subseq text start end)))
          (ok (search "V = (1 2 3" line)))))))

(deftest describe-response-renders-the-spec-tree
  (testing "kind=spec shows the normalized IR tree the description promises"
    ;; The tree was reaching the payload and not the text, which for a client
    ;; that renders only content[].text is the same as not existing.
    (let* ((response (build-spec-describe-response
                      (list :status :ok :kind "spec"
                            :name (%symbol-data "PROBE" "SMALL-INT")
                            :spec (list :kind :and
                                        :name (%symbol-data "PROBE" "SMALL-INT")
                                        :children
                                        (list (list :kind :type :type "INTEGER")
                                              (list :kind :range :min "0"
                                                    :max "100")))
                            :source-form "(AND INTEGER (RANGE 0 100))"
                            :source-form-complete t
                            :source-form-omitted-chars 0
                            :environment *environment*)))
           (text (first-text response)))
      (ok (search "normalized IR tree" text))
      (ok (search "and" text))
      (ok (search "INTEGER" text))
      (ok (search "[0, 100]" text)))))

(deftest describe-response-shows-tags-trials-and-shrinking
  (testing "the facts the profile error message points at are actually shown"
    ;; %RESOLVE-PROFILE tells a caller to look at the property's trials table
    ;; "see spec-describe", so spec-describe has to show it rather than leave
    ;; it to whether the raw source form survived max_chars.
    (let* ((response (build-spec-describe-response
                      (list :status :ok :kind "property"
                            :name (%symbol-data "PROBE" "P")
                            :property-kind :invariant
                            :tags (list :bounds :demo)
                            :trials-table "(:NORMAL 200 :SMOKE 10)"
                            :shrink-enabled nil
                            :targets nil :arguments nil
                            :body "((= 1 1))" :body-complete t
                            :body-omitted-chars 0
                            :environment *environment*)))
           (text (first-text response)))
      (ok (search "tags: BOUNDS, DEMO" text))
      (ok (search ":NORMAL 200 :SMOKE 10" text))
      (testing "and shrinking says which of the two it is"
        (ok (search "shrinking: disabled" text))))))

(deftest describe-response-does-not-claim-a-file-that-is-nil
  (testing "a REPL definition is not reported as defined in NIL"
    (let* ((response (build-spec-describe-response
                      (list :status :ok :kind "property"
                            :name (%symbol-data "PROBE" "P")
                            :property-kind :invariant
                            :targets nil :arguments nil
                            :body "((= 1 1))" :body-complete t
                            :body-omitted-chars 0
                            :source-location (list :file nil :package "PROBE")
                            :environment *environment*)))
           (text (first-text response)))
      (ok (not (search "defined in NIL" text)))
      (ok (search "defined at a REPL, in package PROBE" text)))))

(deftest describe-response-marks-truncation
  (testing "a cut body says so in the text"
    (let* ((response (build-spec-describe-response
                      (list :status :ok :kind "property"
                            :name (%symbol-data "PROBE" "ADD-COMMUTES")
                            :property-kind :commutativity
                            :tags nil :targets nil :documentation nil
                            :arguments nil
                            :body "((= (ADD" :body-complete nil
                            :body-omitted-chars 31
                            :source-form "(DEFPROPERTY" :source-form-complete nil
                            :source-form-omitted-chars 40
                            :definition-digest "a41f9c2b7d0e5518"
                            :environment *environment*)))
           (text (first-text response)))
      (ok (eq yason:false (gethash "body_complete" response)))
      (ok (search "truncated" text))
      (ok (search "31" text)))))

(deftest describe-response-marks-a-cut-precondition
  (testing "a truncated :pre or :post says so, like the body does"
    ;; A silently cut :PRE is worse than a cut body: a reader takes the clause
    ;; for the whole condition and concludes the contract admits inputs it
    ;; refuses.
    (let* ((response (build-spec-describe-response
                      (list :status :ok :kind "function-spec"
                            :name (%symbol-data "PROBE" "TRANSFER")
                            :documentation nil :arguments nil :returns nil
                            :preconditions "(AND (PLUSP AMOUNT)"
                            :preconditions-complete nil
                            :preconditions-omitted-chars 62
                            :postconditions "(> RESULT"
                            :postconditions-complete nil
                            :postconditions-omitted-chars 17
                            :source-form "(DEFSPEC-FUNCTION" :source-form-complete t
                            :definition-digest "a41f9c2b7d0e5518"
                            :environment *environment*)))
           (text (first-text response)))
      (ok (eq yason:false (gethash "preconditions_complete" response)))
      (ok (= 62 (gethash "preconditions_omitted_chars" response)))
      (ok (= 17 (gethash "postconditions_omitted_chars" response)))
      (ok (search "62 more characters" text))
      (ok (search "17 more characters" text)))))

(deftest describe-response-renders-an-argument-spec-in-full
  (testing "an argument's own bounds, values and class reach the text"
    ;; The arguments block used to print the node's kind and recurse into its
    ;; children, so everything that says what the input actually admits was
    ;; dropped -- the half spec-describe kind=function-spec exists for.
    (let* ((response (build-spec-describe-response
                      (list :status :ok :kind "function-spec"
                            :name (%symbol-data "PROBE" "BUCKET")
                            :documentation nil
                            :arguments
                            (list (list :variable (%symbol-data "PROBE" "V")
                                        :spec (list :kind :range :min "0"
                                                    :max "100"
                                                    :base-type "INTEGER"))
                                  (list :variable (%symbol-data "PROBE" "LO")
                                        :spec (list :kind :member
                                                    :values "(1 2 3)"))
                                  (list :variable (%symbol-data "PROBE" "ACC")
                                        :spec
                                        (list :kind :class
                                              :class-name
                                              (%symbol-data "PROBE" "ACCOUNT"))))
                            :returns nil
                            :source-form "(DEFSPEC-FUNCTION" :source-form-complete t
                            :environment *environment*)))
           (text (first-text response)))
      (ok (search "V : range [0, 100]  base: INTEGER" text))
      (ok (search "LO : member  values: (1 2 3)" text))
      (testing "and a class prints its name, not SYMBOL-DATA's plist"
        (ok (search "ACC : class PROBE::ACCOUNT" text))
        (ok (not (search "QUALIFIED" text))))))
  (testing "a contract with no :pre claims nothing about its completeness"
    (let ((response (build-spec-describe-response
                     (list :status :ok :kind "function-spec"
                           :name (%symbol-data "PROBE" "WIDEN")
                           :documentation nil :arguments nil :returns nil
                           :preconditions nil
                           :preconditions-complete :not-applicable
                           :source-form "(DEFSPEC-FUNCTION"
                           :source-form-complete t
                           :environment *environment*))))
      (ok (null (gethash "preconditions" response)))
      (ok (null (gethash "preconditions_complete" response))))))

(deftest list-response-omits-a-kind-that-was-not-requested
  (testing "the header names only what was counted"
    (flet ((text-for (kind specs properties)
             (first-text
              (build-spec-list-response
               (list :status :ok :kind kind
                     :specs (when specs (list (%symbol-data "PROBE" "S")))
                     :properties nil
                     :counts (list :specs specs :properties properties)
                     :truncated nil :limit 200
                     :filters (list :tag-resolved :not-requested)
                     :coverage "coverage note"
                     :environment *environment*)))))
      (let ((properties-only (text-for "properties" nil 3)))
        (ok (search "3 properties" properties-only))
        (ok (not (search "spec" (subseq properties-only 0
                                        (position #\Newline properties-only))))))
      (let ((specs-only (text-for "specs" 2 nil)))
        (ok (search "2 specs" specs-only))
        (ok (not (search "propert" (subseq specs-only 0
                                           (position #\Newline specs-only))))))
      (testing "while a requested kind that matched nothing still says zero"
        (let ((both (text-for "both" 0 0)))
          (ok (search "0 specs" both))
          (ok (search "0 properties" both))))))
  (testing "the payload leaves an uncounted kind null rather than zero"
    (let* ((response (build-spec-list-response
                      (list :status :ok :kind "properties"
                            :specs nil :properties nil
                            :counts (list :specs nil :properties 0)
                            :truncated nil :limit 200
                            :filters (list :tag-resolved :not-requested)
                            :coverage "coverage note"
                            :environment *environment*)))
           (counts (gethash "counts" response)))
      (ok (null (gethash "specs" counts)))
      (ok (eql 0 (gethash "properties" counts))))))

(deftest list-response-says-whether-the-tag-narrowed-anything
  (flet ((header (kind &key (tag-filterable t))
           (first-text
            (build-spec-list-response
             (list :status :ok :kind kind
                   :specs (list (%symbol-data "PROBE" "SMALL-INT"))
                   :properties nil :function-specs nil
                   :specs-listable t :properties-listable t
                   :function-specs-listable t
                   :tag-filterable tag-filterable
                   :counts (list :specs 1)
                   ;; TAG-APPLIED as LIST-REPORT computes it: the kind lists
                   ;; properties, this cl-spec can enumerate them, and it can
                   ;; filter by tag.
                   :filters (list :tag "critical" :tag-resolved t
                                  :tag-applied
                                  (and (member kind '("properties" "both")
                                               :test #'equal)
                                       tag-filterable
                                       t))
                   :coverage "everything registered here"
                   :environment *environment*)))))
    (testing "a kind that lists no properties says the tag was not applied"
      ;; "1 spec  tagged critical" asserts a filter that narrowed nothing:
      ;; LIST-REPORT never offers the tag to the spec or contract listings.
      (let ((text (header "specs")))
        (ok (search "was NOT applied" text))
        (ok (not (search "tagged critical" text)))))
    (testing "a properties listing says it plainly"
      (let ((text (header "properties")))
        (ok (search "tagged critical" text))
        (ok (not (search "was NOT applied" text)))
        (ok (not (search "(properties only)" text)))))
    (testing "and a mixed listing says which half it narrowed"
      (let ((text (header "both")))
        (ok (search "tagged critical (properties only)" text))))
    (testing "while a cl-spec that cannot filter by tag says that instead"
      ;; Keyed on properties_listable, this printed "tagged critical" over a
      ;; listing the tag never touched -- read as "no property carries it".
      (let ((text (header "properties" :tag-filterable nil)))
        (ok (search "was NOT applied" text))
        (ok (search "properties-with-tag" text))
        (ok (not (search "tagged critical" text)))))))

(deftest check-response-unsupported-reaches-the-text
  (testing "a contract cl-spec cannot run says so where a client can see it"
    ;; The report carries a message and no selection, results or counts.  Read
    ;; as a report of a run it renders "Selected NIL properties via NIL" and
    ;; the one thing the caller needs -- why nothing could be executed --
    ;; never reaches content[].text.
    (let* ((response (build-spec-check-response
                      (list :status :unsupported
                            :verified nil
                            :message
                            (concatenate 'string
                                         "the cl-spec loaded here does not "
                                         "export check-function, so a "
                                         "contract cannot be executed.")
                            :environment *environment*)))
           (text (first-text response)))
      (ok (string= "unsupported" (gethash "status" response)))
      (ok (eq yason:false (gethash "verified" response)))
      (ok (search "check-function" text))
      (ok (not (search "Selected" text))))))

(deftest check-response-does-not-invent-non-determinism
  (testing "an unreadable failure reason is not a finding about the function"
    ;; NIL reaches the renderer from two opposite places: cl-spec saying the
    ;; counterexample would not reproduce, and this adapter never having had a
    ;; reader to ask.  Printing the first for both accuses the caller's code.
    (let ((text (first-text
                 (build-spec-check-response
                  (%contract-check-report :failure-reason nil
                                          :failure-reason-readable nil)))))
      (ok (search "could not be read" text))
      (ok (not (search "not deterministic" text)))))
  (testing "but cl-spec's own silence still is one"
    (let ((text (first-text
                 (build-spec-check-response
                  (%contract-check-report :failure-reason nil
                                          :failure-reason-readable t)))))
      (ok (search "not deterministic" text))))
  (testing "and a reason that was read is printed as itself"
    (let* ((response (build-spec-check-response
                      (%contract-check-report :failure-reason :return-spec
                                              :failure-reason-readable t)))
           (contract (gethash "contract" (aref (gethash "results" response) 0))))
      (ok (search "broken half: return-spec" (first-text response)))
      (ok (string= "return-spec" (gethash "failure_reason" contract)))
      (ok (eq t (gethash "failure_reason_readable" contract))))))

(deftest check-response-never-reports-a-negative-call-count
  (testing "more refusals than trials is said, not subtracted"
    ;; cl-spec stops counting refusals at the first failure it recognizes, but
    ;; a target that SIGNALS unwinds past that point with the counter running
    ;; and shrinking keeps feeding it.  Measured at 3 runs in 8 against such a
    ;; contract -- one of them 1 trial and 2 rejections, which printed as "the
    ;; function was called -1 times".
    (let* ((response (build-spec-check-response
                      (%contract-check-report :rejected 2
                                              :effective-trials nil
                                              :rejection-status :overcounted
                                              :rejected-overcounted t
                                              :failure-reason :condition
                                              :failure-reason-readable t)))
           (contract (gethash "contract" (aref (gethash "results" response) 0)))
           (text (first-text response)))
      (ok (eq t (gethash "rejected_overcounted" contract)))
      (ok (search "more refusals than trials" text))
      (ok (not (search "-1" text)))
      (ok (not (search "called 0 time" text)))
      (testing "and the JSON withholds the figure rather than saying zero"
        ;; 0 is itself the claim the text refuses to make.
        (ok (null (gethash "effective_trials" contract))))
      (testing "while the line calls a contract a contract"
        (ok (search "Selected 1 contract" text))
        (ok (not (search "Selected 1 property" text))))
      (testing "and prints no profile, which a contract run does not have"
        (ok (not (search "profile:" text))))))
  (testing "and an ordinary count still reads as one"
    (let ((text (first-text
                 (build-spec-check-response
                  (%contract-check-report :failure-reason :return-spec
                                          :failure-reason-readable t)))))
      (ok (search "called 27 times" text))
      (ok (not (search "more refusals than trials" text))))))

(deftest check-response-does-not-invent-a-precondition
  (testing "a contract with no :pre is not described as refusing inputs"
    ;; "0 of them refused by :pre" tells the reader a precondition exists.
    ;; On a contract written with :args, :returns and :post and no :pre, that
    ;; is a clause the author never wrote -- and the tool then advises raising
    ;; trials on the strength of a number that cannot mean anything.
    (let* ((response (build-spec-check-response
                      (%contract-check-report :precondition-p nil
                                              :rejection-status :no-precondition
                                              :rejected 0
                                              :effective-trials 30
                                              :failure-reason :postcondition
                                              :failure-reason-readable t)))
           (contract (gethash "contract" (aref (gethash "results" response) 0)))
           (text (first-text response)))
      (ok (eq yason:false (gethash "has_precondition" contract)))
      (ok (search "no :pre" text))
      (ok (not (search "refused by :pre" text)))))
  (testing "while one that has a :pre still reports its refusals"
    (let ((text (first-text
                 (build-spec-check-response
                  (%contract-check-report :failure-reason :return-spec
                                          :failure-reason-readable t)))))
      (ok (search "refused by :pre" text))
      (ok (not (search "no :pre" text))))))

(defun %digest-check-report (faithful &key properties-not-run (match faithful))
  "Return a passing contract report whose reproduction verdict is FAITHFUL.

PROPERTIES-NOT-RUN adds a coverage gap, so a case can ask whether the two
qualifiers displace one another.  MATCH is the result's own verdict, which is
FAITHFUL except where the two differ: a call answers :UNKNOWN both for a digest
that could not be read and for a run that never reached a comparison, and only
the result says which."
  (list :status :completed
        :verified t
        :selection (list* :mode "contract" :kind :contract :count 1
                          :selected (list (%symbol-data "PROBE" "WIDEN"))
                          :source "explicit function argument"
                          :coverage "Only the contract named."
                          :properties-not-run-read t
                          (when properties-not-run
                            (list :properties-not-run
                                  (list (%symbol-data "PROBE" "WIDEN-IS-WIDE")))))
        :results
        (list (list :property (%symbol-data "PROBE" "WIDEN")
                    :kind :contract
                    :status :passed
                    :trials (list :executed 30 :budget 30
                                  :budget-source "requested")
                    :seed "7"
                    :counterexample-status :not-applicable
                    :shrink-status :not-applicable
                    :definition-match match))
        :counts (list :selected 1 :passed 1 :failed 0
                      :errored 0 :timed-out 0 :not-run 0
                      :other 0 :by-status '((:passed . 1)))
        :reproduction-faithful faithful
        :environment *environment*))

(defun %headline (report)
  "Return the first line of the text REPORT renders to."
  (let ((text (first-text (build-spec-check-response report))))
    (subseq text 0 (or (position #\Newline text) (length text)))))

(deftest check-response-headline-says-when-the-definitions-moved
  (testing "a pass that did not reproduce the named run says so up front"
    ;; EXPECT_DEFINITION_DIGEST is an assertion by the caller: this is still
    ;; the contract I saved.  When it turns out false the run keeps its own
    ;; verdict -- but a bare "✓ VERIFIED" on the first line is read as
    ;; confirmation of the saved one, and the reproduction verdict sits
    ;; several lines under a reader who has already stopped.  The same
    ;; argument the coverage qualifiers are here for.
    (let ((headline (%headline (%digest-check-report :false))))
      (ok (search "VERIFIED" headline))
      (ok (search "definitions moved" headline))))
  (testing "a digest that could not be read is not taken for a match"
    (let ((headline (%headline (%digest-check-report :unknown))))
      (ok (search "VERIFIED" headline))
      (ok (search "could not be read" headline))))
  (testing "and a run that never compared one is not called a disagreement"
    ;; :UNKNOWN covers two different shortfalls.  A digest that could not be
    ;; read was looked at; a timeout, an exhausted budget or a signalling run
    ;; never got that far, and "could not be read" sends the reader to a
    ;; digest that was never the problem.
    (let ((headline (%headline (%digest-check-report :unknown
                                                     :match :not-checked))))
      (ok (search "VERIFIED" headline))
      (ok (search "did not get far enough" headline))
      (ok (not (search "could not be read" headline)))))
  (testing "a match, and a run with no digest to check, keep the bare headline"
    (dolist (value '(:true :not-checked))
      (let ((headline (%headline (%digest-check-report value))))
        (ok (search "VERIFIED" headline))
        (ok (not (search "definitions" headline))))))
  (testing "and it does not displace the coverage qualifier"
    ;; Two different gaps.  One says what was covered, the other says which
    ;; revision covered it, and dropping either to make room for the other
    ;; leaves the headline making a claim the run did not support.
    (let ((headline (%headline (%digest-check-report :false
                                                     :properties-not-run t))))
      (ok (search "contract only" headline))
      (ok (search "definitions moved" headline)))))

(deftest check-response-says-when-the-contract-itself-signalled
  (testing "contract-error is a finding about the contract, not the function"
    ;; CONDITION, POSTCONDITION and RETURN-SPEC all name a half of what was
    ;; claimed about the function.  CONTRACT-ERROR names the contract's own
    ;; code signalling, which is a different accusation -- and printed in the
    ;; same column as the others, the bare word reads as one more way the
    ;; function broke.
    (let ((text (first-text (build-spec-check-response
                             (%contract-check-report
                              :failure-reason :contract-error
                              :failure-reason-readable t)))))
      (ok (search "broken half: contract-error" text))
      (ok (search "contract's own code" text))
      (ok (search "NOT about the function" text))))
  (testing "and a half that really is about the function gets no such gloss"
    (let ((text (first-text (build-spec-check-response
                             (%contract-check-report
                              :failure-reason :postcondition
                              :failure-reason-readable t)))))
      (ok (search "broken half: postcondition" text))
      (ok (not (search "contract's own code" text))))))

(deftest describe-response-carries-cases-in-json-and-text
  (let* ((report
           (list :status :ok :kind "function-spec"
                 :name (%symbol-data "PROBE" "WITHDRAW")
                 :arguments (list (list :variable (%symbol-data "PROBE" "AMOUNT")
                                        :spec (list :kind :type :type "INTEGER")
                                        :kind :key
                                        :supplied-p (%symbol-data "PROBE" "AMOUNT-P")
                                        :keyword :amount))
                 :case-selection :exclusive
                 :cases (list (list :name :sufficient-funds
                                    :documentation "It fits."
                                    :guard "(<= AMOUNT BALANCE)"
                                    :guard-complete t
                                    :outcome :returns
                                    :returns (list :kind :type :type "INTEGER")
                                    :postconditions "(= RESULT 1)"
                                    :postconditions-complete t)
                              (list :name :insufficient-funds
                                    :guard "(> AMOUNT BALANCE)"
                                    :guard-complete t
                                    :outcome :signals
                                    :signals (list :kind :type
                                                   :type "INSUFFICIENT-FUNDS")
                                    :postconditions-complete :not-applicable))
                 :capture (list (list :name (%symbol-data "PROBE" "BALANCE-BEFORE")
                                      :form "(ACCOUNT-BALANCE ACCOUNT)"
                                      :form-complete t))
                 :state-post "(= (ACCOUNT-BALANCE ACCOUNT) 0)"
                 :environment *environment*))
         (response (build-spec-describe-response report))
         (text (first-text response)))
    (testing "the JSON carries the ordered cases"
      (let ((cases (gethash "cases" response)))
        (ok (= 2 (length cases)))
        (ok (equal "sufficient-funds" (gethash "name" (aref cases 0))))
        (ok (equal "returns" (gethash "outcome" (aref cases 0))))
        (ok (equal "signals" (gethash "outcome" (aref cases 1))))))
    (testing "the argument keeps its kind and keyword in JSON"
      (let ((argument (aref (gethash "arguments" response) 0)))
        (ok (equal "key" (gethash "kind" argument)))
        (ok (equal "amount" (gethash "keyword" argument)))
        (ok (equal "AMOUNT-P" (gethash "name" (gethash "supplied_p" argument))))))
    (testing "the text shows them too -- a client renders only this"
      ;; %FORMAT-DESCRIBE-TEXT prints "cases (EXCLUSIVE selection):", naming
      ;; the case-selection mode rather than a bare "cases:" label -- so this
      ;; also confirms :CASE-SELECTION reached the text.
      (ok (search "cases (exclusive selection):" text))
      (ok (search "sufficient-funds" text))
      (ok (search "insufficient-funds" text))
      (ok (search "capture:" text))
      (ok (search "BALANCE-BEFORE" text))
      (ok (search "state-post:" text))
      (ok (search "&key" text)))))

(defun %capture-state-record (values &key (state-post-form
                                           '(= (purse-balance purse) 0)))
  "Return a minimal v1 result whose failure observation captures VALUES.

VALUES is cl-spec's own list of tagged availability records, spliced in
verbatim: these tests are about what cl-mcp does with the record cl-spec
builds, never about a helper's idea of the shape.  STATE-POST-FORM is the
declared form the state-post line renders, so a test can hand it a large or
circular one."
  (list :schema-version 1 :record-kind :result :entity-kind :property
        :definition-digest "abc" :definition-digest-complete t
        :definition-digest-covers :declaration-and-registered-dependencies
        :capabilities '(:generation :available :shrinking :none
                        :instrumentation :unavailable)
        :name 'widen :status :failed :trials 3 :budget 3 :rejected 0
        :seed 7 :profile :normal :options nil :counterexample nil
        :shrunk-counterexample nil :shrunk-outcome nil
        :shrink-report :not-collected :generation-report :not-collected
        :failure-phase :state-post :failure-reason :state-postcondition
        :case-report :not-collected
        :failure
        (list :arguments '(1) :status :failed :reason :state-postcondition
              :signature '(:state-postcondition 0) :explanation nil
              :outcome '(:kind :returned :values (1)) :value 1
              :case nil :condition-report nil
              :state
              (list :capture
                    (list :status :completed
                          :declared (mapcar (lambda (record)
                                              (getf record :name))
                                            values)
                          :values values
                          :error nil)
                    :state-post
                    (list :status :violation :reason nil :case nil :index 0
                          :form state-post-form
                          :condition-type nil)))
        :shrunk-failure nil :elapsed 0.01))

(defun %capture-check-response (values)
  "Return the built spec-check response for a run capturing VALUES."
  (%check-response-for-record (%capture-state-record values)))

(defun %check-response-for-record (record &key (max-chars 2000))
  "Return the built spec-check response for RECORD.

MAX-CHARS is the bound handed to the core-result projection, so a test can
make core_result.data shorter than the text preview beside it."
  (let* ((core-record (project-core-record record :result-data
                                           :expected-record-kind :result
                                           :max-chars max-chars))
         (report (list :status :completed
                       :selection
                       (list :mode "explicit" :count 1
                             :selected (list (%symbol-data "PROBE" "WIDEN"))
                             :source "explicit property argument"
                             :coverage "Only the property named.")
                       :results
                       (list (list :property (%symbol-data "PROBE" "WIDEN")
                                   :kind :contract
                                   :status :failed
                                   :core-record core-record))
                       :counts (list :selected 1 :passed 0 :failed 1
                                     :errored 0 :timed-out 0 :not-run 0)
                       :environment *environment*)))
    (build-spec-check-response report)))

(defun %capture-entries (response)
  "Return the state.capture.values vector of a built check RESPONSE."
  (let* ((result (aref (gethash "results" response) 0))
         (data (gethash "data" (gethash "core_result" result))))
    (gethash "values"
             (gethash "capture"
                      (gethash "state" (gethash "failure" data))))))

(defun %single-capture-entry (values)
  "Return the one JSON capture entry a run capturing VALUES produced."
  (aref (%capture-entries (%capture-check-response values)) 0))

(deftest a-collected-capture-value-crosses-as-application-data
  (testing "a simple collected value keeps its availability and its value"
    (let ((entry (%single-capture-entry
                  (list (list :name 'balance-before
                              :availability :collected
                              :value 100)))))
      (ok (equal "collected" (gethash "availability" entry)))
      (ok (equal "BALANCE-BEFORE" (gethash "name" (gethash "name" entry))))
      (ok (equal "100" (gethash "printed" (gethash "value" entry))))))
  (testing "a collected NIL is a value, not an absent key"
    (let ((entry (%single-capture-entry
                  (list (list :name 'nothing-before
                              :availability :collected
                              :value nil)))))
      (ok (equal "collected" (gethash "availability" entry)))
      (ok (equal "NIL" (gethash "printed" (gethash "value" entry)))))))

(deftest a-collected-value-shaped-like-the-old-marker-is-not-reclassified
  ;; The original P1 review finding, at the public JSON boundary.  cl-spec v1
  ;; reports this as :COLLECTED with the plist under :VALUE, so cl-mcp must
  ;; externalize it as application data.  Reporting it as an unavailable
  ;; object -- or dropping its object id -- is the regression.
  (let* ((entry (%single-capture-entry
                 (list (list :name 'diagnostic-before
                             :availability :collected
                             :value '(:unavailable :reason :opaque-value
                                      :type :hash-table)))))
         (value (gethash "value" entry)))
    (testing "availability stays collected"
      (ok (equal "collected" (gethash "availability" entry)))
      (ok (null (gethash "reason" entry))))
    (testing "the value is the ordinary externalized application value"
      (ok (hash-table-p value))
      (ok (search "UNAVAILABLE" (gethash "printed" value)))
      (ok (equal "cons" (gethash "type" value)))
      (testing "and it keeps its inspectable object id"
        (ok (stringp (gethash "object_id" value)))))))

(deftest an-unavailable-capture-value-claims-no-value-and-no-object-id
  (let* ((entry (%single-capture-entry
                 (list (list :name 'account-before
                             :availability :unavailable
                             :reason :opaque-value
                             :type 'cl-user::account))))
         (type (gethash "type" entry)))
    (testing "availability, reason and type survive"
      (ok (equal "unavailable" (gethash "availability" entry)))
      (ok (equal "opaque-value" (gethash "reason" entry)))
      (ok (equal "ACCOUNT" (gethash "name" type))))
    (testing "there is no value and therefore no object id"
      (ok (null (gethash "value" entry))))))

(deftest a-capture-diagnostic-type-survives-all-three-v1-forms
  (testing "a named type is symbol metadata"
    (let* ((entry (%single-capture-entry
                   (list (list :name 'account-before
                               :availability :unavailable
                               :reason :opaque-value
                               :type 'cl-user::account))))
           (type (gethash "type" entry)))
      (ok (equal "COMMON-LISP-USER" (gethash "package" type)))
      (ok (equal "ACCOUNT" (gethash "name" type)))))
  (testing "an anonymous class is a schema-known object, never externalized"
    (let* ((entry (%single-capture-entry
                   (list (list :name 'x :availability :unavailable
                               :reason :opaque-value
                               :type '(:kind :anonymous-class
                                       :metaclass standard-class)))))
           (type (gethash "type" entry)))
      (ok (hash-table-p type))
      (ok (equal "anonymous-class" (gethash "kind" type)))
      (ok (equal "STANDARD-CLASS"
                 (gethash "name" (gethash "metaclass" type))))
      (ok (null (gethash "object_id" type)))))
  (testing "the :unknown fallback survives as a word"
    (let ((entry (%single-capture-entry
                  (list (list :name 'x :availability :unavailable
                              :reason :opaque-value :type :unknown)))))
      (ok (equal "unknown" (gethash "type" entry))))))

(deftest check-response-marks-an-unavailable-captured-value-without-a-value
  ;; The head of the same run: the projection metadata around the capture
  ;; evidence says nothing was lost, so a missing value reads as cl-spec's
  ;; statement rather than as a truncation.
  (let* ((response (%capture-check-response
                    (list (list :name 'balance :availability :unavailable
                                :reason :opaque-value :type :hash-table))))
         (result (aref (gethash "results" response) 0))
         (core (gethash "core_result" result)))
    (ok (eq t (gethash "complete" (gethash "projection" core))))
    (ok (equalp #() (gethash "unknown_keys" core)))
    (let ((entry (aref (%capture-entries response) 0)))
      (ok (equal "unavailable" (gethash "availability" entry)))
      (ok (equal "opaque-value" (gethash "reason" entry)))
      (ok (equal "hash-table" (gethash "type" entry)))
      (ok (null (gethash "value" entry))))))

(defun %remove-from-plist-once (plist key)
  "Return PLIST without KEY and its value."
  (loop for (indicator value) on plist by #'cddr
        unless (eq indicator key)
          append (list indicator value)))

(deftest a-duplicate-record-key-gives-one-answer-on-both-paths
  ;; cl-spec's records are open plists read with ordinary plist semantics:
  ;; GETF answers the first occurrence.  The compatibility alias and
  ;; core_result.data must say the same thing, so the projection keeps the
  ;; first occurrence and ignores the later one.
  (let* ((record (append (%remove-from-plist-once (%capture-state-record nil)
                                                 :status)
                         '(:status :passed :status :failed)))
         (core-record (project-core-record record :result-data
                                           :expected-record-kind :result))
         (node (getf core-record :data))
         (projected (cdr (assoc "status" (second node) :test #'equal))))
    (testing "the compatibility reader GETF also answers the first occurrence"
      (ok (eq :passed (getf (getf core-record :source) :status))))
    (testing "and core_result.data agrees rather than keeping the last"
      (ok (equal '(:scalar "passed") projected))))
  (testing "a nested schema-known object follows the same rule"
    (let ((entry (%single-capture-entry
                  (list (list :name 'x
                              :availability :unavailable
                              :availability :collected
                              :reason :opaque-value :type :unknown)))))
      (ok (equal "unavailable" (gethash "availability" entry))))))

(deftest projection-issue-json-keeps-exact-and-inexact-apart
  ;; A small truncation is exact; one past %TAIL-UNIT-COUNT's scan cap is a
  ;; lower bound.  The JSON must say which, and false must survive as JSON
  ;; false rather than collapsing into null or an absent key.
  (testing "an exact cut publishes a true flag"
    (let ((table (%projection-issue-ht (list :path '("exclusions")
                                             :reason :length-limit
                                             :omitted-items 3
                                             :omitted-items-exact-p t))))
      (ok (eql 3 (gethash "omitted_items" table)))
      (ok (eq t (gethash "omitted_items_exact" table)))))
  (testing "an inexact cut publishes a false flag, not null"
    (let ((table (%projection-issue-ht (list :path '("exclusions")
                                             :reason :length-limit
                                             :omitted-items 201
                                             :omitted-items-exact-p nil))))
      (ok (eql 201 (gethash "omitted_items" table)))
      (ok (eq yason:false (gethash "omitted_items_exact" table)))
      (ok (eq t (nth-value 1 (gethash "omitted_items_exact" table))))))
  (testing "an issue with no omitted count carries neither key"
    (let ((table (%projection-issue-ht (list :path '("inner")
                                             :reason :depth-limit))))
      (ok (null (nth-value 1 (gethash "omitted_items" table))))
      (ok (null (nth-value 1 (gethash "omitted_items_exact" table)))))))

(deftest the-headline-names-a-case-nobody-reached
  (let* ((report (%contract-check-report-with-cases))
         (text (first-text (build-spec-check-response report)))
         (headline (%headline report)))
    (testing "the per-case evidence line names which case, and how"
      (ok (search "insufficient-funds" text))
      (ok (search "NEVER CALLED" text)))
    (testing "and Step 5's own deliverable -- the headline clause -- carries \
the gap, not only the body a reader may never reach"
      (ok (search "NOT VERIFIED" headline))
      (ok (search "1 declared case never reached: insufficient-funds"
                  headline))
      ;; The forbidden rendering: a clean verdict beside an unreached branch.
      (ok (not (search "✓ VERIFIED" headline))))))

(deftest summary-distinguishes-trials-cases-and-selection
  (let* ((report (%contract-check-report-with-cases))
         (selection (getf report :selection)))
    (setf (getf selection :properties-not-run-read) t
          (getf selection :properties-not-run) (list (%symbol-data "PROBE" "BALANCE-LAW"))
          (getf report :selection) selection
          (getf report :verification-gaps) '(:cases-never-called :properties-not-run
                                             :input-coverage-unmeasured)
          (getf report :detail) "summary")
    (let* ((response (build-spec-check-response report))
           (text (first-text response))
           (row (aref (gethash "results" response) 0))
           (coverage (gethash "case_coverage" row)))
      (ok (equal "summary" (gethash "detail" response)))
      (ok (equal 2 (gethash "executed" (gethash "trials" row))))
      (ok (and coverage (= 1 (gethash "reached" coverage)) (= 2 (gethash "declared" coverage))))
      (when coverage
        (ok (equal '(2 0) (map 'list (lambda (case) (gethash "called" case))
                                (gethash "cases" coverage)))))
      (ok (search "2 trials executed" text))
      (ok (search "1/2 cases reached" text))
      (ok (search "PROBE::BALANCE-LAW" text))
      (ok (search "Input coverage: unmeasured" text))
      (ok (not (nth-value 1 (gethash "core_result" row))))
      (ok (eq 'false (gethash "verified" response))))))

(deftest shrinking-that-could-not-run-does-not-read-as-shrinking-that-found-nothing
  ;; :STATE-RESTORATION-UNAVAILABLE says no search happened.  "no smaller
  ;; input was found" is a claim about a search, so neither of the two
  ;; wordings that make it may appear: +SHRINK-TERMINATIONS+'s :EXHAUSTED
  ;; ("ran to exhaustion -- no smaller failing input was found") and
  ;; +SHRUNK-OUTCOMES+'s :NONE ("the search ran and found no smaller failing
  ;; input").  The previous spelling here asserted against "no smaller
  ;; counterexample", which appears in no format string under SRC/ and so
  ;; could not fail.
  (let* ((report (%state-post-check-report))
         (text (first-text (build-spec-check-response report))))
    (testing "the reason the search did not run is the reason given"
      (ok (search "state-restoration-unavailable" text))
      (ok (search "nothing restores" text)))
    (testing "and no wording claims a search came back empty"
      (ok (not (search "no smaller failing input" text)))
      (ok (not (search "returned no smaller input" text))))))

(deftest a-generation-failure-does-not-read-as-a-target-failure
  ;; Design section 7's third forbidden rendering: the text must not read as a
  ;; finding about the code under test while failure_phase is "generation".
  ;;
  ;; The previous guard here was (not (search "the function" text)) against a
  ;; fixture that carried no :CONTRACT -- so %FORMAT-CONTRACT returned before
  ;; writing anything and the string was unreachable whatever the renderer
  ;; did.  A real run of MAGNITUDE-OF-IMPOSSIBLE prints "contract: no :pre, so
  ;; every generated input was passed to the function", which contains it: the
  ;; assertion was not a weaker version of the requirement, it was a
  ;; different one that the requirement contradicts.  The fixture now carries
  ;; the contract plist a real run carries, and the assertions are on the two
  ;; renderings that actually decide whether this reads as a target failure --
  ;; the verdict and the phase gloss.
  (let* ((report (%generation-exhausted-check-report))
         (text (first-text (build-spec-check-response report)))
         (headline (%headline report)))
    (testing "the phase and its consequence are stated"
      (ok (search "failure phase: generation" text))
      (ok (search "did NOT complete" text))
      (ok (search "not a finding about the code under test" text)))
    (testing "and the verdict does not present the run as a failure of the code"
      (ok (search "NOT VERIFIED" headline))
      (ok (not (search "FAILED" headline))))
    (testing "no target outcome is reported, because the target never ran"
      ;; The three lines %FORMAT-CORE-EVIDENCE can write here all begin
      ;; "target: ", and a generation exhaustion carries no failure
      ;; observation to write one from.
      (ok (not (search "target: " text))))))

(deftest a-state-post-violation-says-the-target-returned
  (let* ((report (%state-post-check-report))
         (text (first-text (build-spec-check-response report))))
    (ok (search "failure phase: state-post" text))
    ;; The line this test is named for.  "target WAS called" comes off the
    ;; failure-phase gloss two rows up and is true of every state-post
    ;; failure, signalling ones included; what says the target RETURNED is
    ;; the target: line, built from the observation's own outcome -- and
    ;; that line was deletable with this suite green.
    (ok (search "target: returned 100" text))
    (ok (search "the target WAS called" text))
    (ok (search "captured:" text))
    (ok (search "BALANCE-BEFORE = 100" text))
    ;; cl-spec's real STATE-POST-EVIDENCE records :STATE-STATUS :VIOLATION
    ;; (src/function-spec.lisp), never :VIOLATED -- confirmed against a real
    ;; cl-spec checkout.
    (ok (search "state-post: violation" text))))

(deftest an-ordinary-property-is-never-told-its-body-was-not-called
  ;; §12 case 14.  A property's observation records no target outcome, so
  ;; :NOT-COLLECTED there means "no target evidence", not "nothing ran".
  ;; The renderer only ever emits the literal "target: not called" -- assert
  ;; that exact phrase's absence, not a phrase (with "was") it never writes.
  (let* ((report (%property-check-report-with-not-collected-outcome))
         (text (first-text (build-spec-check-response report))))
    (ok (not (search "target: not called" text)))))

(deftest a-case-selection-failure-says-the-target-was-not-called
  ;; The CONTRACT-P guard's other polarity: the identical :NOT-COLLECTED
  ;; outcome, but on a contract whose case selection was ambiguous, so the
  ;; target really was never called -- "target: not called" must print.
  (let* ((report (%case-selection-check-report))
         (text (first-text (build-spec-check-response report))))
    (ok (search "target: not called" text))
    (ok (search "failure phase: case-selection" text))))

(deftest an-unknown-shrink-termination-prints-itself-without-a-verdict
  ;; +SHRINK-TERMINATIONS+ is deliberately open: :VALIDATION-ERROR is a real
  ;; cl-spec shrink termination this adapter's wording table does not carry,
  ;; and "printed as itself" is what the fallback branch means in practice.
  (let* ((report (%unknown-shrink-termination-check-report))
         (text (first-text (build-spec-check-response report))))
    (ok (search "shrinking: validation-error" text))
    ;; Not sorted into complete or incomplete: no :COMPLETED termination
    ;; exists to contrast with, so neither word belongs here.
    (ok (not (search "complete" text)))))

(deftest a-signalling-case-with-a-state-post-violation-does-not-contradict-itself
  ;; A :SIGNALS case may carry :STATE-POST (cl-spec's DSL explicitly allows
  ;; it), and its target outcome is :SIGNALED, never :RETURNED.  The
  ;; failure-phase gloss must not claim the target returned two lines above a
  ;; target: line that says it signalled.
  (let* ((report (%signals-with-state-post-check-report))
         (text (first-text (build-spec-check-response report))))
    (ok (search "failure phase: state-post" text))
    (ok (search "the target WAS called; the contract's" text))
    (ok (search "target: signalled INSUFFICIENT-FUNDS" text))
    (ok (search "state-post: violation" text))
    ;; The forbidden self-contradiction, asserted against a string the
    ;; renderer can actually emit.  "WAS called and returned" appears in no
    ;; format string under SRC/ and never could, so the old spelling of this
    ;; line could not fail; "target: returned" is exactly what
    ;; %FORMAT-CORE-EVIDENCE writes for a :RETURNED outcome, and this run
    ;; has none.
    (ok (not (search "target: returned" text)))))

(deftest an-exhaustion-while-shrinking-does-not-void-the-failure
  ;; The other polarity of A-GENERATION-FAILURE-DOES-NOT-READ-AS-A-TARGET-
  ;; FAILURE, and the branch no assertion reached: the same
  ;; :BUDGET-EXHAUSTED termination means "nothing was learned" in the
  ;; generation phase and "the finding stands, only its reduction is
  ;; unfinished" in the shrinking phase.  Saying the first of a run that
  ;; found a real counterexample would tell a caller to ignore a true
  ;; failure.
  (let* ((report (%shrink-exhausted-check-report))
         (text (remove #\Newline
                       (first-text (build-spec-check-response report)))))
    (ok (search "generation: budget-exhausted in the shrinking phase" text))
    (ok (search "the failure above still stands; only the reduction is unfinished"
                text))
    (testing "and nothing says the run failed to reach a verdict"
      (ok (not (search "did NOT complete" text)))
      (ok (not (search "failure phase: generation" text))))))

(deftest an-ordinary-failing-run-still-says-what-shrinking-did
  ;; Design section 5.3: shrunk_outcome is the primary source for ordinary
  ;; shrinking, because the built-in shrinker files no shrink report at all --
  ;; RUN-PROPERTY leaves :SHRINK-REPORT at its :NOT-COLLECTED initform
  ;; (cl-spec/src/property-runner.lisp:63), which is present on every record
  ;; and is not a plist.  Keyed on the report's presence, as it was, the
  ;; shrinking line never printed for the commonest failing run there is.
  (let* ((report (%shrink-exhausted-check-report))
         (text (remove #\Newline
                       (first-text (build-spec-check-response report)))))
    (ok (search "shrinking: none -- the search ran and found no smaller failing input"
                text))))

(deftest a-circular-value-from-the-code-under-test-does-not-hang-the-text
  ;; cl-spec's SNAPSHOT-VALUE (cl-spec/src/execution.lisp:138-139) preserves
  ;; cycles on purpose, so a circular value from the code under test reaches
  ;; the record intact.  Rendered with PRINC-TO-STRING and no printer bound --
  ;; %FORMAT-CHECK-TEXT is a bare WITH-OUTPUT-TO-STRING -- a target return
  ;; value or a captured pre-state of that shape never returns, and a merely
  ;; large one puts its whole printed form into content[].text.
  ;;
  ;; Under a deadline rather than bare: a regression here is a hang, and a
  ;; hang in a test suite is indistinguishable from a machine that stopped.
  (let* ((cycle (list 1 2 3))
         (report (progn (setf (cdr (last cycle)) cycle)
                        (%circular-value-check-report cycle))))
    (multiple-value-bind (text timed-out)
        (handler-case
            (values (sb-ext:with-timeout 20
                      (first-text (build-spec-check-response report)))
                    nil)
          (sb-ext:timeout () (values "" t)))
      (ok (not timed-out))
      (testing "both value paths render, bounded"
        (ok (search "target: returned " text))
        (ok (search "captured: RING = " text))
        ;; *PRINT-CIRCLE* is on in EXTERNALIZE-VALUE's printer, so the cycle
        ;; prints as a label rather than running forever.
        (ok (search "#1=" text))))))

(deftest a-large-value-from-the-code-under-test-is-cut-and-says-so
  ;; The other half of the bound.  A value that terminates can still be
  ;; arbitrarily long, and an evidence line is one line in a block a reader
  ;; skims -- so it is cut, and the cut is stated with its size rather than
  ;; handed over as a prefix that reads as the whole value.
  (let* ((big (make-list 4000 :initial-element 'padding))
         (report (%circular-value-check-report big))
         (text (remove #\Newline
                       (first-text (build-spec-check-response report)))))
    (ok (search "target: returned " text))
    (ok (search "see core_result.data and projection metadata" text))
    (testing "and the text does not claim the whole value is in the record"
      ;; core_result.data is bounded by max_value_chars too, so it need not
      ;; hold the whole value -- or anything more than this line.
      (ok (not (search "the whole value is in" text))))
    (testing "and the line is bounded, not the value's own length"
      (ok (< (length text) 4000)))))

(deftest a-smaller-core-bound-makes-the-wholeness-claim-false
  ;; The regression the wording exists for: with max_value_chars below the
  ;; text preview bound, core_result.data holds FEWER characters than the line
  ;; beside it.  "The whole value is in core_result.data" would be a false
  ;; statement, so the line points at the bounded record and its projection
  ;; metadata instead.
  (let* ((big (make-list 4000 :initial-element 'padding))
         (response (%check-response-for-record
                    (%capture-state-record
                     (list (list :name 'ring
                                 :availability :collected
                                 :value big)))
                    :max-chars 10))
         (text (first-text response))
         (entry (aref (%capture-entries response) 0))
         (projected (gethash "printed" (gethash "value" entry))))
    (testing "the core projection obeys the caller's smaller bound"
      (ok (= 10 (length projected))))
    (testing "and the text points at it rather than promising wholeness"
      (ok (search "see core_result.data and projection metadata" text))
      (ok (not (search "the whole value is in" text))))))

(deftest a-long-collection-publishes-its-inexact-count-as-inexact
  ;; %TAIL-UNIT-COUNT caps its scan, so a collection past the cap reports a
  ;; lower bound.  The public JSON must say so: omitted_items_exact false, not
  ;; null and not absent.  A small cut is exact and stays true.
  (flet ((issues-for (exclusions)
           (let* ((record (append (%capture-state-record nil)
                                  (list :digest-exclusions exclusions)))
                  (response (%check-response-for-record record))
                  (result (aref (gethash "results" response) 0)))
             (gethash "issues"
                      (gethash "projection"
                               (gethash "core_result" result))))))
    (testing "a cut past the scan cap is published as inexact"
      (let ((issue (aref (issues-for
                          (loop for i below 500 collect (intern (format nil "W~D" i))))
                         0)))
        (ok (eql 201 (gethash "omitted_items" issue)))
        (ok (eq yason:false (gethash "omitted_items_exact" issue)))))
    (testing "a small cut is published as exact"
      (let ((issue (aref (issues-for
                          (loop for i below 205 collect (intern (format nil "W~D" i))))
                         0)))
        (ok (eql 5 (gethash "omitted_items" issue)))
        (ok (eq t (gethash "omitted_items_exact" issue)))))))

(deftest a-large-state-post-form-keeps-the-text-bounded
  ;; The state-post line used a raw PRINC-TO-STRING, which ignores every output
  ;; bound.  A large declared form must be cut and say so, on one line.
  (let* ((form (cons 'and (make-list 5000
                                       :initial-element '(= (purse-balance purse) 0))))
         (response (%check-response-for-record
                    (%capture-state-record nil :state-post-form form)))
         (text (first-text response)))
    (ok (search "state-post: violation at form 0" text))
    (ok (search "see core_result.data and projection metadata" text))
    (testing "and it does not claim the whole form is in the record"
      ;; The core projection is bounded by max_value_chars as well, so a 5000
      ;; element form is cut there too; "whole" would be false.
      (ok (not (search "the whole form is in" text))))
    (ok (< (length text) 4000))))

(deftest a-circular-state-post-form-does-not-hang-the-text
  ;; A shared or circular declared form must not run forever, and the printer
  ;; must not evaluate or read it.  Covered under a deadline because a
  ;; regression here is a hang, not a failed assertion.
  (let ((form (list 'and '(= (purse-balance purse) 0))))
    (setf (cddr form) form)
    (multiple-value-bind (text timed-out)
        (handler-case
            (values (sb-ext:with-timeout 20
                      (first-text
                       (%check-response-for-record
                        (%capture-state-record nil :state-post-form form))))
                    nil)
          (sb-ext:timeout () (values "" t)))
      (ok (not timed-out))
      (ok (search "state-post: violation" text)))))
