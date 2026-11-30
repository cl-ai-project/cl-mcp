;;;; src/tools/spec-tools.lisp
;;;;
;;;; MCP tools over cl-spec: find the contracts registered about a symbol,
;;;; read one, and run it.
;;;;
;;;; All three run in the worker.  The cl-spec registry is populated by
;;;; loading the system that defines the properties, and that load happens in
;;;; the session's worker image -- so discovery, detail and execution have to
;;;; happen there too, or a tool would answer from a registry nobody wrote to.
;;;; It is also what makes "edit, load-system, re-check" work: the definition
;;;; that runs is the one the last load put in this worker.
;;;;
;;;; All three belong to the optional :CL-SPEC tool group and are hidden until
;;;; it is switched on.  cl-mcp does not depend on cl-spec and most of its
;;;; users have never heard of it; showing them three tools they cannot use --
;;;; and three long descriptions in every model context -- is a cost with no
;;;; return.  Enable with MCP_ENABLE_TOOL_GROUPS=cl-spec or
;;;; (cl-mcp:run :tool-groups (list :cl-spec)).

(uiop:define-package #:cl-mcp/src/tools/spec-tools
  (:use #:cl)
  (:import-from #:cl-mcp/src/tools/define-tool
                #:define-tool)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht)
  (:import-from #:cl-mcp/src/tools/spec-input #:spec-input-response)
  (:import-from #:cl-mcp/src/tools/spec-batch #:spec-batch-response)
  (:import-from #:cl-mcp/src/tools/spec-entry
                #:spec-list-response
                #:spec-symbol-response
                #:spec-describe-response
                #:spec-check-response)
  (:import-from #:cl-mcp/src/tools/registry
                #:register-tool-group-instructions)
  (:import-from #:cl-mcp/src/tools/spec-setup #:dispatch-spec-call)
  (:import-from #:cl-mcp/src/tools/spec-response-builders
                #:build-spec-list-response #:build-spec-symbol-response
                #:build-spec-describe-response)
  (:export #:spec-list
           #:spec-symbol
           #:spec-describe
           #:spec-check
           #:spec-check-input
           #:spec-check-batch))

(in-package #:cl-mcp/src/tools/spec-tools)

(register-tool-group-instructions
 :cl-spec
 "cl-spec tools are on. Use load-system for cl-spec/check-it, the app and its contracts.
- Discover names with spec-list. Read the contract with spec-symbol and spec-describe.
Take a baseline before editing. Write new contracts before the code.
- spec-check function= runs a contract, symbol= runs direct properties.
spec-check-batch symbol= runs both. spec-check-input takes arguments or a fixture recipe.
- Seeds are decimal strings. Copy the Replay: line to repeat a run.
- After an edit, load-system the primary system with clear_fasls=true, then its contracts,
and re-run spec-check and run-tests.
- Change a contract only when the request asks for it. Otherwise ask first. Never weaken one to pass.
- verified covers the selected checks. Report verification_gaps as given.")

(define-tool "spec-list"
  :group :cl-spec
  :description
  "List the cl-spec specs, function specs and properties registered in this
session's worker.

Use this when you do not yet know what is here. The other spec tools all take
a name you already have; this is the one that answers \"what contracts does
this project define?\".

Returns names; for each property its kind, tags, the symbols it is
(:about ...), and its docstring; for each function spec its parameter names and
whether it carries a :returns. NOT bodies and NOT specs -- read one with
'spec-describe', run one with 'spec-check'.

A function spec is a contract on one function: which inputs it accepts and
which output it must return. A property is a relation someone asserted about
one or more functions. A project can have either without the other, so a
listing with no function specs is not a listing with no contracts.

An empty listing is NOT evidence that a project has no contracts: it shows
what is registered in THIS worker, so a definition whose system has not been
loaded is not here. Load it with 'load-system' first.

tag names a keyword. A tag no loaded code mentions is reported as
no-such-keyword rather than as an empty result -- 'nothing carries this tag'
and 'this tag does not exist here' are different answers.

WHAT THIS CL-SPEC COULD LOOK AT
specs_listable, properties_listable and function_specs_listable say whether
the loaded cl-spec can enumerate each half at all, and tag_filterable whether
it can filter by tag. False is NOT 'this project has none': it is 'this
revision cannot answer'. The matching counts entry is then null, never 0 --
0 would say the registry holds none, which is a fact nothing here established.
A kind whose halves are all unlistable is refused outright instead.

Examples:
  (no arguments) -- everything registered
  kind='properties', package='my-app'
  kind='function-specs'
  tag='critical'"
  :args
  ((kind :type :string
    :enum ("specs" "properties" "function-specs" "both")
    :description "What to list (default: both, which is all three)")
   (package :type :string
    :description "Package to filter. An unknown package returns unresolved-package.")
   (package-mode :type :string :enum ("home" "external")
    :description "Match a symbol's home package (default) or its identity among the named
package's external symbols, including re-exports.")
   (detail :type :string :enum ("full" "compact")
    :description "Full entries (default) or compact arrays of qualified names.")
   (tag :type :string
    :description "Only properties carrying this tag. Applies to properties only.")
   (limit :type :integer
    :description "Maximum names of each kind to return (default: 200)")
   (timeout-seconds :type :number :json-name "timeout_seconds"
    :description "Deadline for reading the registry, a positive whole number of seconds (default:
30)"))
  :body
  (let ((params (make-ht "kind" kind
                         "package" package
                         "package_mode" package-mode
                         "detail" detail
                         "tag" tag
                         "limit" limit
                         "timeout_seconds" timeout-seconds)))
    (dispatch-spec-call id "worker/spec-list" params #'spec-list-response
                        #'build-spec-list-response)))

(define-tool "spec-symbol"
  :group :cl-spec
  :description
  "Find the cl-spec contracts registered about a symbol, joined with this
image's own knowledge of it (signature, docstring, source location).

Use this FIRST when you are about to change a function: it tells you which
properties claim something about it, without running anything.

PREREQUISITE: cl-spec must be loaded in this session's worker, and so must the
system that defines the specs and properties.  Load them with 'load-system'
(system 'cl-spec/check-it' for execution as well as introspection).  A status
of cl-spec-not-loaded is NOT evidence that the symbol has no contract.

Property bodies are NOT included here: each entry reports how many forms the
body has and points at 'spec-describe' for the text.  This keeps one response's
size from depending on how much the property's author wrote.

properties_about lists ONLY properties registered with (:about <symbol>).
Callers, generic-function methods, macro users and shared state are not
analysed; this is not a change-impact analysis.

Examples:
  symbol='my-app::transfer'
  symbol='transfer', package='my-app'"
  :args
  ((symbol :type :string :required t
    :description
    "Symbol to look up: 'SYM', 'PKG:SYM' or 'PKG::SYM'. Resolved with find-symbol; never interned.")
   (package :type :string
    :description "Package for an unqualified symbol (default: COMMON-LISP-USER)")
   (include-runtime :type :boolean :json-name "include_runtime" :default t
    :description
    "Join this image's signature, docstring and source location (default: true)")
   (timeout-seconds :type :number :json-name "timeout_seconds"
    :description
    "Deadline for reading the registry, a positive whole number of seconds (default: 30). Digesting
every property about a symbol is bounded work, but not free."))
  :body
  ;; One binding, used by both branches of WITH-PROXY-DISPATCH.  Marshalling
  ;; the arguments twice means keeping two copies in step by hand, and a
  ;; divergence would make the pooled and inline paths answer differently for
  ;; the same call with no test able to see it.
  (let ((params (make-ht "symbol" symbol
                         "package" package
                         "include_runtime" include-runtime
                         "timeout_seconds" timeout-seconds)))
    (dispatch-spec-call id "worker/spec-symbol" params #'spec-symbol-response
                        #'build-spec-symbol-response)))

(define-tool "spec-describe"
  :group :cl-spec
  :description
  "Read one registered cl-spec definition in full: a property's body and
source form, or a spec's normalized tree.

Use this after 'spec-symbol' has told you which names exist.  A property body
is a specification you can read: it says what relation must hold, over which
generated inputs.  It does not say the relation holds for every input -- only
that this relation is checked over that domain.

kind='property'      the property's arguments, body, source form and digest
kind='spec'          the spec's normalized IR tree
kind='function-spec' the contract: the spec of each argument, the spec of the
                     return value, and the :pre and :post forms. This is what
                     answers \"which inputs does this accept and which output
                     must it return\". A cl-spec revision that cannot project
                     one says so rather than having a projection invented for
                     it.

function-spec also carries, beyond the argument and return specs above: each
argument's kind (required/optional/key/rest -- absent on a v1 record means
required, since cl-spec omits that key rather than sending it), supplied_p,
keyword, argument_generator, argument_schema, signals, post_value_variables,
capture, state_post, case_selection and the ordered cases, each with its own
guard, outcome, returns/signals and postconditions. Reading a contract runs
none of it -- no target call, no :pre, no capture form, no case guard, no
post form. core_record carries cl-spec's own versioned definition record
under the same availability/schema_supported/field_availability rules
spec-check's core_result uses (see that tool). It never carries
schema_supported false: this call validates the schema before projecting
anything, so an unreadable schema version (or a malformed record) returns
status='unsupported' with name and message instead -- no core_record, no
arguments, nothing projected. When core_record is present at all, v1-only
normalizations such as kind-absent-means-required always apply to it.

Long bodies are cut at max_chars and the cut is reported. Truncated text is a
preview for reading, NOT a form that can be read back.

Examples:
  kind='property', name='my-app::transfer-preserves-total'
  kind='spec', name='my-app::account'
  kind='function-spec', name='my-app::transfer'"
  :args
  ((kind :type :string :required t
    :enum ("property" "spec" "function-spec")
    :description "What to describe")
   (name :type :string :required t
    :description "Registered name: 'SYM', 'PKG:SYM' or 'PKG::SYM'")
   (package :type :string
    :description "Package for an unqualified name (default: COMMON-LISP-USER)")
   (detail :type :string :enum ("full" "summary")
    :description "Read the full definition (default) or summarize a function spec.")
   (case :type :string
    :description "Read a single named contract case with its guard, outcome and postconditions.")
   (max-chars :type :integer :json-name "max_chars"
    :description "Maximum characters of body and source form (default: 8000)")
   (timeout-seconds :type :number :json-name "timeout_seconds"
    :description "Deadline for reading the registry, a positive whole number of seconds (default:
30)"))
  :body
  (let ((params (make-ht "kind" kind
                         "name" name
                         "package" package
                         "detail" detail
                         "case" case
                         "max_chars" max-chars
                         "timeout_seconds" timeout-seconds)))
    (dispatch-spec-call id "worker/spec-describe" params #'spec-describe-response
                        #'build-spec-describe-response)))

(define-tool "spec-check"
  :group :cl-spec
  :description
  "Run cl-spec properties and return structured results and counterexamples.

Give EXACTLY ONE of property (one named property), symbol (every property
registered with (:about <symbol>)) or function (one registered function spec,
run with check-function).

A function spec is the contract: which inputs the function accepts (:args,
:pre) and which output it must return (:returns, :post).  It is NOT selected
by symbol -- an :about selection covers properties only -- and the response
says so when one exists.  Read it first with 'spec-describe'
kind='function-spec'.

WHAT A RESULT MEANS

Per property, results[].status:
  passed          not falsified over the trials that were generated. This is
                  evidence about the inputs that were tried, not a proof.
  failed          a counterexample was found; both the original and the shrunk
                  arguments are reported.
  error           cl-spec recorded an error, such as a property body signal or
                  input generation that exhausted its budget. Read
                  core_result.data.failure_phase and verification_gaps.
  skipped         nothing was checked, and this is NOT a pass: a contract
                  whose :pre refused every generated input, so the function
                  was never called, or a run whose trial budget resolved to
                  zero.
  pending         defined by cl-spec; the current backend does not produce it.
                  Reported as-is if it ever appears.
  timeout         the deadline expired. NOTHING was proved or disproved.
  not-run         the whole-call budget was spent before this property started.
  generator-error no value could be generated. Nothing was checked.
  backend-error   cl-spec signalled something else. Nothing was checked.
  not-registered  the name resolved but nothing is registered under it.
  undefined-function
                  a function the run needed is not defined in this image --
                  the one a contract names, or one its property body calls.
                  Write it, or load its system. NOT an adapter fault.
  unsupported     the loaded cl-spec cannot run this. Nothing was checked.
  internal-error  this adapter failed. NOT a statement about the property.

For the whole call, status:
  no-properties   ZERO properties were selected. This is NOT a successful
                  verification: nothing ran.
  unsupported     the loaded cl-spec cannot run a contract. Nothing ran.
  completed       each selected check reached a verdict or returned skipped
                  or pending.
  incomplete      at least one timeout, not-run, *-error or
                  generation-incomplete.
  undefined-function
                  the name is registered but the function it contracts is not
                  defined in this image. Nothing ran. NOT an adapter fault.
  cl-spec-not-loaded / cl-spec-incomplete / backend-not-loaded /
  unresolved-symbol / not-registered / invalid-arguments / internal-error
                  the call did not get as far as running anything. None of
                  these is evidence about the symbol or the property.

verification_gaps names what the run could not establish. Values:
  input-coverage-unmeasured   always present: nothing reports which parts of
                              the input domain were reached.
  zero-trials                 a passing run whose budget resolved to nothing.
  effective-trials-unknown    a contract run whose real call count could not
                              be derived. NOT the same as a budget of zero.
  rejection-counts-unmeasured no usable refused-input count. Always on a
                              property run -- its inputs are refused inside
                              the generator, which does not report how often
                              -- and on a contract run whose count could not
                              be read or never happened at all, a timeout or
                              a budget-exhausted result included.
  contract-not-run            a function spec is registered for the symbol and
                              an :about selection did not run it.
  properties-not-run          properties are registered about the symbol and a
                              function= run did not run them.
  related-properties-unknown  whether any property is registered about the
                              symbol could not be read at all.
  no-properties-selected      the selection was empty. Nothing ran.
  cases-never-called          a Function Spec declares named cases and at
                              least one was never reached. status stays
                              passed -- cl-spec judged the trials that ran --
                              but the unreached branch was not verified.
  case-coverage-unknown       declared cases lack a usable measurement: a missing
                              report, incomplete rows, or inconsistent names or counts.
  generation-incomplete       the run stopped in generation and never reached
                              a verdict. NOT a finding about the code.
  core-schema-unsupported     the result record declares a schema version this
                              cl-mcp cannot read, so nothing in it is evidence.
  contract-schema-unsupported the same, for the Function Spec declaration.
The statuses skipped, pending, timeout, not-run, generator-error, backend-error,
not-registered, undefined-function, unsupported and internal-error each appear
as gaps. An error during generation carries the generation-incomplete gap.

counts has a field for the five common statuses plus other, and by_status,
which covers every status that occurred; selected always equals their sum. A
status without a field of its own is in by_status, never dropped.

verified is true ONLY when at least one property was selected, every one of
them passed, AND every one evaluated at least one trial. A property whose
profile resolves to a budget of zero passes without running anything, and that
is not a verification. verification_gaps names what the run could not
establish, and always includes input-domain coverage, which nothing measures.

CORE_RESULT (results[].core_result)
Each result also carries core_result: a projection of cl-spec's OWN versioned
result record under its own field names (outcome, value, case -- not
renamed). data holds nothing cl-mcp added; availability, schema_supported,
field_availability, unknown_keys and projection sit beside data, never inside
it -- field_availability tells a key cl-spec never sent (absent) apart from
one it sent as null (collected, value null), and projection.issues names
every value a length or depth limit cut. schema_supported false means data is
null and this cl-mcp cannot read that schema version at all: NOT usable
evidence, whatever a legacy field elsewhere in the response says -- verified
is false and core-schema-unsupported (or contract-schema-unsupported, for the
function spec's own declaration) is in verification_gaps.

Fixture-backed function checks use result schema v2. input_kind is fixture-recipe.
data.fixture describes the recipe and its hooks. failure and shrunk_failure carry
the recipe in arguments, lifecycle status, and availability-tagged call_evidence.
run_error carries an aborting fixture error separately from an earlier failure.

In v1, data.failure and data.shrunk_failure are observations whose outcome is EITHER
an object ({\"kind\": \"returned\"/\"signaled\", ...}) OR, when cl-spec
recorded none, the bare STRING \"not-collected\" -- never {\"kind\":
\"not-collected\"}.
What not-collected MEANS depends on what ran: for a function spec (a contract
run) it means the target function was never called; for an ordinary property
it means only that no target-call evidence was kept -- a property's
evaluate-trial returns none at all, and the property BODY still ran. Do not
read \"the target was not called\" out of a property's not-collected result.

data.shrink_report being not-collected does NOT mean nothing was shrunk --
the built-in shrinker produces no report at all, so it covers both \"no
failure\" and \"shrunk normally\"; data.shrunk_outcome (used / none /
different-failure) is what actually describes ordinary shrinking. A present
shrink_report's termination is reported exactly as cl-spec gave it: there is
no \"completed\" value, and exhausted is the SUCCESSFUL search, not an
incomplete one. data.generation_report has its OWN, separately-spelled
termination field, and its vocabulary DOES include completed -- the
no-completed rule above is specific to shrink_report and does not carry
over. exhaustion_phase of shrinking on data.generation_report means
the failure is already established and only its reduction ran out of budget
-- NOT a gap; exhaustion_phase of generation is generation-incomplete.

data.provenance records the environment the run happened in, captured before
it started; the response's own environment field reads this image right now.
Neither overwrites the other, and the two may legitimately disagree.

CONTRACT RUNS (function=...)
A contract check generates arguments, or fresh fixture recipes for setup to
turn into arguments. It checks the applicable contract outcome. results[].contract carries:
  rejected         generated argument lists :pre refused
  effective_trials trials minus rejected. Setup, capture or case selection can
                   fail before a target call. NULL means the figure could not be derived,
                   NOT zero calls: read rejected_measured and
                   rejected_overcounted to see which. Do NOT read a passed
                   verdict as proof the function ran: verified is false
                   whenever this is 0 or null, and verification_gaps carries
                   zero-trials or effective-trials-unknown, because cl-spec's
                   own skipped-not-passed rule is computed from the same
                   count and does not hold when that count is wrong.
  rejected_measured
                   false when this cl-spec exports no reader for the refused
                   count. rejected is then null and the trial count above is
                   an upper bound on what was checked.
  rejected_overcounted
                   true when cl-spec reported more refusals than trials, which
                   its counter can do when the function signals. The
                   difference is withheld rather than published as a negative
                   or clamped to a zero that would read as never called.
  has_precondition false when the contract has no :pre at all, so nothing
                   could be refused and rejected 0 is not a shortfall. Null
                   when the definition could not be read.
  rejected_contradicted
                   true when refusals were reported for a contract with no
                   :pre. Two readers disagreeing, so neither figure is usable.
  rejected_usable  the one field to branch on: false whenever the refusal
                   count may not be subtracted with, for any of the reasons
                   above. effective_trials is null exactly when this is false,
                   and verified is false with it.
  explanation_readable
                   false when this cl-spec exports no reader for cl-spec's
                   account of the return value, or that reader signalled. A
                   null explanation then says nothing about the run.
                   explanation_complete and explanation_omitted_chars report a
                   cut, like every other bounded field.
  rejection_status the keyword the booleans above are derived from, and the
                   one to branch on: usable, no-precondition, unmeasured (the
                   refusal count could not be read), trials-uncounted (it was,
                   and the trial count was not), negative (cl-spec reported a
                   count below zero), overcounted, contradicted,
                   precondition-unknown.
  rejected_readable
                   false when the refused-input reader is absent or signalled,
                   as against rejected_measured, which is also false when it
                   returned something that is not a count.
  failure_reason   which half broke: return-spec, postcondition, precondition,
                   condition. Absent has two meanings, told apart by
                   failure_reason_readable: true means cl-spec could not
                   reproduce the counterexample, so the function is not
                   deterministic; false means this cl-spec exports no reader
                   for it, which says nothing about the function.
  explanation      cl-spec's structured account of a return value that missed
                   its :returns spec.
Because rejections are counted here, verification_gaps does not claim they are
unmeasured for a contract run.

A contract has no :trials table for profile to select from, so its budget is
the backend default unless you pass trials. Raise it when effective_trials
comes back small: a :pre that refuses most of what is generated leaves the
interesting inputs unreached, and cl-spec does not yet reflect a precondition
into the generator (its specification 19). Raise timeout_seconds alongside it:
that budget covers the WHOLE call and defaults to 60 seconds, so a run sized
past it comes back as a timeout with worker_reuse unknown -- not as a result,
and not as a smaller run.

REPRODUCING A RUN
Every result carries seed (decimal TEXT, because a cl-spec seed can exceed
what JSON holds exactly as a number), profile, and definition_digest.  Re-run
with the same property, seed and profile to regenerate the same trial
sequence.  Pass expect_definition_digest to be told when the definitions moved
underneath you.

definition_digest_covers says what the digest is a digest OF: the property, or
the contract. On a contract run it does NOT cover the function body -- nothing
here reads one -- so editing the function and replaying from the same seed is
reported faithful and is not a reproduction. Check the function yourself.

definition_match is four-valued: match, mismatch, unknown (the digest could
not be computed, or its input hit the print limit -- this is NOT a
disagreement) and not-checked (no expect_definition_digest was given, OR this
result never reached a comparison: a timeout, an exhausted budget, a run that
signalled).  reproduction_faithful says the same four things about the call as
a whole, with one difference forced by that second cause: not-checked there
means only that no expect_definition_digest was given, and unknown covers both
a digest that could not be read and a run where nothing compared one.  Neither
is a disagreement; only mismatch says the definitions moved.
A matching digest means the property and the specs it references are
unchanged; it says nothing about the implementation, the backend, or the
environment.

This regenerates the trial sequence.  It does NOT reproduce the code revision,
external I/O, the clock or shared mutable state, and it is NOT replay of a
saved counterexample against a fixed implementation.

TIMEOUT
timeout_seconds is the budget for the WHOLE call, spent across the selection
in order, enforced by cl-mcp rather than by cl-spec. A property that exhausts
it is reported as timeout and the rest as not-run.  If a run thread cannot be
stopped the response says so.

After ANY timeout, worker_reuse is unknown: a thread that stopped is not
evidence that what it was doing was undone, and cl-spec runs no cleanup this
adapter can observe. With a worker pool, use 'pool-kill-worker' before
trusting a later result in that session; running inline (MCP_NO_WORKER_POOL),
restart the process.

PREREQUISITE: load 'cl-spec/check-it' and the system defining the properties
with 'load-system' first.  After editing a definition, load-system again: this
tool runs what is in the worker image, and it is the same worker your
load-system call wrote to.

Examples:
  symbol='my-app::transfer'
  function='my-app::transfer'
  property='my-app::transfer-preserves-total'
  property='my-app::transfer-preserves-total', seed='3963993791726803706',
    profile='normal', expect_definition_digest='a41f9c2b7d0e5518'"
  :args
  ((property :type :string
    :description
    "One registered property to run. Exclusive with symbol and function.")
   (symbol :type :string
    :description
    "Run every property registered (:about <symbol>). Does NOT include the
symbol's function spec; the response names it when one exists.")
   (function :type :string
    :description
    "One registered function spec to run against its function. Exclusive with
property and symbol.")
   (trials :type :integer
    :description
    "Trial count for a contract run: a positive integer, at most 1,000,000.
Contract runs only -- a property takes its count from its own :trials table,
selected by profile -- and given with property= or symbol= it is refused, not
ignored. The ceiling is there because the run happens on a deadline thread
that cannot always be stopped: a budget that outlives its timeout goes on
calling your function inside this session's worker. It caps the number of
calls, not the time -- size the run with timeout_seconds as well, and check
worker_reuse afterwards.")
   (package :type :string
    :description "Package for an unqualified name (default: COMMON-LISP-USER)")
   (profile :type :string
    :description
    "Trial-count profile, e.g. 'normal' or 'smoke' (default: normal). Property
runs only -- a contract has no :trials table to select from and cl-spec's
check-function takes no profile, so it is refused with function=, the mirror
of how trials is refused with property=. Size a contract run with trials=.
The name must already exist as a keyword in this image, or it is refused; use one
that appears in the property's :trials table (see spec-describe).")
   (seed :type :string :type-error-hint "Use {\"seed\":\"42\"}."
    :description
    "Decimal digits AS A STRING. A JSON number would already have lost digits.
A seed reproduces one run, so it is refused when symbol= selects more than one
property; replay each with property= and its own seed.")
   (around-function :type :string
    :description "Loaded Lisp function (pkg:name) that calls the check thunk once synchronously.")
   (detail :type :string :enum ("full" "summary")
    :description "Full evidence (default) or a summary of trials, case counts and selection gaps.")
   (expect-definition-digest :type :string
    :json-name "expect_definition_digest"
    :description
    "Digest from an earlier run; a mismatch is reported rather than ignored")
   (timeout-seconds :type :number :json-name "timeout_seconds"
    :description "Budget for the whole call in seconds (default: 60). Give a positive value: a
budget of 0 or less runs nothing, and every result comes back not-run")
   (max-value-chars :type :integer :json-name "max_value_chars"
    :description
    "Maximum printed characters per counterexample value (default: 2000)"))
  :body
  (let ((params (make-ht "property" property
                         "symbol" symbol
                         "function" function
                         "trials" trials
                         "package" package
                         "profile" profile
                         "seed" seed
                         "around_function" around-function
                         "detail" detail
                         "expect_definition_digest" expect-definition-digest
                         "timeout_seconds" timeout-seconds
                         "max_value_chars" max-value-chars)))
    (dispatch-spec-call id "worker/spec-check" params #'spec-check-response)))

(define-tool "spec-check-input"
  :group :cl-spec
  :description "Check one caller-supplied argument list or one fixture recipe in this worker.
Use exactly one of arguments or recipe. Arrays encode Lisp lists. Strings and numbers are
literals. Encode existing symbols as {\"symbol\":\"pkg:name\"}, keywords as {\"keyword\":\"new\"},
and live objects as {\"object_id\":\"…\"}. JSON false and null denote NIL.
A direct call can mutate its arguments. A recipe runs fixture setup, evaluation and cleanup.
Read selected_case, outcome, failure_phase and the fixture lifecycle for this one input."
  :args ((function :type :string :required t :description "Registered function spec")
         (package :type :string :description "Package for unqualified symbols")
         (arguments :type :array :item-type :any :description "Positional Lisp argument list")
         (recipe :type :any :description "One input recipe for the contract's fixture")
         (around-function :type :string
          :description "Loaded Lisp function that calls the check thunk once synchronously.")
         (timeout-seconds :type :integer :description "Whole-call deadline in seconds")
         (max-value-chars :type :integer :description "Maximum printed characters for a value"))
  :body
  (dispatch-spec-call id "worker/spec-check-input" args #'spec-input-response))

(define-tool "spec-check-batch"
  :group :cl-spec
  :description "Run a symbol's function spec and directly registered properties together,
or give explicit functions and/or properties arrays. Each distinct contract or property runs
once. The response reports each item's status, seed, definition digest and replay arguments
for spec-check. An item with a generation-incomplete gap makes the batch incomplete.
Completed items survive a timeout and remaining items are marked not-run."
  :args ((symbol :type :string :description "Select the symbol's contract and direct properties")
         (functions :type :array :description "Explicit function spec names")
         (properties :type :array :description "Explicit property names")
         (package :type :string :description "Package for unqualified names")
         (trials :type :integer :description "Trial budget per function contract")
         (profile :type :string :description "Trial profile for properties")
         (seed :type :string :type-error-hint "Use {\"seed\":\"42\"}."
          :description "Optional decimal seed string applied to each item")
         (around-function :type :string
          :description "Loaded Lisp function that calls the whole batch thunk once synchronously.")
         (timeout-seconds :type :number :description "Shared deadline in seconds")
         (max-value-chars :type :integer :description "Maximum printed characters for a value"))
  :body
  (dispatch-spec-call id "worker/spec-check-batch" args #'spec-batch-response))
