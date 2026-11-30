;;;; src/spec-adapter-report.lisp
;;;;
;;;; The three operations the cl-spec tools expose, as plists.
;;;;
;;;; Everything here answers with a plist headed by :STATUS rather than by
;;;; signalling.  cl-spec signals UNKNOWN-PROPERTY for a name it does not
;;;; know, and an agent asking "is there a contract for this symbol?" must be
;;;; told "no" rather than handed a condition -- "not registered", "cl-spec is
;;;; not loaded" and "this cl-spec cannot do that" are three different answers
;;;; and none of them is an error in the caller.

(defpackage #:cl-mcp/src/spec-adapter-report
  (:use #:cl)
  (:import-from #:cl-mcp/src/spec-adapter-core
                #:cl-spec-api-version
                #:cl-spec-api-system-directory
                #:cl-spec-api-missing
                #:api-fn
                #:api-has-p
                #:api-class
                #:api-special
                #:api-backend-available-p
                #:resolve-symbol-designator
                #:find-package-named
                #:find-keyword
                #:symbol-data
                #:externalize-value
                #:core-schema-data #:definition-digest
                #:printed-for-display
                #:print-form-bounded)
  (:import-from #:cl-mcp/src/spec-core-record
                #:project-core-record
                #:validate-versioned-record
                #:field-availability
                #:measured-case-report)
  (:import-from #:cl-mcp/src/object-registry
                #:register-object)
  (:import-from #:cl-mcp/src/utils/deadline #:remaining-deadline-seconds)
  (:import-from #:cl-mcp/src/utils/bounded-stream
                #:make-bounded-output-stream
                #:bounded-output-string)
  (:import-from #:cl-mcp/src/code-core
                #:code-describe-symbol)
  (:import-from #:cl-mcp/src/spec-execution
                #:call-with-check-deadline)
  (:import-from #:cl-mcp/src/utils/request-debugger-boundary
                #:request-debugger-escape-error-p
                #:request-debugger-escape-error-context
                #:request-debugger-escape-error-display-text)
  (:export #:list-report
           #:+result-statuses+
           #:+call-statuses+
           #:+verification-gap-values+
           #:+listing-kinds+
           #:listing-kind-wanted-p
           #:environment-data
           #:unavailable-report
           #:symbol-report
           #:describe-report
           #:check-report
           #:result-case-report
           #:exact-case-selector
           #:case-selectors
           #:*default-check-timeout-seconds*))

(in-package #:cl-mcp/src/spec-adapter-report)

;;; ---------------------------------------------------------------------------
;;; Environment
;;; ---------------------------------------------------------------------------

(defun %backend-name (api)
  "Return the installed generator backend's class name, or NIL."
  (handler-case
      (let ((backend (and (api-has-p api :generator-backend)
                          (funcall (api-fn api :generator-backend)))))
        (when backend
          (if (symbolp backend)
              (princ-to-string backend)
              (let ((name (class-name (class-of backend))))
                (format nil "~A:~A"
                        (package-name (symbol-package name))
                        (symbol-name name))))))
    (error () nil)))

(defun %registry-description (api)
  "Return a short printed description of the registry in effect, or NIL."
  (handler-case
      (let ((registry (and (api-has-p api :registry)
                           (funcall (api-fn api :registry)))))
        (when registry
          (let ((*print-level* 1) (*print-length* 2) (*print-readably* nil))
            (princ-to-string registry))))
    (error () nil)))

(defun environment-data (api api-status)
  "Return what this image can say about the cl-spec it is talking to.

Attached to every response.  An agent that cannot tell a missing system from a
missing registration will read an empty answer as a clean bill of health, and
that is the single most expensive mistake available here."
  (list :cl-spec-loaded (eq api-status :ok)
        :cl-spec-status api-status
        :cl-spec-version (and api (cl-spec-api-version api))
        :cl-spec-system-directory (and api (cl-spec-api-system-directory api))
        :generator-backend (and api (%backend-name api))
        :backend-available (and api (api-backend-available-p api))
        :registry (and api (%registry-description api))
        :missing (and api (cl-spec-api-missing api))
        :lisp (format nil "~A ~A"
                      (lisp-implementation-type)
                      (lisp-implementation-version))))

(defparameter +not-loaded-message+
  (concatenate 'string
               "cl-spec is not loaded in this session's worker. Run "
               "load-system with system \"cl-spec/check-it\" to get "
               "introspection and property execution, or \"cl-spec\" for "
               "introspection only. Until then this tool cannot tell whether "
               "anything is registered: an empty answer here is NOT evidence "
               "that the symbol has no contract.")
  "Said when the CL-SPEC package is absent.

CONCATENATE rather than a string literal broken across lines: in Common Lisp
a backslash before a newline escapes the newline INTO the string rather than
continuing the line, so the C-looking spelling would put hard newlines and
trailing spaces into every message and every JSON field carrying one.")

(defparameter +incomplete-message+
  (concatenate 'string
               "cl-spec is loaded but does not provide every name this "
               "adapter needs; see the missing list in environment. This is a "
               "version mismatch between cl-mcp and cl-spec, not a statement "
               "about the symbol.")
  "Said when cl-spec is present but a required name is missing.")

(defparameter +runtime-escaping-message+
  (concatenate 'string
               "symbol or package name would need escaping; the runtime "
               "lookup reads its argument back and could resolve a different "
               "symbol")
  "Said when the runtime join declines a name it cannot print unambiguously.")

(defparameter +symbol-is-a-property-note+
  (concatenate 'string
               "this symbol is itself a registered property; run it with "
               "property=")
  "Noted when a symbol is both a property name and a target of others.")

(defparameter +symbol-is-a-property-not-selected-note+
  (concatenate 'string
               "this symbol is itself a registered property; it was NOT "
               "selected -- run it with property=")
  "Noted on a selection that deliberately left the symbol's own property out.")

(defparameter +contract-coverage-note+
  (concatenate 'string
               "Only the named function contract ran. Its generated inputs are "
               "arguments or, for a fixture, recipes used to construct each call. "
               "Properties registered about the same symbol were not run.")
  "The limit of what an explicit contract selection covers.")

(defparameter +unverifiable-contract-note+
  (concatenate 'string
               "this cl-spec exports no refused-input reader "
               "(function-check-result-rejected), so no contract run here can "
               "reach verified: how much of the generated input the function "
               "actually saw cannot be established. Failures and "
               "counterexamples are still reported. Raising trials will not "
               "change the verdict.")
  "Said when the loaded cl-spec makes a verified contract run impossible.")

(defun %rejections-countable-p (api)
  "Return true when this cl-spec can be asked for a refused-input count.

Only the presence of the reader can be checked before a run; whether it
answers is a fact about the run, and %CONTRACT-PLIST's REJECTED-READABLE
records it there.  Both cases end in the same place -- no contract run can
reach VERIFIED -- so the note is worded for that rather than for one of them."
  (api-has-p api :check-rejected))

(defparameter +related-unknown-note+
  (concatenate 'string
               "whether any property is registered about this symbol could "
               "not be read, so this run's coverage is unknown beyond the "
               "contract.")
  "Said when the reverse index could not be consulted for a contract run.")

(defparameter +own-property-not-run-note+
  (concatenate 'string
               "this symbol is itself a registered property and was NOT run: "
               "a contract run covers the contract only. Run it with "
               "spec-check property=<this symbol> -- symbol= will not select "
               "it, because an :about selection leaves the symbol's own "
               "property out.")
  "Said by a contract run about a property registered under the same name.")

(defparameter +about-source+
  (concatenate 'string
               "cl-spec:semantic-data -> :properties-about "
               "(registry :about reverse index)")
  "Where an :ABOUT selection came from, reported so a caller can weigh it.")

(defparameter +budget-derivation-note+
  (concatenate 'string
               "derived by cl-mcp from cl-spec:property-trials and "
               "cl-spec:backend-default-trials; cl-spec does not expose the "
               "resolved budget")
  "How the trial budget was arrived at, said so a reader can question it.")

(defun unavailable-report (api-status environment)
  "Return the plist answering a call cl-spec cannot serve at all."
  (list :status (if (eq api-status :not-loaded)
                    :cl-spec-not-loaded
                    :cl-spec-incomplete)
        :verified nil
        :message (if (eq api-status :not-loaded)
                     +not-loaded-message+
                     +incomplete-message+)
        :environment environment))

;;; ---------------------------------------------------------------------------
;;; Shared helpers
;;; ---------------------------------------------------------------------------

(defun %take (list limit)
  "Return at most LIMIT elements of LIST."
  (if (and limit (> (length list) limit))
      (subseq list 0 limit)
      list))

(defun %print-bounded-form (form max-chars)
  "Return (values TEXT COMPLETE-P OMITTED-CHARS) for FORM at MAX-CHARS.

Delegates to PRINT-FORM-BOUNDED, which stops at the budget instead of
rendering the whole form and cutting.  The previous spelling measured the text
PRINTED-FOR-DIGEST had already truncated at its own million-character limit,
so a larger form reported the wrong remainder -- and reported itself complete
whenever MAX-CHARS reached that limit.  It also fed MAX-CHARS straight to
SUBSEQ as an end index, where a negative value signalled a type error that the
caller above then mislabelled."
  (print-form-bounded form (max 1 max-chars)))

(defun %plainly-printable-p (name)
  "Return true when NAME needs no escaping to be read back as itself.

CODE-DESCRIBE-SYMBOL takes a string and reads it.  Handing it the unescaped
name of a symbol containing a colon, a space or a bar would have it read a
different symbol -- or a symbol in a different package -- and report that
one's signature under this one's name.  Refusing is the only safe answer:
this join is decoration on the registry's own facts, never the identity."
  (and (plusp (length name))
       (every (lambda (character)
                (and (graphic-char-p character)
                     (not (member character '(#\: #\Space #\| #\\ #\( #\) #\"
                                              #\; #\' #\` #\, #\#)))))
              name)
       (string= name (string-upcase name))))

(defun %runtime-data (symbol)
  "Return (values RUNTIME REASON) for SYMBOL from cl-mcp's own introspection.

This is the half of specification 28's describe_symbol that cl-spec's registry
does not hold: the signature, the docstring and where the definition lives.
A symbol with no binding at all is not an error here -- a property may be
registered about a symbol that is not yet defined -- so the reason is
reported and the caller carries on."
  (let ((package (symbol-package symbol))
        (name (symbol-name symbol)))
    (cond
      ((null package)
       (values nil "symbol is uninterned and has no source to look up"))
      ((not (and (%plainly-printable-p name)
                 (%plainly-printable-p (package-name package))))
       (values nil +runtime-escaping-message+))
      (t
       (handler-case
           (multiple-value-bind (found type arglist documentation path line)
               (code-describe-symbol (format nil "~A::~A"
                                             (package-name package) name))
             (declare (ignore found))
             (values (list :type type
                           :arglist arglist
                           :documentation documentation
                           :source-file path
                           :source-line line)
                     nil))
         (error (condition)
           (values nil (princ-to-string condition))))))))

(defun %spec-summary (spec-plist)
  "Return the one-line summary of an argument's spec, or NIL when there is none.

Guarded rather than assumed to be a plist: an argument whose :SPEC is NIL --
or anything that is not a list -- must answer \"no spec\" rather than signal
into the caller's handler and take the whole listing entry down with it."
  (unless (and spec-plist (listp spec-plist))
    (return-from %spec-summary nil))
  (list :kind (getf spec-plist :kind)
        :name (let ((name (getf spec-plist :name)))
                (when name (symbol-data name)))
        :target (let ((target (getf spec-plist :target)))
                  (when target (symbol-data target)))))

(defun %property-summary (api name registry)
  "Return the listing entry for property NAME, with its body omitted.

The body and the source form are deliberately left out: PROPERTY-DATA carries
the author's whole DEFPROPERTY form, and inlining that for every property a
symbol has would make one response's size depend on how much its author
wrote.  BODY-OMITTED says so rather than leaving a reader to infer it."
  (handler-case
      (let ((data (funcall (api-fn api :property-data) name :registry registry)))
        (list :name (symbol-data name)
              :kind (getf data :kind)
              :tags (getf data :tags)
              :targets (mapcar #'symbol-data (getf data :targets))
              :documentation (getf data :documentation)
              :arguments (loop for argument in (getf data :arguments)
                               collect (list :variable
                                             (symbol-data (getf argument :variable))
                                             :spec (%spec-summary
                                                    (getf argument :spec))))
              :trials-table (let ((table (getf data :trials)))
                              (when table (printed-for-display table)))
              :shrink-enabled (getf (getf data :metadata) :shrink)
              :source-location (getf data :source-location)
              ;; The digest is derived from the data already in hand.  Left
              ;; to fetch its own, a listing of N properties made 2N calls.
              :definition-digest (definition-digest api name registry
                                                    :property data)
              :body-forms (length (getf data :body))
              :body-omitted t
              :detail-via "spec-describe kind=property"))
    (error (condition)
      (list :name (symbol-data name)
            :unavailable-reason (princ-to-string condition)))))

;;; ---------------------------------------------------------------------------
;;; spec-symbol
;;; ---------------------------------------------------------------------------

(defun symbol-report (api api-status designator &key package (include-runtime t))
  "Return the plist behind the spec-symbol tool.

Joins what cl-spec's registry knows about DESIGNATOR with what this image
knows about it (specification 27-28: describe_symbol is a join, and the half
that is a signature and a source location belongs to cl-mcp)."
  (let ((environment (environment-data api api-status)))
    (unless (eq api-status :ok)
      (return-from symbol-report (unavailable-report api-status environment)))
    (multiple-value-bind (symbol reason)
        (resolve-symbol-designator designator :package package)
      (unless symbol
        (return-from symbol-report
          (list :status :unresolved-symbol
                :reason reason
                :input designator
                :environment environment)))
      (multiple-value-bind (registry routing failure)
          (handler-case
              (let ((registry (funcall (api-fn api :registry))))
                (values registry
                        (funcall (api-fn api :semantic-data) symbol
                                 :registry registry)
                        nil))
            (error (condition) (values nil nil condition)))
        (when failure
          ;; The module answers with a status rather than signalling, and
          ;; this call was the one place that did not.  RESOLVE-CL-SPEC-API
          ;; only checks FBOUNDP, so a cl-spec whose signatures drifted
          ;; resolves to :OK and then signals a PROGRAM-ERROR out of the tool.
          (return-from symbol-report
            (list :status :internal-error
                  :symbol (symbol-data symbol)
                  :message (format nil "cl-spec signalled while reading what ~
is registered about this symbol: ~A" failure)
                  :environment environment)))
        (let ((about (getf routing :properties-about)))
        (multiple-value-bind (runtime runtime-reason)
            (if include-runtime (%runtime-data symbol) (values nil nil))
          (list :status :ok
                :symbol (symbol-data symbol)
                :runtime runtime
                :runtime-unavailable-reason
                (cond (runtime nil)
                      ((not include-runtime) "include_runtime was false")
                      (t runtime-reason))
                :registry
                (list :spec (let ((name (getf routing :spec)))
                              (when name (symbol-data name)))
                      :function-spec (let ((name (getf routing :function-spec)))
                                       (when name (symbol-data name)))
                      :property (let ((name (getf routing :property)))
                                  (when name (symbol-data name)))
                      :properties-about (mapcar #'symbol-data about))
                :properties (loop for name in about
                                  collect (%property-summary api name registry))
                :nothing-registered (not (or about
                                             (getf routing :spec)
                                             (getf routing :function-spec)
                                             (getf routing :property)))
                :notes (append
                        (list "properties_about lists direct (:about ...) registrations only")
                        (when (getf routing :property)
                          (list +symbol-is-a-property-note+))
                        (when (getf routing :function-spec)
                          (list (%contract-note api))))
                :environment environment)))))))

;;; ---------------------------------------------------------------------------
;;; spec-describe
;;; ---------------------------------------------------------------------------

(defun %describe-condition-status (api condition &optional contract-p)
  "Return the status DESCRIBE-REPORT should answer for CONDITION.

CL:UNDEFINED-FUNCTION gets its own answer here for the reason %REGISTERED-P
gives it one: cl-spec raises it on purpose for a contract whose target has not
been written, the contract IS registered, and reporting :INTERNAL-ERROR --
documented as \"this adapter failed\" -- had the describe path and the run path
disagreeing about one fact."
  (cond ((%unknown-registration-p api condition) :not-registered)
        ;; Contracts only.  cl-spec raises CL:UNDEFINED-FUNCTION on purpose
        ;; for a contract whose target has not been written; the same
        ;; condition out of PROPERTY-DATA or SPEC-DATA is a revision that
        ;; calls something this image lacks, and answering
        ;; "the function it contracts is not defined" makes a claim about the
        ;; caller's code out of an adapter fault -- which is the misdiagnosis
        ;; this clause was added to stop, in the other direction.
        ((and contract-p (typep condition 'undefined-function))
         :undefined-function)
        (t :internal-error)))

(defun %unknown-registration-p (api condition)
  "Return true when CONDITION is cl-spec saying a name is not registered.

Asked of the API's condition classes rather than of the message, and false
when the classes are unavailable: mistaking an internal failure for an absent
registration is the expensive direction, so an image whose cl-spec predates
UNKNOWN-SPEC reports the failure as a failure."
  (flet ((is-a (key)
           (let ((class (api-class api key)))
             (and class (typep condition class)))))
    (or (is-a :unknown-spec)
        (is-a :unknown-property)
        (is-a :unknown-function-spec))))

(defparameter +listing-kinds+
  '(("specs" "specs" :specs-listable (:list-specs))
    ("properties" "properties" :properties-listable (:list-properties))
    ("function-specs" "function specs" :function-specs-listable
     (:list-function-specs :function-spec-data)))
  "One row per listing half: KIND name, label, listable key, required API keys.

The kind-to-handle mapping was written four times -- the refusal message, the
reachability gate, the per-half bindings here and the renderer's notes -- and
two of those four have already disagreed in this branch: a gate that refused a
kind reading neither handle, and a tag header claiming a filter over a half
this cl-spec cannot enumerate.  One table, read by all four.

\"both\" asks for every row; any other KIND asks for the row it names.")

(defun listing-kind-wanted-p (row kind)
  "Return true when KIND asks for the listing half ROW describes."
  (or (string= kind "both") (string= kind (first row))))

(defparameter +contract-operations+
  '((:describe :function-spec-data)
    (:run :check-function :function-spec-data))
  "The cl-spec handles each contract operation needs.

Written out by hand in DESCRIBE-REPORT's gate and CHECK-REPORT's gate, which
is the arrangement +LISTING-KINDS+'s own docstring says had already disagreed
twice on this branch.  Adding a handle to one operation is an edit here, not
two ANDs no table checks.

The listing is not here: +LISTING-KINDS+ carries the handles for all three
listing halves, including the contract one, and a second row for it would be
the duplication both tables exist to remove.")

(defun contract-operation-missing (api operation)
  "Return the handles OPERATION needs that API does not have."
  (remove-if (lambda (key) (api-has-p api key))
             (rest (assoc operation +contract-operations+))))

(defun %listing-unsupported-message (missing)
  "Return the message for a listing kind this cl-spec cannot enumerate.

Names the handles the requested kind actually needs.  One sentence covering
both list functions and claiming \"nothing can be enumerated\" was two false
statements on a revision that exports one of them: the other kinds still
enumerate, and contracts enumerate through readers neither of these names."
  (format nil "this cl-spec revision does not export ~{~A~^ or ~}, so the ~
requested kind cannot be enumerated. Another kind may still list, and every ~
other spec tool still works on a name you already have."
          missing))

(defparameter +listing-coverage-note+
  (concatenate 'string
               "Everything registered in this worker's cl-spec registry. A "
               "definition whose system has not been loaded is not here, and "
               "an empty listing is not evidence that a project has no "
               "contracts.")
  "The limit of what a listing covers.")

(defun %property-listing (api name registry)
  "Return the one-line listing entry for property NAME.

Deliberately cheaper than %PROPERTY-SUMMARY: no digest, no arguments, no body
count.  A listing is the entry point for someone who does not yet know what is
here, and computing a transitive spec closure per property to answer \"what
exists\" is the shape of question that should stay cheap."
  (handler-case
      (let ((data (funcall (api-fn api :property-data) name :registry registry)))
        (list :name (symbol-data name)
              :kind (getf data :kind)
              :tags (getf data :tags)
              :targets (mapcar #'symbol-data (getf data :targets))
              :documentation (getf data :documentation)))
    (error () (list :name (symbol-data name)))))

(defun %function-spec-listing (api name registry)
  "Return the one-line listing entry for the contract registered for NAME.

Reports the parameter names and whether the contract carries a :RETURNS, which
is what tells a reader whether the entry answers \"which output must this
return\" at all.  The specs themselves stay in spec-describe: a listing is for
finding a name, not for reading a contract."
  (handler-case
      (let ((data (funcall (api-fn api :function-spec-data) name :registry registry)))
        ;; NIL is not a contract with no parameters and no :returns.  The
        ;; describe and run paths both refuse to read it as one; only the
        ;; signalling case was marked here, so a reader that answered nothing
        ;; came out as a positive claim about the contract's shape.
        (unless data (error 'unreadable-projection))
        (list :name (symbol-data name)
              :parameters (mapcar (lambda (argument)
                                    (symbol-data (getf argument :variable)))
                                  (getf data :arguments))
              :returns-specified (and (getf data :returns) t)
              :precondition-count (length (getf data :preconditions))
              :postcondition-count (length (getf data :postconditions))
              :documentation (getf data :documentation)))
    ;; Marked, not merely emptied.  An entry with no parameters and no
    ;; :RETURNS renders exactly like a genuine zero-argument contract with no
    ;; return spec, so a read that failed came out as a positive claim about
    ;; the contract -- and telling a reader whether an entry answers "which
    ;; output must this return" is the listing's whole job.
    (error () (list :name (symbol-data name) :read-failed t))))

(defun %listing-package-filter (package)
  "Return (values PACKAGE-OBJECT ERROR) for the listing's package filter."
  (if (null package)
      (values nil nil)
      (let ((found (find-package-named package)))
        (if found
            (values found nil)
            (values nil (list :status :unresolved-package
                              :message
                              (format nil "No package named ~A exists in this ~
image, so nothing can be listed from it. It was looked up, not created."
                                      package)))))))

(defun %in-package-p (name package &optional (package-mode "home"))
  "Does the registered symbol NAME match PACKAGE in the requested PACKAGE-MODE?"
  (cond ((null package) t)
        ((equal package-mode "home") (eq (symbol-package name) package))
        (t (multiple-value-bind (found status) (find-symbol (symbol-name name) package)
             (and (eq status :external) (eq found name))))))

(defun %listing-handles (row compact-p)
  "Return the readers needed for this view of a listing kind."
  (let ((handles (fourth row)))
    (if compact-p (list (first handles)) handles)))

(defun %listing-entries (names limit compact-p &optional reader)
  "Return at most LIMIT qualified names or full entries, without reading omitted definitions."
  (loop for name in (%take names limit)
        collect (cond (compact-p (getf (symbol-data name) :qualified))
                      (reader (funcall reader name))
                      (t (symbol-data name)))))

(defun list-report (api api-status &key kind package (package-mode "home") tag
                                    (detail "full") (limit 200))
  "Return the plist behind the spec-list tool.

KIND is \"specs\", \"properties\", \"function-specs\" or \"both\", and each is
gated on the cl-spec handles it actually reads.  \"specs\" needs LIST-SPECS,
\"properties\" needs LIST-PROPERTIES, \"both\" needs the two of them, and
\"function-specs\" needs neither -- it reads LIST-FUNCTION-SPECS and
FUNCTION-SPEC-DATA, whose absence is fatal to no kind: contracts are left out
and FUNCTION-SPECS-LISTABLE says so, because \"cannot look\" and \"none here\"
are different answers.

PACKAGE matches a symbol's home or its exact external identity. Compact entries
contain only qualified names. TAG applies to properties only, and a tag
no loaded code mentions is reported as unresolved rather than as an empty
result, for the same reason."
  (let ((environment (environment-data api api-status))
        (compact-p (equal detail "compact")))
    (unless (eq api-status :ok)
      (return-from list-report (unavailable-report api-status environment)))
    (unless (and (stringp kind)
                 (member kind '("specs" "properties" "function-specs" "both")
                         :test #'string=))
      (return-from list-report
        (list :status :invalid-arguments
              :message (format nil "kind must be one of specs, properties, ~
function-specs or both; got ~S" kind)
              :environment environment)))
    (let ((message (cond ((not (member package-mode '("home" "external") :test #'equal))
                          "package_mode must be home or external")
                         ((and (equal package-mode "external") (null package))
                          "package_mode external requires a package to search for exports")
                         ((not (member detail '("full" "compact") :test #'equal))
                          "detail must be full or compact for spec-list"))))
      (when message
        (return-from list-report
          (list :status :invalid-arguments :message message :environment environment))))
    ;; Gated on what THIS kind needs.  The blanket check predates
    ;; kind="function-specs", which reads neither of these two, and refused a
    ;; listing it could have produced -- while reporting
    ;; function_specs_listable true three keys later.
    ;; Refused only when NOTHING the kind asks for can be listed.  "both" is
    ;; the default kind, and failing it outright on a revision that can still
    ;; enumerate contracts reproduced the "nothing can be enumerated" answer
    ;; this gate was narrowed to stop giving.  A half it cannot list is
    ;; reported as its own null count, the way FUNCTION-SPECS-LISTABLE already
    ;; reports the third half.
    (let* ((available (remove-if-not
                       (lambda (row)
                         (every (lambda (key) (api-has-p api key))
                                (%listing-handles row compact-p)))
                       +listing-kinds+))
           (asked (remove-if-not (lambda (row) (listing-kind-wanted-p row kind))
                                 +listing-kinds+))
           (reachable (intersection asked available :test #'eq)))
      (unless reachable
        (return-from list-report
          (list :status :unsupported
                ;; Built here rather than above: it is used only on this
                ;; branch, and formatting a message for every successful
                ;; listing is work inside the caller's introspection deadline.
                ;; Only the handles that are absent.  Naming every handle
                ;; the kind reads told a caller their cl-spec does not export
                ;; a function it does export -- the statement
                ;; %CONTRACT-UNSUPPORTED-MESSAGE was rewritten to stop making.
                :message (%listing-unsupported-message
                          (mapcan
                           (lambda (row)
                             (mapcar (lambda (key)
                                       (string-downcase (symbol-name key)))
                                     (remove-if (lambda (key)
                                                  (api-has-p api key))
                                                (%listing-handles row compact-p))))
                           (set-difference asked reachable :test #'eq)))
                :environment environment)))
      (multiple-value-bind (package-object package-error)
          (%listing-package-filter package)
        (when package-error
          (return-from list-report
            (append package-error (list :environment environment))))
        (let* ((registry (funcall (api-fn api :registry)))
               (tag-keyword (and tag (find-keyword tag)))
               (want-specs (assoc "specs" asked :test #'string=))
               (want-properties (assoc "properties" asked :test #'string=))
               (want-function-specs (assoc "function-specs" asked :test #'string=))
               ;; Listed only when cl-spec can enumerate them.  Absence is
               ;; reported as its own answer below rather than as an empty
               ;; list: "this revision cannot enumerate contracts" and "there
               ;; are none" are different, and only one of them is a fact
               ;; about the project.
               ;; Off AVAILABLE, not REACHABLE.  REACHABLE is filtered to the
               ;; kind this call asked for, and these three flags answer a
               ;; question about the loaded revision: "can it enumerate this
               ;; half at all".  Read off the filtered list, kind=function-specs
               ;; reported that properties cannot be listed -- a client that
               ;; asks contracts first would conclude the revision has no
               ;; property listing and never ask again.
               (function-specs-listable (assoc "function-specs" available
                                               :test #'string=))
               (function-spec-names
                 (when (and want-function-specs function-specs-listable)
                   (remove-if-not
                    (lambda (name) (%in-package-p name package-object package-mode))
                    (funcall (api-fn api :list-function-specs) registry))))
               ;; Each half asks only for the reader it uses.  A revision
               ;; missing one of them still lists the others, and the half it
               ;; could not look at comes back as a null count beside a false
               ;; listable flag -- never as an empty list, which would say the
               ;; registry holds none.
               (specs-listable (assoc "specs" available :test #'string=))
               (properties-listable (assoc "properties" available :test #'string=))
               (spec-names
                 (when (and want-specs specs-listable)
                   (remove-if-not
                    (lambda (name) (%in-package-p name package-object package-mode))
                    (funcall (api-fn api :list-specs) registry))))
               ;; A tag needs a reader of its own, and a revision without one
               ;; cannot answer the question at all.  Falling through to an
               ;; empty list published "no property carries this tag" on the
               ;; evidence of a missing function -- the conflation the three
               ;; listable flags exist to prevent, for the one filter that had
               ;; no flag.
               (tag-filterable (or (null tag)
                                   (api-has-p api :properties-with-tag)))
               (property-names
                 (when (and want-properties properties-listable tag-filterable)
                   (remove-if-not
                    (lambda (name) (%in-package-p name package-object package-mode))
                    (cond
                      ((null tag) (funcall (api-fn api :list-properties) registry))
                      ((null tag-keyword) '())
                      (t (funcall (api-fn api :properties-with-tag)
                                  tag-keyword registry)))))))
          (list :status :ok
                :kind kind
                :detail detail
                :specs (%listing-entries spec-names limit compact-p)
                :properties (%listing-entries property-names limit compact-p
                                              (lambda (name)
                                                (%property-listing api name registry)))
                :function-specs (%listing-entries function-spec-names limit compact-p
                                                  (lambda (name)
                                                    (%function-spec-listing api name registry)))
                :function-specs-listable (and function-specs-listable t)
                :specs-listable (and specs-listable t)
                :properties-listable (and properties-listable t)
                :tag-filterable (and tag-filterable t)
                ;; NIL, not 0, for a kind that was not asked for.  The count
                ;; is a fact about the registry and the list is what this
                ;; response carries; not looking leaves the first unknown, and
                ;; reporting it as zero says the registry holds none -- the
                ;; same conflation the tag and no-properties answers go out of
                ;; their way to avoid.
                :counts (list :specs (when (and want-specs specs-listable)
                                       (length spec-names))
                              :properties (when (and want-properties
                                                     properties-listable
                                                     tag-filterable)
                                            (length property-names))
                              :function-specs (when (and want-function-specs
                                                         function-specs-listable)
                                                (length function-spec-names)))
                :truncated (or (> (length spec-names) limit)
                               (> (length property-names) limit)
                               (> (length function-spec-names) limit))
                :limit limit
                :filters (list :package (when package-object
                                          (package-name package-object))
                               :package-mode package-mode
                               :tag tag
                               ;; A tag that names no keyword in this image
                               ;; cannot be carried by any registered property,
                               ;; so an empty result is correct -- but saying
                               ;; only "empty" would read as "no property has
                               ;; it" rather than "no such tag exists here".
                               :tag-resolved (cond ((null tag) :not-requested)
                                                   (tag-keyword t)
                                                   (t nil))
                               ;; Whether the tag narrowed anything at all.  The
                               ;; text said so and the payload did not, so a
                               ;; JSON consumer reading filters.tag beside
                               ;; tag_filterable concluded the listing had been
                               ;; filtered -- the reading SELECTION.CONTRACT_
                               ;; NOT_RUN was made data to avoid.
                               :tag-applied (and tag
                                                 want-properties
                                                 properties-listable
                                                 tag-filterable
                                                 t))
                :coverage +listing-coverage-note+
                :environment environment))))))

(defparameter +function-spec-unsupported-message+
  (concatenate 'string
               "the cl-spec loaded here does not export function-spec-data, "
               "so there is nothing to project. cl-mcp will not assemble one "
               "out of the individual readers: that would duplicate cl-spec's "
               "introspection responsibility on this side of the boundary. "
               "This is a statement about the loaded revision, not about "
               "whether a contract is registered for the symbol.")
  "Said when spec-describe is asked for a function spec cl-spec cannot project.")

(defun %contract-unsupported-message (api)
  "Return the message for a contract the loaded cl-spec cannot run.

Names the handle that is actually absent.  A single sentence blaming
CHECK-FUNCTION was wrong for the revision that has it and lacks
FUNCTION-SPEC-DATA -- and its fallback, \"read it with spec-describe\", is the
one operation that revision cannot do either.  The whole point of the wording
is that it is a statement about the loaded revision, so it has to name the
right fact about it."
  (let ((missing (mapcar (lambda (key) (string-downcase (symbol-name key)))
                         (contract-operation-missing api :run))))
    (format nil "the cl-spec loaded here does not export ~{~A~^ or ~}, so a ~
contract cannot be executed.~@[ ~A~]"
            missing
            (when (api-has-p api :function-spec-data)
              (concatenate 'string
                           "Its text can still be read with spec-describe "
                           "kind=function-spec.")))))

(defun %contract-note (api &key not-run)
  "Return the note about a contract registered for a symbol, matched to the API.

NOT-RUN adds what a spec-check :ABOUT selection has to say for itself: the
contract exists and this run did not cover it.

One builder rather than two near-copies.  Every qualifier here comes off the
same pair of API answers, and every message this module prints is meant to be
a true statement about the loaded revision -- an instruction is a statement
too, so sending a caller to spec-describe kind=function-spec on a cl-spec with
no FUNCTION-SPEC-DATA is a dead end issued by the one place that can see it is
one.  Written twice, a wording or capability fix reached one copy and not the
other."
  (let ((readable (api-has-p api :function-spec-data))
        (runnable (api-has-p api :check-function)))
    (concatenate
     'string
     (if not-run
         (concatenate 'string
                      "a function spec is registered for this symbol and was "
                      "NOT run: an :about selection covers properties only. ")
         "a function spec is registered for this symbol. ")
     (cond
       ((and readable runnable)
        (concatenate 'string
                     "Read it with spec-describe kind=function-spec, run it "
                     "with spec-check function=<this symbol>. It says which "
                     "inputs the function accepts and which output it must "
                     "return, which the properties about it do not."))
       (readable
        (concatenate 'string
                     "Read it with spec-describe kind=function-spec. The "
                     "loaded cl-spec cannot run it -- it exports no "
                     "check-function."))
       (t
        (concatenate 'string
                     "The loaded cl-spec exports no function-spec-data, so "
                     "this adapter can neither project nor run it."))))))

(defun %spec-tree (spec-plist)
  "Return SPEC-PLIST with its symbols externalized, or NIL when there is none.

Kept as a projection of cl-spec's own SPEC-DATA rather than a re-derivation:
every key here comes straight across, and nothing is computed on this side.

The guard tests for a non-empty list, not merely for a list.  LISTP is true of
NIL, so an argument with no spec used to render as a full node of nulls whose
source_form was the literal string \"NIL\" -- a spec nobody wrote, described
to the caller as one that exists."
  (when (and spec-plist (listp spec-plist))
    (list :kind (getf spec-plist :kind)
          :name (let ((name (getf spec-plist :name)))
                  (when name (symbol-data name)))
          ;; Where a custom whole-argument generator is recorded.  Measured:
          ;; an :ARGUMENT-SCHEMA tuple node comes back as
          ;; (:KIND :TUPLE :GENERATOR SCRIPTED-ARGUMENTS ...), and dropping
          ;; this key lost the only statement that the inputs are scripted
          ;; rather than drawn.
          :generator (let ((generator (getf spec-plist :generator)))
                       (when generator (symbol-data generator)))
          :target (let ((target (getf spec-plist :target)))
                    (when target (symbol-data target)))
          :type (let ((type (getf spec-plist :type)))
                  (when type (printed-for-display type)))
          :predicate (let ((predicate (getf spec-plist :predicate)))
                       (when predicate (printed-for-display predicate)))
          :values (let ((values (getf spec-plist :values)))
                    (when values (printed-for-display values)))
          :base-type (let ((base (getf spec-plist :base-type)))
                       (when base (printed-for-display base)))
          :min (%range-bound (getf spec-plist :min) (getf spec-plist :kind))
          :max (%range-bound (getf spec-plist :max) (getf spec-plist :kind))
          :class-name (let ((name (getf spec-plist :class-name)))
                        (when name (symbol-data name)))
          :source-form (printed-for-display (getf spec-plist :source-form))
          :source-location (getf spec-plist :source-location)
          :children (mapcar #'%spec-tree (getf spec-plist :children)))))

(defun %range-bound (value kind)
  "Return a range end as text, or NIL when the node has no such end.

cl-spec spells an open end :UNBOUNDED.  Mapped back to the * the author wrote,
here rather than in a renderer, so the text and the JSON agree and neither has
to know the IR's word for it.

On a RANGE node an absent end is an open end, so NIL maps to * as well.  A
revision that spells one that way -- and this adapter exists to tolerate
revisions -- would otherwise give (range integer 0 *) one printable bound, and
a renderer showing only the pair it could complete would drop the 0 with it:
a wider input domain than the author wrote, silently.  On any other node there
is no end to report and NIL stays NIL."
  (cond ((eq :unbounded value) "*")
        (value (printed-for-display value))
        ((eq :range kind) "*")))

(defun %contract-arguments (arguments)
  "Return one contract argument list as report plists.

An absent :KIND means :REQUIRED and is normalized to it rather than published
as null.  FUNCTION-SPEC-DATA omits the key for a required argument -- measured,
and its source reads (unless (eq :required (argument-binding-kind binding)))
-- so null here would leave a reader unable to tell a required argument from a
revision that does not report kinds at all.  This normalization is a statement
about version 1 only; the caller refuses any other version before reaching it."
  (loop for argument in arguments
        collect (list :variable (symbol-data (getf argument :variable))
                      :spec (%spec-tree (getf argument :spec))
                      :kind (or (getf argument :kind) :required)
                      :supplied-p (let ((name (getf argument :supplied-p)))
                                    (when name (symbol-data name)))
                      :keyword (getf argument :keyword))))

(defun %clause-text (forms max-chars)
  "Return (values TEXT COMPLETE-P OMITTED-CHARS) for one clause's FORMS.

A contract clause -- :PRE, :POST, :STATE-POST -- is a list of forms that must
all hold, and printing the bare list hands a reader something that cannot be
pasted back: (FORM FORM) reads as a call of the first.  One form prints as
itself and several print as (AND ...), which is what the clause means and what
a reader can evaluate.

Every clause is bounded and reports its cut, because a clause silently cut at
MAX-CHARS reads as the whole condition: a reader takes it for the contract and
concludes the definition admits inputs it refuses, or requires less than it
does.

No forms answers COMPLETE-P :NOT-APPLICABLE -- \"this definition has no such
clause\" -- which is the third answer a boolean cannot give, and distinct from
a clause that is there and was cut."
  (if forms
      (%print-bounded-form (if (null (rest forms))
                               (first forms)
                               (cons 'and forms))
                           max-chars)
      (values nil :not-applicable nil)))

(defun %contract-capture (bindings max-chars)
  "Return a contract's :CAPTURE declarations, bounded.

These are the forms as written, never the values a run observed: projecting
this list runs no capture form."
  (loop for binding in bindings
        collect (multiple-value-bind (text complete omitted)
                    (%print-bounded-form (getf binding :form) max-chars)
                  (list :name (symbol-data (getf binding :name))
                        :form text
                        :form-complete complete
                        :form-omitted-chars omitted))))

(defun exact-case-selector (name)
  "Return a selector for the keyword NAME that identifies it in any contract.
Use readable keyword syntax for an empty name and for names beginning with a colon,
so the empty keyword also has a non-empty selector and that syntax stays unambiguous."
  (let ((spelling (symbol-name name)))
    (if (or (zerop (length spelling)) (char= (char spelling 0) #\:))
        (with-standard-io-syntax (prin1-to-string name))
        spelling)))

(defun case-selectors (cases)
  "Return a selector for each case row, preserving order and keyword identity.
An ordinary, unambiguous name uses its familiar lowercase spelling. Case-folding
collisions keep the exact names so each displayed selector retrieves its own guard."
  (let ((names (loop for case in cases collect (exact-case-selector (getf case :name))))
        (counts (make-hash-table :test #'equalp)))
    (dolist (name names)
      (incf (gethash name counts 0)))
    (loop for name in names
          collect (if (or (> (gethash name counts) 1) (char= (char name 0) #\:))
                      name
                      (string-downcase name)))))

(defun %contract-cases (cases max-chars &optional (selectors (case-selectors cases)))
  "Return a contract's ordered named cases as report plists.

Order is the contract's, because case selection is exclusive and the author
wrote them in the order they are tried.  Guards and postconditions are the
source forms; their compiled counterparts are not projected and are not run.

:POSTCONDITIONS and :STATE-POST are both clauses and both go through
%CLAUSE-TEXT, so each arrives as a form a reader can paste back and each
carries the complete/omitted pair beside it.  A :STATE-POST that was cut with
no such pair is a clause a reader takes for the whole condition."
  (loop for case in cases for selector in selectors
        collect
        (multiple-value-bind (guard guard-complete guard-omitted)
            (%print-bounded-form (getf case :when) max-chars)
          (multiple-value-bind (post-text post-complete post-omitted)
              (%clause-text (getf case :postconditions) max-chars)
            (multiple-value-bind (state-text state-complete state-omitted)
                (%clause-text (getf case :state-post) max-chars)
              (list :name (getf case :name) :selector selector
                    :documentation (getf case :documentation)
                    :guard guard
                    :guard-complete guard-complete
                    :guard-omitted-chars guard-omitted
                    :outcome (getf case :outcome)
                    :returns (%spec-tree (getf case :returns))
                    :signals (%spec-tree (getf case :signals))
                    :postconditions post-text
                    :postconditions-complete post-complete
                    :postconditions-omitted-chars post-omitted
                    :post-value-variables
                    (mapcar #'symbol-data (getf case :post-value-variables))
                    :state-post state-text
                    :state-post-complete state-complete
                    :state-post-omitted-chars state-omitted))))))

(defun %focused-function-spec (name data max-chars case-name)
  "Summarize validated contract DATA or expand just the case named by CASE-NAME."
  (let* ((cases (getf data :cases))
         (selectors (case-selectors cases)))
    (if case-name
        (let* ((matches (loop for row in cases for selector in selectors
                              when (string-equal case-name selector) collect (cons selector row)))
               (selected (or (assoc case-name matches :test #'string=)
                             (and (null (rest matches)) (first matches)))))
          (if selected
              (list :status :ok :kind "function-spec" :name (symbol-data name)
                    :detail "case" :selected-case (car selected)
                    :case-selection (getf data :case-selection)
                    :cases (%contract-cases (list (cdr selected)) max-chars (list (car selected))))
              (list :status :invalid-arguments :kind "function-spec" :name (symbol-data name)
                    :message (cond (matches
                                    (format nil "Ambiguous case ~S. Use an exact spelling from ~
~{~S~^, ~}." case-name (mapcar #'car matches)))
                                   (cases
                                    (format nil "Unknown case ~S. Choose one of ~{~S~^, ~}."
                                            case-name selectors))
                                   (t (format nil "This contract declares no named cases. ~
Omit case ~S." case-name))))))
        (list :status :ok :kind "function-spec" :name (symbol-data name) :detail "summary"
              :arguments (%contract-arguments (getf data :arguments))
              :outcome (cond (cases :cases)
                             ((getf data :returns) :returns)
                             ((getf data :signals) :signals)
                             (t :unspecified))
              :returns (%spec-tree (getf data :returns))
              :signals (%spec-tree (getf data :signals))
              :fixture-present (and (getf data :fixture) t)
              :case-selection (getf data :case-selection)
              :cases (loop for row in cases for selector in selectors
                           collect (list :name (getf row :name) :selector selector
                                         :outcome (getf row :outcome)))))))

(defun %describe-function-spec (api name registry max-chars &key (detail "full") case-name)
  "Return the detail plist for the contract registered for NAME.

Built from cl-spec's own FUNCTION-SPEC-DATA.  The two halves a caller asks
about before editing a function -- which inputs are accepted, which output is
required -- are cl-spec's answer to give, not this adapter's to assemble.

Nothing here runs contract code.  FUNCTION-SPEC-DATA projects no compiled
guard, capture form, post form or state-post form, so describing a contract
cannot call the target, its :PRE, its captures, its case guards or any of its
post forms.

A record whose schema version this adapter does not know is refused rather than
read under version 1's rules -- an absent :KIND means :REQUIRED in version 1
and may mean anything in a later one."
  (let ((data (funcall (api-fn api :function-spec-data) name :registry registry)))
    (multiple-value-bind (status reason)
        (validate-versioned-record data :expected-record-kind :definition
                                        :expected-entity-kind :function-spec)
      (when (eq :unsupported-schema status)
        (return-from %describe-function-spec
          (list :status :unsupported :kind "function-spec" :name (symbol-data name)
                :message (format nil "cl-spec returned this contract under ~
schema version ~A, which this cl-mcp does not know. Its fields are not read ~
under version 1's rules, because an absent key means different things between ~
versions." reason))))
      (when (eq :malformed status)
        (return-from %describe-function-spec
          (list :status :unsupported :kind "function-spec" :name (symbol-data name)
                :message (format nil "cl-spec returned a contract projection ~
this adapter cannot read: ~A. An empty description would read as a contract ~
with no arguments and no :returns." reason)))))
    (when (or case-name (equal detail "summary"))
      (return-from %describe-function-spec (%focused-function-spec name data max-chars case-name)))
    (flet ((clause (forms)
             (multiple-value-list (%clause-text forms max-chars))))
      (let ((pre (clause (getf data :preconditions)))
            (post (clause (getf data :postconditions)))
            (state-post (clause (getf data :state-post))))
        (multiple-value-bind (source source-complete source-omitted)
            (%print-bounded-form (getf data :source-form) max-chars)
          (multiple-value-bind (digest complete)
              (definition-digest api name registry :property data)
            (list :core-schema (core-schema-data data)
                  :core-record (project-core-record
                                data :function-spec-data
                                :expected-record-kind :definition
                                :expected-entity-kind :function-spec
                                :max-chars max-chars)
                  :status :ok
                  :kind "function-spec"
                  :name (symbol-data name)
                  :documentation (getf data :documentation)
                  :arguments (%contract-arguments (getf data :arguments))
                  :argument-generator
                  (let ((generator (getf data :argument-generator)))
                    (when generator (symbol-data generator)))
                  :argument-schema (%spec-tree (getf data :argument-schema))
                  :returns (%spec-tree (getf data :returns))
                  :signals (%spec-tree (getf data :signals))
                  :post-value-variables
                  (mapcar #'symbol-data (getf data :post-value-variables))
                  :capture (%contract-capture (getf data :capture) max-chars)
                  :state-post (first state-post)
                  :state-post-complete (second state-post)
                  :state-post-omitted-chars (third state-post)
                  :case-selection (getf data :case-selection)
                  :cases (%contract-cases (getf data :cases) max-chars)
                  :preconditions (first pre)
                  :preconditions-complete (second pre)
                  :preconditions-omitted-chars (third pre)
                  :postconditions (first post)
                  :postconditions-complete (second post)
                  :postconditions-omitted-chars (third post)
                  :source-form source
                  :source-form-complete source-complete
                  :source-form-omitted-chars source-omitted
                  :source-location (getf data :source-location)
                  :definition-digest digest
                  :definition-digest-complete complete
                  :definition-digest-covers :contract)))))))

(defun %describe-property (api name registry max-chars)
  "Return the detail plist for property NAME."
  (let ((data (funcall (api-fn api :property-data) name :registry registry)))
    (multiple-value-bind (body complete omitted)
        (%print-bounded-form (getf data :body) max-chars)
      (multiple-value-bind (source source-complete source-omitted)
          (%print-bounded-form (getf data :source-form) max-chars)
        (list :core-schema (core-schema-data data)
              :status :ok
              :kind "property"
              :name (symbol-data name)
              :property-kind (getf data :kind)
              :tags (getf data :tags)
              :targets (mapcar #'symbol-data (getf data :targets))
              :documentation (getf data :documentation)
              :trials-table (let ((table (getf data :trials)))
                              (when table (printed-for-display table)))
              :shrink-enabled (getf (getf data :metadata) :shrink)
              :arguments (loop for argument in (getf data :arguments)
                               collect (list :variable
                                             (symbol-data (getf argument :variable))
                                             :spec (%spec-tree (getf argument :spec))))
              :body body
              :body-complete complete
              :body-omitted-chars omitted
              :source-form source
              :source-form-complete source-complete
              :source-form-omitted-chars source-omitted
              :source-location (getf data :source-location)
              ;; The plist this function already read.  Without it the digest
              ;; reads PROPERTY-DATA a second time and re-normalizes every
              ;; argument spec -- the 2N that :PROPERTY exists to avoid, in
              ;; the one describe path that was not passing it.
              :definition-digest (definition-digest api name registry
                                                    :property data))))))

(defun %describe-spec (api name registry max-chars)
  "Return the detail plist for spec NAME."
  (let ((data (funcall (api-fn api :spec-data) name :registry registry)))
    (multiple-value-bind (source complete omitted)
        (%print-bounded-form (getf data :source-form) max-chars)
      (list :core-schema (core-schema-data data)
            :status :ok
            :kind "spec"
            :name (symbol-data name)
            :spec (%spec-tree data)
            :source-form source
            :source-form-complete complete
            :source-form-omitted-chars omitted
            :source-location (getf data :source-location)))))

(defun describe-report (api api-status kind name &key package (max-chars 8000)
                                                 (detail "full") ((:case case-name)))
  "Return the plist behind the spec-describe tool.

KIND is \"property\", \"spec\" or \"function-spec\"."
  (let ((environment (environment-data api api-status)))
    (unless (eq api-status :ok)
      (return-from describe-report (unavailable-report api-status environment)))
    (unless (and (stringp kind)
                 (member kind '("property" "spec" "function-spec") :test #'string=))
      (return-from describe-report
        (list :status :invalid-arguments
              :message (format nil "kind must be one of property, spec or ~
function-spec; got ~S" kind)
              :environment environment)))
    (let ((message (cond ((not (member detail '("full" "summary") :test #'equal))
                          "detail must be full or summary for spec-describe")
                         ((and case-name
                               (not (and (stringp case-name) (plusp (length case-name)))))
                          "case must be a non-empty string naming a declared case")
                         ((and (not (equal kind "function-spec"))
                               (or case-name (equal detail "summary")))
                          "case and detail=summary require kind=function-spec"))))
      (when message
        (return-from describe-report
          (list :status :invalid-arguments :message message :environment environment))))
    (multiple-value-bind (symbol reason)
        (resolve-symbol-designator name :package package)
      (unless symbol
        (return-from describe-report
          (list :status :unresolved-symbol :reason reason :input name
                :environment environment)))
      (when (and (string= kind "function-spec")
                 (contract-operation-missing api :describe))
        (return-from describe-report
          (list :status :unsupported
                :name (symbol-data symbol)
                :message +function-spec-unsupported-message+
                :environment environment)))
      (handler-case
          (let ((registry (funcall (api-fn api :registry))))
            (append (cond
                      ((string= kind "property")
                       (%describe-property api symbol registry max-chars))
                      ((string= kind "function-spec")
                       (%describe-function-spec api symbol registry max-chars
                                                :detail detail :case-name case-name))
                      (t (%describe-spec api symbol registry max-chars)))
                    (list :environment environment)))
        (error (condition)
          ;; Only cl-spec's own "no such name" conditions become
          ;; :NOT-REGISTERED.  A blanket mapping reported every internal
          ;; failure -- a bad argument, a printer error, a malformed
          ;; :ARGUMENTS entry -- as the absence of a registration, which is
          ;; exactly the false negative this file exists to prevent.
          (list :status (%describe-condition-status
                         api condition (string= kind "function-spec"))
                :kind kind
                :name (symbol-data symbol)
                :message (princ-to-string condition)
                :environment environment))))))

;;; ---------------------------------------------------------------------------
;;; spec-check
;;; ---------------------------------------------------------------------------

(defvar *default-check-timeout-seconds* 60
  "Whole-call budget a spec-check uses when the caller names none.

Whole-call rather than per-property because the proxy reads the same
timeout_seconds to decide how long to wait for the worker's answer
(SRC/PROXY.LISP, %EFFECTIVE-RPC-TIMEOUT).  A per-property figure would let a
selection of five properties outlive the proxy's patience, and a proxy timeout
is not a timeout report: it kills the worker and resets the session.")

(defparameter *minimum-run-budget-seconds* 0.05
  "Budget below which a property is reported as not run rather than started.

Starting a run with a few milliseconds left produces a timeout that says
nothing about the property, and costs a thread to say it.")

(defparameter +backend-missing-message+
  (concatenate 'string
               "No cl-spec generator backend is installed, so no property can "
               "be executed. Run load-system with system "
               "\"cl-spec/check-it\". Nothing was executed: this is NOT a "
               "successful verification.")
  "Said when execution is requested with *GENERATOR-BACKEND* unset.")

(defparameter +about-coverage-note+
  (concatenate 'string
               "Direct (:about ...) registrations only. Callers, "
               "generic-function methods, macro users and shared mutable "
               "state are NOT analysed. This is not a change impact analysis "
               "(cl-spec specification 31 and 72.5).")
  "The limit of what the :about reverse index can be said to cover.")

(defparameter +explicit-coverage-note+
  (concatenate 'string
               "Only the property named. Nothing else was selected, and "
               "nothing else was checked.")
  "The limit of what an explicit single-property run covers.")

(defparameter +shrink-note+
  (concatenate 'string
               "Backend-searched reduction. NOT a guaranteed global minimum, "
               "and the backend does not report whether shrinking completed, "
               "exhausted its budget or was interrupted (cl-spec "
               "specification 16 and 72.4).")
  "What a shrunk counterexample does and does not mean.")

(defparameter +reproduce-scope-note+
  (concatenate 'string
               "Regenerates the trial sequence from this seed under the same "
               "definitions, backend, profile and image. It does NOT "
               "reproduce the code revision, external I/O, the clock, or "
               "shared mutable state. This is regeneration, not replay of a "
               "saved counterexample against a fixed implementation (cl-spec "
               "specification 15 and 72.3).")
  "What a seed does and does not fix.")

(defparameter +zero-properties-message+
  (concatenate 'string
               "0 properties selected -- this is NOT a successful "
               "verification. Nothing was executed, and a registry with no "
               "property registered about this symbol says nothing about "
               "whether it is correct.")
  "Said when a selection comes back empty.")

(defparameter +options-note+
  (concatenate 'string
               "cl-mcp passes no backend options, so a re-run under the same "
               "seed and profile cannot silently differ in them.")
  "Why the options field is always null.")

(defparameter +budget-exhausted-message+
  (concatenate 'string
               "the whole-call timeout_seconds budget was spent before this "
               "property started; nothing about it was checked")
  "Said for a property the budget never reached.")

(defparameter +timeout-leaked-message+
  (concatenate 'string
               "the property run exceeded its deadline and could not be "
               "stopped: it is still executing in this worker and may hold "
               "locks. Use pool-kill-worker to get a fresh worker before "
               "retrying.")
  "Said for a timeout whose run thread outlived every attempt to stop it.")

(defparameter +timeout-stopped-message+
  (concatenate 'string
               "the property run exceeded its deadline and its run thread was "
               "stopped. Nothing was proved or disproved; retry with a larger "
               "timeout_seconds if the property legitimately needs longer.")
  "Said for a timeout whose run thread was stopped cleanly.")

(defparameter +worker-reuse-unknown-message+
  (concatenate 'string
               "A property run was stopped at its deadline. Its thread is "
               "gone, but nothing here can show that the state it was "
               "changing was restored: cl-spec runs no cleanup this adapter "
               "can observe, and an unwound property may have left shared "
               "state part-way. Treat this image as unknown for later "
               "verification (cl-spec specification 72.4). With a worker "
               "pool, use pool-kill-worker before trusting a later result in "
               "this session; running inline (MCP_NO_WORKER_POOL), restart "
               "the process.")
  "Said after any timeout whose thread was stopped.")

(defparameter +worker-reuse-unsafe-message+
  (concatenate 'string
               "A property run could not be stopped and is still executing "
               "in this image, holding whatever locks it had. Do not reuse "
               "it: with a worker pool, use pool-kill-worker; running inline "
               "(MCP_NO_WORKER_POOL), restart the process.")
  "Said when a run thread outlived every attempt to stop it.")

(defparameter +seed-needs-one-property-message+
  (concatenate 'string
               "seed reproduces a single property run; the selection holds "
               "more than one property. Name one with property= instead.")
  "Said when a seed arrives alongside a multi-property selection.")

(defun %resolve-profile (profile)
  "Return (values KEYWORD NIL) for the profile named by PROFILE.

PROFILE arrives as text from outside the image, so the keyword is looked up
rather than interned.  A profile no loaded code mentions cannot be interned
either, which means no property's :TRIALS table can name it -- running under
it would silently fall back to the backend default while the response claimed
the requested profile.  Refusing is the honest answer."
  (let* ((name (string-upcase (or profile "normal")))
         (keyword (find-symbol name "KEYWORD")))
    (if keyword
        (values keyword nil)
        (values nil
                (format nil
                        "profile ~S names no keyword present in this image, so ~
no registered property can select a trial count for it. Use a profile that ~
appears in the property's trials table (see spec-describe)."
                        profile)))))

(defun %registered-p (api data-key name registry)
  "Return (values FOUND-P MESSAGE DATA STATUS) for NAME under DATA-KEY.

DATA-KEY is :PROPERTY-DATA or :FUNCTION-SPEC-DATA.  Every error is read as
\"not registered\", which is true of cl-spec's unknown-name conditions and an
approximation for anything else it might signal; the message is carried so the
approximation is at least visible.

DATA is the projection the probe already paid for.  Handed back rather than
thrown away: the caller reads the same definition again a few frames later,
and FUNCTION-SPEC-DATA normalizes every argument spec and the return spec on
each call.  Same reason DEFINITION-DIGEST takes a :PROPERTY."
  (handler-case
      (values t nil (funcall (api-fn api data-key) name :registry registry))
    ;; CL:UNDEFINED-FUNCTION gets its own status rather than being read as
    ;; "not registered".  cl-spec raises it on purpose for a contract whose
    ;; target has not been written yet -- the contract IS registered, and the
    ;; run path already answers :UNDEFINED-FUNCTION for the same condition.
    ;; Answering not-registered here made the two paths disagree about one
    ;; fact, and told the caller to register something they already had.
    (undefined-function (condition)
      (values nil (princ-to-string condition) nil
              ;; Only a contract's reader raises this on purpose; out of
              ;; PROPERTY-DATA it is a fault in the revision, not a fact about
              ;; the caller's code.
              (if (eq data-key :function-spec-data)
                  :undefined-function
                  :not-registered)))
    (error (condition)
      (values nil (princ-to-string condition) nil :not-registered))))

(defun %select-named (api designator package registry
                      &key data-key mode requested-key source coverage)
  "Return (values NAMES SELECTION ERROR DATA) for one explicitly named definition.

Serves both explicit selections -- a property by name and a contract by name.
They resolve, check and describe identically, and differ only in the reader
they ask and the five literals they put in the selection plist; kept apart,
each fix to one had to be remembered for the other.

DATA is the definition the registration check already read, passed on so the
facts derived from it next need not read it again.  It belongs to the single
name in NAMES and to no other."
  (multiple-value-bind (name reason)
      (resolve-symbol-designator designator :package package)
    (if (null name)
        (values nil nil (list :status :unresolved-symbol :reason reason
                              :input designator))
        (multiple-value-bind (found-p message data status)
            (%registered-p api data-key name registry)
          (if (not found-p)
              (values nil nil (list :status (or status :not-registered)
                                    :name (symbol-data name)
                                    :message message))
              (values (list name)
                      (list :mode mode
                            ;; The keyword, beside the display string.  A
                            ;; renderer that decides "contract or property"
                            ;; by matching MODE's text is one typo from
                            ;; calling a contract a property while every
                            ;; other line still treats it as a contract --
                            ;; which is how a fixture written with mode
                            ;; "function" hid that branch from the suite.
                            :kind (if (eq requested-key :function)
                                      :contract
                                      :property)
                            :requested (list requested-key (symbol-data name))
                            :selected (list (symbol-data name))
                            :count 1
                            :source source
                            :coverage coverage)
                      nil
                      data))))))

(defun %select-about (api symbol package registry)
  "Return (values NAMES SELECTION ERROR) for an :ABOUT reverse-index request."
  (multiple-value-bind (name reason)
      (resolve-symbol-designator symbol :package package)
    (if (null name)
        (values nil nil (list :status :unresolved-symbol :reason reason
                              :input symbol))
        (let* ((routing (handler-case
                            (funcall (api-fn api :semantic-data) name
                                     :registry registry)
                          (error (condition)
                            (return-from %select-about
                              (values nil nil
                                      (list :status :internal-error
                                            :name (symbol-data name)
                                            :message
                                            (format nil "cl-spec signalled ~
while listing the properties about this symbol: ~A" condition)))))))
               (about (getf routing :properties-about)))
          (values about
                  (list :mode "about"
                        ;; The keyword every consumer of this plist reads --
                        ;; %SELECTION-NOUN among them, which would otherwise
                        ;; reach the property branch by falling through rather
                        ;; than by being told.
                        :kind :property
                        :requested (list :symbol (symbol-data name))
                        :selected (mapcar #'symbol-data about)
                        :count (length about)
                        :source +about-source+
                        :coverage +about-coverage-note+
                        ;; Carried as a name, not only as prose in a note, so
                        ;; the headline can say it and a JSON consumer can act
                        ;; on it.  A note several lines under a bare "VERIFIED"
                        ;; is read after the reader has already stopped.
                        ;; Named only when this cl-spec could run it.  The
                        ;; prose note qualifies itself for a revision that
                        ;; cannot; the headline, the gap and this field are
                        ;; the channels added so the fact need not be read out
                        ;; of prose, and they were sending the caller to an
                        ;; operation CHECK-REPORT answers :unsupported.
                        ;; The symbol's own property, as data.  The mirror
                        ;; direction reports it in three channels; here it
                        ;; lived only in a note several lines under a bare
                        ;; verdict, which is the reading those channels exist
                        ;; to stop.
                        :own-property-not-run (let ((own (getf routing :property)))
                                                (when own (symbol-data own)))
                        :contract-not-run (let ((contract
                                                  (getf routing :function-spec)))
                                            (when (and contract
                                                       (not (contract-operation-missing
                                                             api :run)))
                                              (symbol-data contract)))
                        :notes (append
                                (when (getf routing :property)
                                  (list +symbol-is-a-property-not-selected-note+))
                                (when (getf routing :function-spec)
                                  (list (%contract-note api :not-run t)))))
                  nil)))))

(defparameter +trials-needs-a-contract-message+
  (concatenate 'string
               "trials applies to a contract run (function=...) only. A "
               "property's trial count comes from its own :trials table, "
               "selected by profile; cl-spec's run-property takes no override, "
               "so honouring trials here would report a budget the run did not "
               "use.")
  "Said when trials is given for a property selection.")

(defparameter +profile-needs-a-property-message+
  (concatenate 'string
               "profile applies to a property run only. A contract has no "
               ":trials table for a profile to select from, and cl-spec's "
               "check-function takes no profile, so honouring it here would "
               "report a profile the run did not use -- the mirror of why "
               "trials is refused with property=. Size a contract run with "
               "trials= instead.")
  "Said when profile is given for a contract selection.")

(defun %target-argument-error (property symbol function trials profile)
  "Return the plist for a bad target selection, or NIL when it is fine.

Checked before cl-spec is consulted.  Naming more than one or none of them is
a mistake in the call itself, and answering \"cl-spec is not loaded\" would
send the caller to fix the wrong thing -- the same reason SPEC-ENTRY validates
the seed before it resolves the API.

TRIALS and PROFILE sit here for that same reason, and as a pair: each sizes
one kind of run and neither reaches the other, so accepting either against the
wrong target would publish a budget or a profile the run never used.  PROFILE
is the caller's own word, NIL when none was given, so a contract run is
refused only for a profile that was actually asked for."
  (let ((given (count-if-not #'null (list property symbol function))))
    (cond
      ((> given 1)
       (list :status :invalid-arguments
             :message "give exactly one of property, symbol or function"))
      ((zerop given)
       (list :status :invalid-arguments
             :message "give one of property, symbol or function"))
      ((and trials (not function))
       (list :status :invalid-arguments
             :message +trials-needs-a-contract-message+))
      ((and profile function)
       (list :status :invalid-arguments
             :message +profile-needs-a-property-message+)))))

(defun %properties-about (api name registry)
  "Return the properties registered (:about NAME), as symbol plists.

Read for a contract selection so the response can say which properties it left
alone.  The mirror of what an :ABOUT selection reports about the contract it
did not run: both are coverage a caller would otherwise have to infer from
prose, and the argument for naming one is the argument for naming the other."
  (handler-case
      (let ((routing (funcall (api-fn api :semantic-data) name
                              :registry registry)))
        ;; :PROPERTY as well as :PROPERTIES-ABOUT.  A symbol can be both a
        ;; contract's subject and a property in its own name, and the :ABOUT
        ;; path reports that direction explicitly -- dropping it here let a
        ;; contract run answer "nothing else was left unrun" about a property
        ;; of the same name, off a routing table already in hand.
        ;; Three values: the :ABOUT registrations, and separately the
        ;; property registered under the symbol's own name.  Folded together
        ;; they were counted as :ABOUT ones and the note sent the caller to
        ;; spec-check symbol=, the selection that deliberately excludes the
        ;; symbol's own property -- an instruction that returns nothing.
        (values (mapcar #'symbol-data (getf routing :properties-about))
                t
                (let ((own (getf routing :property)))
                  (when own (symbol-data own)))))
    ;; (values NIL NIL) rather than NIL: an empty list here says the symbol has
    ;; no properties registered about it, and a read that failed has no
    ;; evidence for that.  Reported as its own fact, the way every sibling in
    ;; this module is -- FUNCTION-SPECS-LISTABLE, REJECTED-MEASURED,
    ;; FAILURE-REASON-READABLE, HAS-PRECONDITION.
    (error () (values nil nil nil))))

(defun %select-properties (api property symbol function package registry)
  "Return (values NAMES SELECTION ERROR KIND DATA) for the requested selection.

DATA is the definition an explicit selection already read, or NIL: an :ABOUT
selection names many and reads none of them here.

Exactly one of PROPERTY, SYMBOL and FUNCTION is supplied; %TARGET-ARGUMENT-ERROR
has already rejected the other shapes.  KIND is :PROPERTY or :CONTRACT and says
which runner the names go to.

A symbol that is itself a registered property is deliberately not added to an
:ABOUT selection, and neither is a contract registered for it: those are
different relationships, and quietly widening what gets executed would make the
reported coverage wrong.  The contract is named in a note instead, so a caller
learns it exists rather than being left to assume the run covered it."
  (cond
    (function
     (multiple-value-bind (names selection error data)
         (%select-named api function package registry
                        :data-key :function-spec-data
                        :mode "contract"
                        :requested-key :function
                        :source "explicit function argument"
                        :coverage +contract-coverage-note+)
       (values names
               (if names
                   (multiple-value-bind (about read own)
                       (%properties-about api (first names) registry)
                     (append selection
                             (list :properties-not-run about
                                   :own-property-not-run own
                                   :properties-not-run-read (and read t))
                             (list :notes
                                   (append
                                    ;; A verdict that can never flip has to
                                    ;; say so where the caller reads it, or
                                    ;; they retry with a larger trials=
                                    ;; against a gate no budget reaches.
                                    (unless (%rejections-countable-p api)
                                      (list +unverifiable-contract-note+))
                                    (when about
                                      (list (format nil "~D propert~:@P ~
registered (:about this symbol) ~:*~[~;is~:;are~] NOT covered by a contract ~
run: run them with spec-check symbol=<this symbol>."
                                                    (length about))))
                                    (when own
                                      (list +own-property-not-run-note+))
                                    (unless read
                                      (list +related-unknown-note+))))))
                   selection)
               error :contract data)))
    (property
     (multiple-value-bind (names selection error data)
         (%select-named api property package registry
                        :data-key :property-data
                        :mode "explicit"
                        :requested-key :property
                        :source "explicit property argument"
                        :coverage +explicit-coverage-note+)
       (values names selection error :property data)))
    (t
     (multiple-value-bind (names selection error)
         (%select-about api symbol package registry)
       (values names selection error :property)))))

(defun %property-facts (api name registry &optional pre-read)
  "Return the facts about property NAME a result needs to describe itself.

PRE-READ is the definition a caller has already projected, used instead of
reading it a second time.

  (:argument-count <integer-or-nil> :shrink-enabled <boolean>
   :trials-table <plist-or-nil> :known <boolean>)

Fetched once per property and threaded through, rather than read again from
PROPERTY-DATA at each point that needs one of them.  ARGUMENT-COUNT is what
separates \"this property generates no arguments, so its counterexample is
legitimately empty\" from \"no counterexample was obtained\" -- a distinction
an empty list on its own cannot carry.  :KNOWN is false when PROPERTY-DATA
could not be read at all, so a consumer is not told zero arguments when the
truth is that nothing was read."
  (handler-case
      (let ((data (or pre-read
                      (funcall (api-fn api :property-data) name
                               :registry registry))))
        ;; The same refusal %CONTRACT-FACTS makes.  Read as a real answer, a
        ;; NIL projection gives :ARGUMENT-COUNT 0 with :KNOWN T, and
        ;; %RESULT-PLIST then reports an empty counterexample as "this
        ;; property legitimately generates no arguments" rather than "nothing
        ;; was read" -- which is what :KNOWN exists to keep apart.
        (unless data (error 'unreadable-projection))
        (list :argument-count (length (getf data :arguments))
              :kind :property
              :shrink-enabled (and (getf (getf data :metadata) :shrink) t)
              :trials-table (getf data :trials)
              ;; Carried so the digest beside it does not fetch the same
              ;; plist again.
              :data data
              :known t))
    (error ()
      (list :argument-count nil :kind :property :shrink-enabled nil
            :trials-table nil :data nil :known nil))))

(define-condition unreadable-projection (error)
  ()
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (format stream "cl-spec returned no projection for this name.")))
  (:documentation "Signalled when a cl-spec reader answers NIL for a name.

Caught by the facts readers' own handler-case, which is what turns it into
:KNOWN NIL -- the state that says nothing about this definition was read,
rather than a set of answers derived from an empty plist."))

(defun %contract-facts (api name registry &optional pre-read)
  "Return the facts about the contract for NAME a result needs.

PRE-READ is the definition a caller has already projected, used instead of
reading it a second time.

The same shape %PROPERTY-FACTS returns, so everything downstream reads one
plist.  A contract has no :TRIALS table -- cl-spec's CHECK-FUNCTION takes a
count, not a profile -- and shrinking is always on, so those two are constants
here rather than things read off a definition."
  (handler-case
      (let ((data (or pre-read
                      (funcall (api-fn api :function-spec-data) name
                               :registry registry))))
        ;; A projection that came back NIL is not a contract with no arguments
        ;; and no :pre.  %DESCRIBE-FUNCTION-SPEC refuses that inference and
        ;; %FUNCTION-SPEC-LISTING carries :READ-FAILED for it; read here as a
        ;; real answer it produced four positive claims -- no :pre, every
        ;; input passed, a usable refusal count, an effective trial count --
        ;; and a verified verdict resting on them.
        (unless data (error 'unreadable-projection))
        (let ((schema (validate-versioned-record
                       data :expected-record-kind :definition
                            :expected-entity-kind :function-spec)))
          ;; A v2 contract record must not have v1's keys read off it: an
          ;; absent :KIND means :REQUIRED in v1 and may mean anything later,
          ;; and the same holds for :CASES and :PRECONDITIONS.
          (unless (eq :ok schema) (error 'unreadable-projection)))
        (list :argument-count (length (getf data :arguments))
              :kind :contract
              :shrink-enabled t
              :trials-table nil
              ;; :UNKNOWN in the error branch, not NIL.  A contract with no
              ;; :PRE refuses nothing, and saying so is different from having
              ;; failed to read whether it has one.
              :precondition-p (and (getf data :preconditions) t)
              ;; Three answers, not two.  "This contract declares no cases" and
              ;; "whether it declares any could not be read" lead to different
              ;; verdicts, and %VERIFICATION-GAPS must not guess that cases
              ;; exist in order to report their coverage unknown.
              :declares-cases (if (getf data :case-selection) t nil)
              :data data
              :known t))
    (error ()
      (list :argument-count nil :kind :contract :shrink-enabled t
            :trials-table nil :precondition-p :unknown :declares-cases :unknown
            :data nil :known nil))))

(defun %digest-facts (api name registry facts)
  "Return (:value <string-or-nil> :complete <boolean>) for NAME's digest.

Carried as one plist rather than two arguments because the pair travels
together everywhere: a digest whose input was truncated is not a digest a
caller may compare, and separating them invites reporting the value without
the caveat."
  (multiple-value-bind (value complete)
      ;; The fallback reads the definition itself, so it has to ask the reader
      ;; for the kind being run.  A symbol carrying both a property and a
      ;; contract would otherwise have the property's digest stamped on the
      ;; contract's result -- the one field whose job is to say the definition
      ;; behind this run did not move.
      (let ((data-key (if (eq :contract (getf facts :kind))
                          :function-spec-data
                          :property-data)))
        (if (getf facts :known)
            (definition-digest api name registry :property (getf facts :data)
                                                 :data-key data-key)
            (definition-digest api name registry :data-key data-key)))
    (list :value value :complete (and value complete t))))

(defun %trials-budget (api facts profile backend &optional requested)
  "Return the trial budget plist for a property described by FACTS under PROFILE.

REQUESTED, when given, is the caller's explicit trial count for a contract run.
A contract has no :TRIALS table for a profile to select from, so without this
the only reachable budget is the backend's default -- and a contract whose
failing region is a boundary needs more trials than that to reach it.

cl-spec resolves this internally in RESOLVE-TRIALS and neither exports that
function nor records the figure on a PROPERTY-RESULT, so it is derived here
from the two exported readers.  BUDGET-DERIVATION says so: a number a consumer
cannot trace back is worse than one it can question.

BACKEND is passed in rather than read here, and is the same object the run
will be given.  Reading *GENERATOR-BACKEND* separately would let the budget be
computed from one backend and the run executed under another."
  (let* ((table (getf facts :trials-table))
         (from-profile (and table (getf table profile)))
         (default (and backend
                       (handler-case
                           (funcall (api-fn api :backend-default-trials) backend)
                         (error () nil)))))
    (list :budget (or requested from-profile default)
          :budget-source (cond (requested "requested")
                               (from-profile "property-profile")
                               (default "backend-default")
                               (t "unknown"))
          :property-trials (when table (printed-for-display table))
          :backend-default default
          :budget-derivation +budget-derivation-note+)))

(defun %classify-condition (api condition)
  "Return the adapter status keyword for CONDITION.

The condition classes are looked up on the API rather than named here, so an
image whose cl-spec predates one of them degrades to a coarser status instead
of failing to load.

:INTERNAL-ERROR is the last resort and is documented as \"this adapter
failed\", so anything cl-spec raises on purpose has to be recognized before it.
A contract for a function nobody has written yet is the case that matters:
cl-spec's FUNCTION-SPEC-TARGET signals CL:UNDEFINED-FUNCTION deliberately, so
that a project can adopt cl-spec one function at a time, and reading that as
an adapter fault tells the caller cl-mcp is broken when the fact is that they
have not written the function."
  (flet ((is-a (key)
           (let ((class (api-class api key)))
             (and class (typep condition class)))))
    (cond
      ((or (is-a :no-generator-backend) (is-a :generator-unavailable))
       :generator-error)
      ((is-a :unknown-property) :not-registered)
      ;; Both ahead of :CL-SPEC-ERROR, which they specialize.
      ((is-a :unknown-function-spec) :not-registered)
      ((is-a :not-implemented) :unsupported)
      ;; Not a cl-spec condition, so it cannot be asked for by class: the
      ;; named function is absent from this image, which is a fact about the
      ;; image and not about either side of the adapter boundary.
      ((typep condition 'undefined-function) :undefined-function)
      ((is-a :cl-spec-error) :backend-error)
      ;; A cl-spec that predates the condition hierarchy, or a condition from
      ;; somewhere else entirely.  The message is the only evidence available,
      ;; and it is reported rather than interpreted -- except for the one
      ;; phrase the backend-missing condition is guaranteed to carry.
      ((search "generator backend"
               (if (request-debugger-escape-error-p condition)
                   (request-debugger-escape-error-display-text condition)
                   (princ-to-string condition)))
       :generator-error)
      (t :internal-error))))

(defun %condition-report (condition max-chars)
  "Return CONDITION's report text, retaining at most MAX-CHARS of it.

Bounded on the way out rather than printed in full and cut afterwards: a
condition signalled by a property body can carry a generated value as its
datum, and its report is then as large as that value."
  (handler-case
      (let ((stream (make-bounded-output-stream (max 1 max-chars))))
        (princ condition stream)
        (bounded-output-string stream))
    (serious-condition () "#<unprintable condition>")))

(defun %condition-data (condition &key (max-chars 2000))
  "Return CONDITION as the plist a response carries for it.

The object id lets the existing inspect-object tool reach the condition's
slots, which is where a signalled datum a caller needs is actually kept: the
report text is a rendering, not the value. Debugger escapes expose their saved
type and message; their object id names the safe wrapper holding the snapshot."
  (let ((context (when (request-debugger-escape-error-p condition)
                   (request-debugger-escape-error-context condition))))
    (list :type (if context
                    (getf context :condition-type)
                    (princ-to-string (type-of condition)))
          :message (%condition-report (if context (getf context :message) condition)
                                      max-chars)
          :object-id (ignore-errors (register-object condition)))))

(defun %named-values (plist max-value-chars)
  "Return cl-spec's {variable value} counterexample PLIST as a list of plists."
  (loop for (variable value) on plist by #'cddr
        collect (list :variable (symbol-data variable)
                      :value (externalize-value value
                                                :max-chars max-value-chars))))

(defun %core-fact (record key legacy)
  "Return one fact by the precedence rule: the record first, then the reader.

RECORD is the parsed core record's :DATA source plist, or NIL when this cl-spec
has none.  LEGACY is a thunk calling the public reader.

The rule is about which reader is CALLED, not about comparing two answers.
When the record is there it is the only thing read, so the two can never
disagree; when it is not, the reader is all there is.  That is also what makes
the existing top-level fields safe as compatibility aliases -- they are built
from this, not beside it.

Returns (VALUES FACT READABLE-P).  Most callers only want FACT and ignore the
second value, but %CONTRACT-PLIST's REJECTED and FAILURE-REASON need it: on
the record path READABLE-P is FIELD-AVAILABILITY's :COLLECTED/:ABSENT
distinction, true for a key the record declares even when its value is NIL,
false only for a key this record's schema does not carry at all.  On the
legacy path it is whatever LEGACY's own second value says -- for a thunk
built over READ-SLOT-style readers, \"the reader resolved without
signalling\" -- the same question asked a different way, so a caller that
wants a readable flag gets one with the same meaning regardless of which
path answered."
  (if record
      (values (getf record key)
              (not (eq :absent (field-availability record key))))
      (funcall legacy)))

(defun %contract-plist (api result executed max-value-chars source
                        &optional (precondition-p :unknown))
  "Return the contract-specific half of a CHECK-FUNCTION result.

Always a plist: %RESULT-PLIST decides whether a run had a contract half and
calls this only then, and %EVALUATED-P reads a non-NIL :CONTRACT as \"this was
a contract run\" -- a NIL return here would put it back on the raw trial count
this function exists to withhold.

SOURCE is %RESULT-PLIST's parsed RESULT-DATA record, or NIL when this cl-spec
has none -- the same value %CORE-FACT closes over for every other fact there.
REJECTED and FAILURE-REASON go through it here too, so a record that carries
them answers with the record's own numbers rather than a second,
independently read count sitting beside it.  EXECUTED already arrives
core-first, resolved one level up in %RESULT-PLIST before this function ever
sees it; routing REJECTED any other way would make :EFFECTIVE-TRIALS and
:REJECTION-STATUS -- whose whole premise is that cl-spec's own refusal
counter cannot be trusted -- a subtraction across two different answers to
\"how many\", which is worse than either answer alone.

REJECTED is what separates a run that checked the function from one that only
generated arguments for it: cl-spec's checker refuses inputs its :PRE does not
admit, and a trial count that includes them overstates the work.  It is
reported with REJECTED-MEASURED beside it, because a cl-spec whose readers this
adapter could not resolve gives NIL, which must not read as zero rejections.

REJECTED can exceed EXECUTED, in which case the difference is withheld and the
overshoot reported rather than published as a negative count.  cl-spec stops
counting refusals at the first failure it recognizes, but a target that
SIGNALS unwinds past that point with the counter still running, and shrinking
then re-runs the predicate over candidates its :PRE refuses.  Measured at 3
runs in 8 against a contract whose function signals inside its :PRE region,
one of them reporting 1 trial and 2 rejections.

FAILURE-REASON names which half of the contract broke; EXPLANATION carries
cl-spec's structured account of a return value that missed its spec.
EXPLANATION has no record counterpart at this level: RESULT-DATA nests an
explanation inside :FAILURE's own observation, not beside :REJECTED and
:FAILURE-REASON at the top, so it stays on the legacy reader alone."
  (flet ((read-slot (key)
           ;; (values VALUE OK-P).  Resolving the symbol is not the same as
           ;; calling it: a reader that signals -- a result type that drifted,
           ;; an argument count that moved -- also gives NIL, and a flag
           ;; recording only that the name existed then told the caller their
           ;; function was non-deterministic on the strength of an adapter
           ;; read that failed.
           (if (api-has-p api key)
               (handler-case (values (funcall (api-fn api key) result) t)
                 (error () (values nil nil)))
               (values nil nil))))
    (multiple-value-bind (reason reason-readable)
        (%core-fact source :failure-reason
                    (lambda () (read-slot :check-failure-reason)))
      (multiple-value-bind (explanation explanation-read)
          (read-slot :check-explanation)
        (multiple-value-bind (rejected rejected-readable)
            (%core-fact source :rejected (lambda () (read-slot :check-rejected)))
          (let* ((countable (and (integerp executed) (integerp rejected)))
                 (overcounted (and countable (> rejected executed)))
                 ;; A refusal reported against a contract whose projection says it
                 ;; has nothing to refuse with.  Two readers disagreeing, like the
                 ;; overcount above, and handled the same way rather than only in
                 ;; the text: a subtraction over figures that contradict each
                 ;; other is not a call count, and publishing it while the text
                 ;; says it cannot be derived leaves one response saying both.
                 (contradicted (and countable
                                   (null precondition-p)
                                   (plusp rejected)))
                 ;; One keyword for one three-valued question, decided in one
                 ;; place.  Five booleans meant the renderer re-derived which
                 ;; reason applied by testing them in an order that could not
                 ;; change -- :UNKNOWN is not NULL, so its clause had to precede
                 ;; the no-:pre one, silently -- while the gap list and the
                 ;; verdict read a sixth.  The booleans below are published from
                 ;; this, not computed beside it.
                 (rejection-status
                   ;; The countability clauses first, before every one below
                   ;; them: each of those ends in a subtraction, and cl-spec can
                   ;; report a result whose trial count is NIL -- its own
                   ;; check-function writes
                   ;; (- (or (property-result-trials result) 0) rejected) for
                   ;; that reason.  Ordered after :NO-PRECONDITION, a contract
                   ;; without a :pre reached (- NIL 0) and the TYPE-ERROR came
                   ;; back to the caller as "this adapter failed".
                   ;;
                   ;; :UNMEASURED and :TRIALS-UNCOUNTED are separate because
                   ;; they are separate sentences: one says the refusal count
                   ;; could not be read, the other that it was read and the
                   ;; trial count was not.  One keyword for both had the text
                   ;; denying a number the JSON was publishing beside it.
                   (cond ((not (integerp rejected)) :unmeasured)
                         ((not (integerp executed)) :trials-uncounted)
                         ;; Both directions.  The premise of this plist is that
                         ;; cl-spec's refusal counter cannot be trusted, and a
                         ;; count below zero passed every gate: it subtracted to
                         ;; MORE trials than the budget and carried a verified
                         ;; verdict on the difference.
                         ((minusp rejected) :negative)
                         (overcounted :overcounted)
                         ((eq :unknown precondition-p) :precondition-unknown)
                         (contradicted :contradicted)
                         ((null precondition-p) :no-precondition)
                         (t :usable)))
                 (usable (member rejection-status '(:usable :no-precondition))))
            (multiple-value-bind (explanation-text explanation-complete
                                  explanation-omitted)
                (if explanation
                    ;; %PRINT-BOUNDED-FORM, not PRINT-FORM-BOUNDED: the clamp on a
                    ;; non-positive budget lives in the wrapper, and this was the
                    ;; one bounded print in the file reaching the stream without
                    ;; it.
                    (%print-bounded-form explanation max-value-chars)
                    (values nil :not-applicable nil))
              (list ;; Only when it is a number.  A reader that answered a
                  ;; keyword or a float published that value beside a status
                  ;; saying the count could not be read -- and handed yason
                  ;; something it may refuse to serialize.
                  :rejected (when (integerp rejected) rejected)
                    :rejection-status rejection-status
                    ;; READABLE, not whether the legacy reader resolved: on
                    ;; the record path this is %CORE-FACT's own
                    ;; FIELD-AVAILABILITY check, true for a declared key even
                    ;; when its value is NIL; on the legacy path it is
                    ;; whatever READ-SLOT resolved.  Both answer the one
                    ;; question this flag exists for -- a definitive count,
                    ;; or a gap -- so a consumer sees the same meaning
                    ;; regardless of which path supplied REJECTED.
                    :rejected-measured (and rejected-readable (integerp rejected) t)
                  :rejected-readable (and rejected-readable t)
                    ;; Carried so a renderer does not describe a refusal that
                    ;; cannot happen: "0 of them refused by :pre" told the reader
                    ;; a precondition exists, on a contract written without one.
                    :precondition-p precondition-p
                    :rejected-overcounted (and overcounted t)
                    :rejected-contradicted (and contradicted t)
                    ;; The single question every consumer of this plist asks: is
                    ;; the refusal count one this response may subtract with.
                    :rejected-usable (and usable t)
                    ;; Absent, not floored, when the two cannot be subtracted: 0
                    ;; is itself a claim -- "the function was never called" --
                    ;; about a run that did call it, and the text says the number
                    ;; cannot be derived while the JSON would have said zero.
                    :effective-trials (when usable (- executed rejected))
                    :failure-reason reason
                    ;; The same READABLE question as :REJECTED-READABLE, asked
                    ;; about FAILURE-REASON: NIL is a legitimate answer -- a
                    ;; passing run, or a failing one whose counterexample did
                    ;; not reproduce -- so it cannot double as "could not ask".
                    ;; On the record path %CORE-FACT answers it from
                    ;; FIELD-AVAILABILITY; on the legacy path it is whether
                    ;; READ-SLOT resolved without signalling.
                    :failure-reason-readable (and reason-readable t)
                    :explanation explanation-text
                    :explanation-readable (and explanation-read t)
                    :explanation-complete explanation-complete
                    :explanation-omitted-chars explanation-omitted))))))))

(defun %recorded-budget (api result)
  "Return the trial budget cl-spec recorded on RESULT, or NIL.

A contract result carries the budget the run was given.  Preferred over the
figure %TRIALS-BUDGET derives, which is the adapter's reconstruction and says
so: when the recorded one is there, the derivation note is not the truth about
that run.  NIL for a property result, which records no budget, and for a
cl-spec that does not export the reader."
  (when (api-has-p api :check-budget)
    (handler-case (funcall (api-fn api :check-budget) result)
      (error () nil))))

(defun %result-plist (api result name kind trials digest expected-digest
                      max-value-chars facts)
  "Return the per-property plist for a cl-spec RESULT.

COUNTEREXAMPLE-STATUS and SHRINK-STATUS carry what an empty list cannot.  A
property that generates no arguments and fails has a counterexample that is
legitimately empty, and cl-spec reports it as NIL -- exactly what a run that
never reached a verdict also reports.  Reading one as the other is how a
consumer ends up believing a timeout produced a counterexample with no
arguments, or that a failure was somehow argument-free.

Every fact besides the exception below follows one precedence rule, run
through %CORE-FACT: read cl-spec's versioned RESULT-DATA record when this
cl-spec has one, and fall back to the individual reader only when it does not.
A RESULT-DATA that exists and then signals is reported as an adapter fault
rather than silently replaced by the legacy readers, which would publish a
healthy-looking response built while the versioned API was broken -- and the
same is true of a record RESULT-DATA hands back that this adapter cannot
read."
  (let* ((raw (when (api-has-p api :result-data)
                (handler-case (list :ok (funcall (api-fn api :result-data) result))
                  (error (condition) (list :failed condition)))))
         (core-status (first raw))
         (core-data (when (eq :ok core-status) (second raw)))
         (core-schema (core-schema-data core-data)))
    ;; A versioned reader that exists and then breaks is a fault to report.
    ;; Falling back here would publish a healthy-looking response built from
    ;; the older readers while the new API was broken -- which is the failure
    ;; this adapter's status vocabulary exists to keep visible.
    (when (eq :failed core-status)
      (return-from %result-plist
        (list :property (symbol-data name) :kind kind :status :internal-error
              :trials trials :counterexample-status :unavailable
              :shrink-status :unavailable
              :message (format nil "cl-spec's result-data signalled while this ~
adapter read the result: ~A. The legacy readers are not used in its place, ~
because that would hide a broken versioned API behind a response that looked ~
complete." (princ-to-string (second raw))))))
    (multiple-value-bind (core-record core-record-status core-record-reason)
        (if core-data
            (project-core-record core-data :result-data
                                 :expected-record-kind :result
                                 :max-chars max-value-chars)
            (values (list :availability :unavailable :schema-supported nil
                          :schema-version nil :field-availability nil
                          :unknown-keys nil
                          :projection (list :complete t :issues nil)
                          :data nil)
                    :unavailable nil))
      (when (eq :unsupported-isolation core-record-status)
        (return-from %result-plist
          (list :property (symbol-data name) :kind kind :status :unsupported
                :reason :unsupported-isolation
                :trials trials :counterexample-status :unavailable :shrink-status :unavailable
                :message (format nil "Unsupported fixture isolation ~S." core-record-reason))))
      (when (eq :malformed core-record-status)
        (return-from %result-plist
          (list :property (symbol-data name) :kind kind :status :internal-error
                :trials trials :counterexample-status :unavailable
                :shrink-status :unavailable
                :message (format nil "cl-spec's result-data returned a record ~
this adapter cannot read: ~A." core-record-reason))))
      (let* ((source (when (eq :ok core-record-status) core-data))
             (status (%core-fact source :status
                                 (lambda () (funcall (api-fn api :result-status)
                                                     result))))
             (executed (%core-fact source :trials
                                   (lambda () (funcall (api-fn api :result-trials)
                                                       result))))
             (seed (%core-fact source :seed
                               (lambda () (funcall (api-fn api :result-seed)
                                                   result))))
             (counterexample
               (%core-fact source :counterexample
                           (lambda ()
                             (funcall (api-fn api :result-counterexample) result))))
             (shrunk (%core-fact source :shrunk-counterexample
                                 (lambda ()
                                   (funcall (api-fn api :result-shrunk-counterexample)
                                            result))))
             (elapsed (%core-fact source :elapsed
                                  (lambda () (funcall (api-fn api :result-elapsed)
                                                      result))))
             ;; Kept as a reader on purpose.  result-data carries
             ;; :CONDITION-REPORT, which is text, and no :CONDITION key at all,
             ;; so this is the only route to the object inspect-object drills
             ;; into.  It adds what the record does not carry and reclassifies
             ;; nothing the record does.
             (condition (funcall (api-fn api :result-condition) result))
             (digest (if core-data
                         (multiple-value-bind (value complete)
                             (definition-digest api name nil :property core-data)
                           (list :value value :complete complete
                                 :covers (getf digest :covers)))
                         digest))
             (argument-count (getf facts :argument-count))
             (zero-argument-property (eql 0 argument-count))
             (verdict (member status '(:failed :error))))
        (list :core-schema core-schema
              :core-record core-record
              :property (symbol-data name)
              :kind kind
              ;; From the contract facts, because the verdict is about this run
              ;; of that contract.  A property run has no cases and answers NIL.
              :declares-cases (getf facts :declares-cases)
              :measured-case-report
              (when (eq t (getf facts :declares-cases))
                (measured-case-report source (mapcar (lambda (entry) (getf entry :name))
                                                     (getf (getf facts :data) :cases))))
              :contract (when (eq kind :contract)
                          (%contract-plist api result executed max-value-chars
                                           source (getf facts :precondition-p)))
              :status status
              ;; The recorded budget wins over the derived one, and takes the
              ;; derivation note off with it: the note says cl-spec does not
              ;; expose the resolved budget, which is false of a contract
              ;; result that carries it.
              :trials (let ((recorded
                              (and (eq kind :contract)
                                   (%core-fact source :budget
                                               (lambda ()
                                                 (%recorded-budget api result))))))
                        ;; Prepended, not substituted.  GETF finds the first
                        ;; occurrence, so the recorded budget wins while the
                        ;; derived plist keeps the keys it alone carries --
                        ;; :BACKEND-DEFAULT among them, which a caller
                        ;; compares against exactly when a trials= was in
                        ;; play.
                        (append (list :executed executed)
                                (when recorded
                                  (list :budget recorded
                                        :budget-source "cl-spec result"
                                        :budget-derivation nil))
                                trials))
              ;; Text, not a number: a cl-spec seed reaches 2^62 and a JSON
              ;; consumer holding it as a number would round it, which turns a
              ;; reproducible failure into one that cannot be reproduced.
              :seed (when seed (format nil "~D" seed))
              ;; NIL for a contract, which has no profile.  CHECK-FUNCTION
              ;; takes none; :NORMAL appears on the result only because
              ;; RUN-PROPERTY defaults it on the synthetic property cl-spec
              ;; builds underneath.  Publishing that is the same mis-report
              ;; profile= is refused for.
              :profile (unless (eq kind :contract)
                         (%core-fact source :profile
                                     (lambda ()
                                       (funcall (api-fn api :result-profile)
                                               result))))
              :counterexample (%named-values counterexample max-value-chars)
              :counterexample-status
              (cond ((not verdict) :not-applicable)
                    (counterexample :present)
                    (zero-argument-property :present)
                    ((null argument-count) :unknown)
                    (t :none))
              :counterexample-unavailable-reason
              (when (and verdict (null counterexample) (null argument-count))
                "the property's argument list could not be read, so an empty
counterexample cannot be told from a missing one")
              :shrunk-counterexample (%named-values shrunk max-value-chars)
              :shrink-status
              (cond ((not verdict) :not-applicable)
                    ((not (getf facts :shrink-enabled)) :disabled)
                    (shrunk :present)
                    (zero-argument-property :present)
                    (t :none))
              :shrink-note (when (and verdict (getf facts :shrink-enabled))
                             +shrink-note+)
              :condition (when condition (%condition-data condition))
              :elapsed elapsed
              :definition-digest (getf digest :value)
              :definition-digest-complete (getf digest :complete)
              ;; What the digest is a digest OF.  It covers the definition
              ;; cl-spec holds and the specs reachable from it -- which for a
              ;; property is the thing that ran, and for a contract is not:
              ;; the code under test is the function, and nothing here reads
              ;; a function body.  Editing TRANSFER and replaying its
              ;; contract from the same seed is faithful by this digest and
              ;; is not a reproduction, so the field has to say which it
              ;; measured.
              :definition-digest-covers (getf digest :covers)
              :definition-match (%definition-match digest expected-digest))))))

(defun %definition-match (digest expected)
  "Return how DIGEST compares to EXPECTED: one of four answers, not two.

:UNKNOWN is the one that was missing.  A digest the adapter could not compute,
or one whose input hit the print limit, is not a digest that disagrees -- and
reporting it as :FALSE told a caller re-running against an unchanged image
that its definitions had moved, which is grounds for throwing away a
reproduction that was in fact faithful."
  (let ((value (getf digest :value)))
    (cond ((null expected) :not-checked)
          ((or (null value) (not (getf digest :complete))) :unknown)
          ((string-equal value expected) :true)
          (t :false))))

(defun %elapsed-since (start)
  "Return the seconds elapsed since internal real time START."
  (/ (float (- (get-internal-real-time) start))
     internal-time-units-per-second))

(defun %unstarted-check (property kind trials digest &optional (message +budget-exhausted-message+))
  "Describe a selected PROPERTY that could not begin before its whole-call deadline."
  (list :property property
        :kind kind
        :status :not-run
        :reason :budget-exhausted
        :trials trials
        :definition-digest (getf digest :value)
        :definition-digest-covers (getf digest :covers)
        :definition-digest-complete (getf digest :complete)
        :definition-match :not-checked
        :counterexample-status :not-run
        :shrink-status :not-run
        :message message))

(defun %run-one (api name registry kind profile seed trials digest expected-digest
                 remaining max-value-chars backend facts)
  "Run property or contract NAME within REMAINING seconds and return its plist.

KIND is :PROPERTY or :CONTRACT.  A contract goes to CHECK-FUNCTION, which takes
a trial count rather than a profile: cl-spec resolves a property's count from
its own :TRIALS table and a contract has none, so the budget derived here is
handed over directly.

The deadline covers rendering as well as running.  Generation, evaluation,
shrinking and the printing of the counterexample all happen inside it, because
a value's own PRINT-OBJECT is user code as much as the property body is and a
budget that stopped at the property's last trial would not bound it.

cl-spec's specials are PROGV-bound inside the thread.  RUN-PROPERTY reads
*GENERATOR-BACKEND* where it runs, and a thread does not inherit dynamic
bindings, so without this a caller who rebound the backend would have the
budget computed from one backend and the trials run under another."
  (if (< remaining *minimum-run-budget-seconds*)
      (%unstarted-check (symbol-data name) kind trials digest)
      (let* ((bindings
               (remove nil
                       (list (let ((symbol (api-special api :generator-backend)))
                               (when symbol (cons symbol backend)))
                             (let ((symbol (api-special api :registry)))
                               (when symbol (cons symbol registry))))))
             (names (mapcar #'car bindings))
             (settings (mapcar #'cdr bindings)))
        (multiple-value-bind (value status leaked unstarted)
            (call-with-check-deadline
             (lambda ()
               (progv names settings
                 (%result-plist api
                                (if (eq kind :contract)
                                    ;; The keyword only when there is a
                                    ;; number.  :TRIALS NIL is not "use your
                                    ;; default", it is an override that
                                    ;; suppresses it -- and the budget is NIL
                                    ;; whenever BACKEND-DEFAULT-TRIALS could
                                    ;; not be read.
                                    (apply (api-fn api :check-function) name
                                           :seed seed :registry registry
                                           (let ((budget (getf trials :budget)))
                                             (when budget (list :trials budget))))
                                    (funcall (api-fn api :run-property) name
                                             :profile profile :seed seed
                                             :registry registry))
                                name kind trials digest expected-digest
                                max-value-chars facts)))
             remaining
             :name "mcp-spec-check")
          (when unstarted
            (return-from %run-one
              (list* :thread-leaked leaked
                     (%unstarted-check (symbol-data name) kind trials digest))))
          (ecase status
            (:ok (first value))
            (:timeout
             (list :property (symbol-data name)
                   :kind kind
                   :status :timeout
                   :timeout-seconds value
                   :thread-leaked leaked
                   :trials trials
                   :definition-digest (getf digest :value)
                   :definition-digest-covers (getf digest :covers)
                   :definition-digest-complete (getf digest :complete)
                   :definition-match :not-checked
                   :counterexample-status :unavailable
                   :counterexample-unavailable-reason
                   "the run did not reach a verdict within its deadline"
                   :shrink-status :unavailable
                   :message
                   (if leaked +timeout-leaked-message+ +timeout-stopped-message+)))
            (:error
             (list :property (symbol-data name)
                   :kind kind
                   :status (%classify-condition api value)
                   :trials trials
                   :definition-digest (getf digest :value)
                   :definition-digest-covers (getf digest :covers)
                   :definition-digest-complete (getf digest :complete)
                   :definition-match :not-checked
                   :counterexample-status :unavailable
                   :counterexample-unavailable-reason
                   "the run signalled before producing a result"
                   :shrink-status :unavailable
                   :condition (%condition-data value))))))))

(defun %terminal-status-p (status)
  "Return true when STATUS can complete a check."
  (member status '(:passed :failed :error :skipped :pending)))

(defparameter +result-statuses+
  '(:passed :failed :error :skipped :pending
    :timeout :not-run :generator-error :backend-error :not-registered
    :undefined-function :unsupported :internal-error)
  "Every status one property's result can carry.")

(defparameter +call-statuses+
  '(:no-properties :completed :incomplete :unsupported
    :cl-spec-not-loaded :cl-spec-incomplete :backend-not-loaded
    :unresolved-symbol :not-registered :undefined-function
    :invalid-arguments :internal-error)
  "Every status a whole spec-check call can carry.")

(defparameter +verification-gap-values+
  '(:zero-trials :effective-trials-unknown :rejection-counts-unmeasured
    :input-coverage-unmeasured :contract-not-run :properties-not-run
    :related-properties-unknown :no-properties-selected
    :cases-never-called :case-coverage-unknown :generation-incomplete
    :core-schema-unsupported :contract-schema-unsupported)
  "Every verification_gaps value that is not a per-result status.

A result status that is not a verdict is pushed into the list as itself, and
those are documented through +RESULT-STATUSES+.  These are the rest, kept here
for the same reason the status lists are: the tool description is the only
documentation a model ever sees, this set has grown five times in one branch,
and a value the code can emit that the description does not name is a value the
caller has to guess at.")

(defparameter +named-count-statuses+
  '((:passed . :passed) (:failed . :failed) (:error . :errored)
    (:timeout . :timed-out) (:not-run . :not-run))
  "Statuses with a field of their own in the counts plist.")

(defun %counts (results)
  "Return the per-status tally of RESULTS.

BY-STATUS covers every status that occurred, not only the five with fields of
their own.  The named fields alone lost :GENERATOR-ERROR, :BACKEND-ERROR,
:INTERNAL-ERROR and :NOT-REGISTERED entirely, so a selection of one property
whose run blew up reported one selected and zero of everything -- a run that
failed outright, reading as a run in which nothing went wrong.  OTHER is the
same total in one number, and SELECTED always equals the sum."
  (flet ((tally (status)
           (count status results :key (lambda (result) (getf result :status)))))
    (let ((by-status '()))
      (dolist (result results)
        (let* ((status (getf result :status))
               (entry (assoc status by-status)))
          (if entry
              (incf (cdr entry))
              (push (cons status 1) by-status))))
      (list :selected (length results)
            :passed (tally :passed)
            :failed (tally :failed)
            :errored (tally :error)
            :timed-out (tally :timeout)
            :not-run (tally :not-run)
            :other (count-if-not (lambda (result)
                                   (assoc (getf result :status)
                                          +named-count-statuses+))
                                 results)
            :by-status (sort by-status #'string<
                             :key (lambda (entry)
                                    (princ-to-string (car entry))))))))

(defun %evaluated-p (result)
  "Return true when RESULT records at least one trial actually evaluated.

cl-spec reports :PASSED for a property whose profile resolves to a budget of
zero -- the trial loop simply never runs -- and a passing status with nothing
behind it is precisely the shape of a verification that did not happen.

For a contract the effective count is the only count that answers this, and
there is no falling back to the raw one when it is missing.  The raw count is
what the effective count exists to correct: it includes every argument list
the :PRE refused, so a contract whose precondition admitted nothing at all
reads as a hundred evaluated trials.  Missing means unknown, and unknown is
not evidence -- whether it went missing because this cl-spec exports no
refused-input reader, because that reader signalled, or because cl-spec
counted more refusals than trials."
  (let* ((contract (getf result :contract))
         (effective (getf contract :effective-trials))
         (executed (getf (getf result :trials) :executed)))
    (if contract
        (and (integerp effective) (plusp effective))
        (and (integerp executed) (plusp executed)))))

(defun %effective-unknown-p (result)
  "Return true when RESULT is a contract run whose effective count is missing."
  (let ((contract (getf result :contract)))
    (and contract (not (integerp (getf contract :effective-trials))))))

(defun %core-source (result)
  "Return the raw cl-spec record behind RESULT, or NIL."
  (getf (getf result :core-record) :source))

(defun result-case-report (result)
  "Return the measured case report RESULT can use for verdicts and display."
  (multiple-value-bind (key report) (get-properties result '(:measured-case-report))
    (if key
        report
        (let ((core (getf result :core-record)))
          (when (eq :collected (getf (getf core :field-availability) :case-report))
            (measured-case-report (getf core :source)))))))

(defun %never-called-cases (result)
  "Return the declared cases this run never reached, or NIL.

Only a measured case report answers.  A report that did not come back says
nothing about coverage, which is a different shortfall and has its own gap."
  (getf (result-case-report result) :never-called))

(defun %case-coverage-unknown-p (result)
  "Return true when declared cases lack a consistent measurement for every named case.

Keyed on :DECLARES-CASES being exactly T.  :UNKNOWN means the contract record
could not be read, and claiming a coverage gap there would be this adapter
asserting that cases exist -- which is what it could not find out."
  (and (eq t (getf result :declares-cases))
       (null (result-case-report result))))

(defun %schema-unsupported-p (result)
  "Return true when the result record declares a schema version this adapter
does not know.  Its fields are then unread, so nothing in it is evidence."
  (let ((record (getf result :core-record)))
    (and (eq :collected (getf record :availability))
         (not (getf record :schema-supported)))))

(defun %generation-incomplete-p (result)
  "Return true when the run stopped in generation rather than on the target.

cl-spec's own :FAILURE-PHASE decides, not the generation report's termination.
An exhaustion in the shrinking phase leaves the failure established and only
the reduction unfinished, so it is not a verification shortfall."
  (eq :generation (getf (%core-source result) :failure-phase)))

(defun %verification-gaps (results &optional selection)
  "Return the reasons RESULTS fall short of a complete verification.

Input coverage holds on every run this adapter can make and is listed anyway:
nothing reports which parts of the input domain were reached, so a caller must
not read a trial count as that (cl-spec specification 72.1).

Rejection counts are listed whenever they were not measured, which is every
property run and no contract run.  The asymmetry is not an oversight: a
property's inputs are refused inside the generator, where check-it retries a
guard without reporting how often, so how much of the generated domain the
body actually saw is unknown.  A contract's are refused by the checker, which
counts them -- so the gap is listed where the number is missing and left off
where it is present, including on a contract with no :PRE, where the honest
count is zero.  Claiming a gap whose answer is right there trains a reader to
ignore the list.

SELECTION is read for what did not run at all.  A contract an :ABOUT selection
left alone is a coverage shortfall like any other, and until it was listed
here the only place that said so was the headline: a consumer branching on
VERIFIED and this list -- the documented pair for what a run could not
establish -- read full coverage for a function whose contract never ran."
  (let ((gaps '())
        ;; Zero results measured nothing.  Initialised true and only cleared
        ;; inside the loop, a call that selected nothing came back asserting
        ;; the refusal counts were measured -- by a run that did not happen.
        (rejections-measured (and results t)))
    (dolist (result results)
      ;; Keyed on REJECTED-USABLE, the one flag that answers "may this
      ;; response subtract with the refusal count".  Keyed on the reader
      ;; alone, every case %CONTRACT-PLIST withholds the figure for -- an
      ;; overcount, a refusal against a contract with no :pre -- reported no
      ;; shortfall whatever.  A property has no contract half at all, and its
      ;; rejections happen inside the generator where nothing counts them.
      (let ((contract (getf result :contract)))
        ;; A contract run that timed out or never started carries no
        ;; contract half at all, so it is neither "measured" nor a property
        ;; run: nothing was counted, and the gap says so.
        (when (or (null contract) (not (getf contract :rejected-usable)))
          (setf rejections-measured nil)))
      (let ((status (getf result :status)))
        (case status
          (:passed
           (unless (%evaluated-p result)
             ;; Two different shortfalls.  ZERO-TRIALS is documented as a
             ;; budget that resolved to nothing; a contract whose effective
             ;; count could not be derived did run trials, and saying its
             ;; budget was zero sends the reader to raise a number that was
             ;; never the problem.
             (pushnew (if (%effective-unknown-p result)
                          :effective-trials-unknown
                          :zero-trials)
                      gaps)))
          ((:failed :error) nil)
          (t (pushnew status gaps))))
      ;; On every status, not only :PASSED.  A skipped or failed contract run
      ;; whose count could not be derived is the case where it is least known,
      ;; and the docs promise the gap is there whenever it is unknown.
      (when (%effective-unknown-p result)
        (pushnew :effective-trials-unknown gaps))
      (when (%never-called-cases result) (pushnew :cases-never-called gaps))
      (when (%case-coverage-unknown-p result) (pushnew :case-coverage-unknown gaps))
      (when (%generation-incomplete-p result) (pushnew :generation-incomplete gaps))
      (when (%schema-unsupported-p result) (pushnew :core-schema-unsupported gaps))
      (when (eq :unknown (getf result :declares-cases))
        (pushnew :contract-schema-unsupported gaps)))
    (append (nreverse gaps)
            (when (getf selection :contract-not-run) (list :contract-not-run))
            (when (or (getf selection :properties-not-run)
                      (getf selection :own-property-not-run))
              (list :properties-not-run))
            (when (and (eq :contract (getf selection :kind))
                       (not (getf selection :properties-not-run-read)))
              (list :related-properties-unknown))
            (unless rejections-measured (list :rejection-counts-unmeasured))
            (list :input-coverage-unmeasured))))

(defun %verified-p (results)
  "Return true only when RESULTS are evidence that every property held.

Something was selected, and every result clears six conditions: :PASSED; at
least one trial evaluated; no declared case left never-called; case coverage
not unknown; :DECLARES-CASES not :UNKNOWN (the contract's own declaration was
read); and a result schema this adapter supports.  Dropping any one of them
lets the shortfall it guards against pass silently as verified."
  (and results
       (every (lambda (result)
                (and (eq :passed (getf result :status))
                     (%evaluated-p result)
                     ;; A declared case nobody reached is a branch of the
                     ;; contract this run says nothing about.  cl-spec's
                     ;; :PASSED is untouched; what is refused is calling it
                     ;; evidence about the whole contract.
                     (null (%never-called-cases result))
                     (not (%case-coverage-unknown-p result))
                     ;; Reading the contract is a precondition for judging its
                     ;; coverage.  VERIFIED over a declaration this adapter
                     ;; could not parse would be a verdict about nothing.
                     (not (eq :unknown (getf result :declares-cases)))
                     (not (%schema-unsupported-p result))))
              results)
       t))

(defun %interrupted-check-results (finished pending active kind budget leaked)
  (append (reverse finished)
          (loop for name in pending
                for status = (if active :timeout :not-run) then :not-run
                for timed-out = (eq status :timeout)
                collect (list :property (symbol-data name) :kind kind :status status
                              :reason (unless timed-out :budget-exhausted)
                              :timeout-seconds (when timed-out budget)
                              :thread-leaked (and timed-out leaked)
                              :definition-match :not-checked
                              :counterexample-status (if timed-out :unavailable :not-run)
                              :shrink-status (if timed-out :unavailable :not-run)
                              :message (cond ((not timed-out) +budget-exhausted-message+)
                                             (leaked +timeout-leaked-message+)
                                             (t +timeout-stopped-message+))))))

(defun %check-run-report (results selection kind profile budget start expected-digest environment
                          thread-leaked interrupted)
  (let ((timed-out (or interrupted (find :timeout results :key (lambda (row)
                                                                  (getf row :status)))))
        (gaps (%verification-gaps results selection)))
    (list :status (if (and (not interrupted)
                           (every (lambda (result)
                                    (and (%terminal-status-p (getf result :status))
                                         (not (%generation-incomplete-p result))))
                                  results))
                      :completed
                      :incomplete)
          :verified (and (not interrupted) (%verified-p results))
          :verification-gaps (if interrupted (adjoin :timeout gaps) gaps)
          :selection selection
          :results results
          :counts (%counts results)
          :profile (unless (eq kind :contract) profile)
          :timeout-seconds budget
          :thread-leaked thread-leaked
          :worker-reuse (cond (thread-leaked :unsafe)
                              (timed-out :unknown)
                              (t :safe))
          :worker-reuse-message (cond (thread-leaked +worker-reuse-unsafe-message+)
                                      (timed-out +worker-reuse-unknown-message+))
          :elapsed (%elapsed-since start)
          :options nil
          :options-note +options-note+
          :reproduce-scope +reproduce-scope-note+
          :reproduction-faithful
          (cond ((null expected-digest) :not-checked)
                ((find-if (lambda (result)
                            (member (getf result :definition-match) '(:unknown :not-checked)))
                          results)
                 :unknown)
                ((every (lambda (result) (eq :true (getf result :definition-match))) results)
                 :true)
                (t :false))
          :environment environment)))

(defun check-report (api api-status &key property symbol function package profile
                                         seed trials expect-definition-digest
                                         timeout-seconds
                                         (max-value-chars 2000) checkpoint)
  "Return the plist behind the spec-check tool.

Runs the property named by PROPERTY, every property registered :ABOUT the
symbol named by SYMBOL, or the function spec named by FUNCTION.
TIMEOUT-SECONDS is the budget for the whole call, spent across the selection
in order.

CHECKPOINT, when supplied, records a function that can recover completed rows
if the enclosing request deadline interrupts this check.

:VERIFIED is true only when at least one property was selected and every one
of them passed.  A selection of zero, a timeout, a generator failure and a
skipped run are each reported as themselves: none of them is evidence that
anything holds."
  (let ((environment (environment-data api api-status))
        (argument-error (%target-argument-error property symbol function
                                                trials profile)))
    ;; Before the availability check, deliberately: an argument that is wrong
    ;; is wrong whatever cl-spec is doing, and reporting the load state first
    ;; would send the caller to fix the wrong thing.
    (when argument-error
      (return-from check-report
        (append argument-error (list :verified nil :environment environment))))
    (unless (eq api-status :ok)
      (return-from check-report (unavailable-report api-status environment)))
    ;; Above the backend check, for the reason the argument check is above
    ;; both: whether this revision exports the contract API is a fact about
    ;; the image and does not change when a generator backend is installed.
    ;; Ordered the other way, a caller was sent to load cl-spec/check-it and
    ;; only then told that the cl-spec they have cannot run a contract at all.
    (when (and function (contract-operation-missing api :run))
      (return-from check-report
        (list :status :unsupported
              :verified nil
              :message (%contract-unsupported-message api)
              :environment environment)))
    (unless (api-backend-available-p api)
      (return-from check-report
        (list :status :backend-not-loaded
              :verified nil
              :message +backend-missing-message+
              :environment environment)))
    (multiple-value-bind (profile-keyword profile-error) (%resolve-profile profile)
      (when profile-error
        (return-from check-report
          (list :status :invalid-arguments :verified nil
                :message profile-error :environment environment)))
      (let ((registry (funcall (api-fn api :registry))))
        (multiple-value-bind (names selection selection-error kind selected-data)
            (%select-properties api property symbol function package registry)
          (when selection-error
            (return-from check-report
              (append selection-error
                      (list :verified nil :environment environment))))
          (when (null names)
            (return-from check-report
              (list :status :no-properties
                    :verified nil
                    ;; Through %VERIFICATION-GAPS like every other branch,
                    ;; rather than assembled here: built by hand this list
                    ;; omitted input-coverage-unmeasured, which the tool
                    ;; description says is always in it.
                    :verification-gaps
                    (cons :no-properties-selected
                          (%verification-gaps nil selection))
                    :selection selection
                    :results nil
                    :counts (%counts nil)
                    ;; Carried explicitly, even though nothing ran: the
                    ;; builder reads these keys, and an absent
                    ;; :REPRODUCTION-FAITHFUL published as "unfaithful" --
                    ;; an unfaithful reproduction of a run that never
                    ;; happened, for a call that requested no comparison.
                    :profile profile-keyword
                    :timeout-seconds (or timeout-seconds
                                         *default-check-timeout-seconds*)
                    :thread-leaked nil
                    :worker-reuse :safe
                    :elapsed 0
                    :options nil
                    :options-note +options-note+
                    :reproduction-faithful :not-checked
                    :message +zero-properties-message+
                    :environment environment)))
          (when (and seed (rest names))
            (return-from check-report
              (list :status :invalid-arguments
                    :verified nil
                    :selection selection
                    :reproduction-faithful :not-checked
                    :message +seed-needs-one-property-message+
                    :environment environment)))
          (let ((budget (or timeout-seconds *default-check-timeout-seconds*))
                (start (get-internal-real-time))
                (results '())
                (thread-leaked nil)
                (backend (handler-case
                             (funcall (api-fn api :generator-backend))
                           (error () nil))))
            ;; A checkpoint shares only the immutable prefix of completed rows.
            ;; The worker can still be alive when a deadline fails to stop it.
            (labels ((finish (rows leaked interrupted)
                       (%check-run-report rows selection kind profile-keyword budget start
                                          expect-definition-digest environment leaked interrupted))
                     (save (pending active)
                       (when checkpoint
                         (let ((finished results))
                           (funcall checkpoint
                                    (lambda (leaked)
                                      (finish (%interrupted-check-results
                                               finished pending active kind budget leaked)
                                              leaked t)))))))
              (loop for pending on names
                    for name = (first pending)
                    do (save pending t)
                       (let* ((facts (if (eq kind :contract)
                                         (%contract-facts api name registry selected-data)
                                         (%property-facts api name registry selected-data)))
                              (budget-plist (%trials-budget api facts profile-keyword
                                                            backend trials))
                              (digest (append (%digest-facts api name registry facts)
                                              (list :covers
                                                    (if (eq kind :contract) :contract :property))))
                              (remaining (remaining-deadline-seconds
                                          (- budget (%elapsed-since start))))
                              (result (%run-one api name registry kind profile-keyword seed
                                                budget-plist digest
                                                expect-definition-digest remaining
                                                max-value-chars backend facts)))
                         (when (getf result :thread-leaked) (setf thread-leaked t))
                         (push result results))
                       (save (rest pending) nil))
              (finish (reverse results) thread-leaked nil))))))))
