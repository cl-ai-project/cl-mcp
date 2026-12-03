;;;; specs/request-lifecycle.lisp
;;;;
;;;; The properties check what the proxy reports about a request, which
;;;; request a cancellation targets, and whether any request runs twice.
;;;; Each trial runs the real PROXY-TO-WORKER,
;;;; WORKER-RPC and CANCEL-REQUEST over a real socket to a fake worker whose
;;;; ledger of received requests is the independent account of what ran
;;;; (specs/request-fixtures.lisp).
;;;;
;;;; A drawn scenario fixes what the worker does with the request under test
;;;; -- answers, answers with an error, drops the connection, or holds it --
;;;; where its cancellation arrives -- never, while its worker is found,
;;;; while it waits behind another request, while it runs, after its answer
;;;; was read and before it was delivered, after its answer, or from another
;;;; session -- and whether a second request waits behind it.  The orderings
;;;; are fixed, not raced.
;;;;
;;;; Verified domain: one session's requests on one worker, three at most,
;;;; in those orderings.  Not covered: requests that race each other or a
;;;; cancellation at arbitrary instants, the proxy's deadline firing
;;;; (the fake worker's hold stands in for a slow worker, not a timed-out
;;;; one), a real worker process (tests/cancel-test.lisp has one), and the
;;;; reset notice after a stopped worker (specs/reset-events.lisp).

(defpackage #:cl-mcp/specs/request-lifecycle
  (:use #:cl)
  (:import-from #:cl-spec/main
                #:defspec
                #:defproperty
                #:defgenerator
                #:defspec-function
                #:register-state-observer
                #:register-law
                #:register-law-set
                #:register-requirements)
  (:import-from #:bordeaux-threads
                #:with-lock-held)
  (:import-from #:cl-mcp/src/request-lifecycle
                #:*requests*
                #:*requests-lock*
                #:register-request
                #:unregister-request
                #:find-request
                #:request-key
                #:request-session-id
                #:request-external-id
                #:request-phase
                #:request-worker
                #:request-cancel-requested)
  (:import-from #:cl-mcp/src/proxy
                #:proxy-to-worker
                #:cancel-request)
  (:import-from #:cl-mcp/specs/request-fixtures
                #:run-scenario
                #:scenario-violations
                #:draw-scenario)
  (:export #:register-specifications
           #:contract-names
           #:property-names
           #:spec-names
           #:generator-names
           #:call-examples))

(in-package #:cl-mcp/specs/request-lifecycle)

(defun contract-names ()
  "Return the functions this file puts a Function Spec on."
  '(unregister-request))

(defun property-names ()
  "Return the properties this file defines."
  '(request-lifecycle-keeps-its-promises
    cancellation-respects-session-ownership))

(defun spec-names ()
  "Return the named data specs this file defines."
  '(request-scenario))

(defun generator-names ()
  "Return the custom generators this file defines."
  '(request-scenario-generator))

(defun call-examples ()
  "Return the concrete CHECK-CALL examples of this file: none.  Its fixed cases
are the Rove tests of tests/request-lifecycle-test.lisp."
  '())

(defun %setup-unregister-request (case id)
  "Build the requested registration and two independent entries. Return the call arguments."
  (register-request "peer" id)
  (register-request "owner" (princ-to-string id))
  (list (ecase case
          (:current (register-request "owner" id))
          (:stale
           (let ((record (register-request "owner" id)))
             (register-request "owner" id)
             record))
          (:absent
           (cl-mcp/src/request-lifecycle::make-request-record
            :session-id "owner" :external-id id)))))

(defun %request-registry-snapshot ()
  "Copy the registry key and observable state of each request under the registry lock."
  (let ((snapshot (make-hash-table :test 'equal)))
    (with-lock-held (*requests-lock*)
      (maphash (lambda (key record)
                 (setf (gethash (cons (if (stringp (car key))
                                         (copy-seq (car key))
                                         (car key))
                                     (copy-seq (cdr key)))
                                snapshot)
                       (list record (request-phase record) (request-worker record)
                             (request-cancel-requested record)
                             (let ((session (request-session-id record)))
                               (if (stringp session) (copy-seq session) session))
                             (let ((id (request-external-id record)))
                               (if (stringp id) (copy-seq id) id)))))
               *requests*))
    snapshot))

(defun %changed-request-keys (before after)
  "Return the keys added, removed or changed between two request snapshots."
  (append (loop for key being the hash-keys of before using (hash-value state)
                unless (equal state (gethash key after)) collect key)
          (loop for key being the hash-keys of after
                unless (nth-value 1 (gethash key before)) collect key)))

(defun %project-request-state (snapshot key)
  "Return the portable request fields at KEY, with its presence."
  (multiple-value-bind (state present) (gethash key snapshot)
    (values (when present
              (destructuring-bind (record phase worker cancelled session id) state
                (declare (ignore record))
                (list :phase phase :worker-assigned (not (null worker)) :cancelled cancelled
                      :session session :id id)))
            present)))

(defun %register-unregister-request-contract ()
  "Register the request-state observer and a recipe-backed registry contract."
  (register-state-observer 'request-registry :version 1
    :snapshot '%request-registry-snapshot
    :compare '%changed-request-keys
    :project '%project-request-state)
  (defspec-function unregister-request
    "Remove the supplied record only while it owns its key. Preserve every other entry."
    (:args (record (type cl-mcp/src/request-lifecycle::request-record)))
    (:fixture
     (:isolation :around)
     (:version 1)
     (:recipe (recipe (tuple (member :current :stale :absent) (range integer 0 1000))))
     (:around (trial)
      (let ((*requests* (make-hash-table :test 'equal)))
        (funcall trial)))
     (:setup (context)
      (declare (ignore context))
      (destructuring-bind (case id) recipe
        (%setup-unregister-request case id)))
     (:cleanup (context) (clrhash context)))
    (:capture (session (request-session-id record))
              (id (request-external-id record))
              (current (find-request session id)))
    (:modifies (request-registry
                (:each (when (eq current record) (list (request-key session id))))))
    (:cases
     (:current (:when (eq current record))
      (:returns (member t))
      (:state-post (null (find-request session id))))
     (:stale (:when (and current (not (eq current record))))
      (:returns null))
     (:absent (:when (null current))
      (:returns null)))))

(defun %register-cancellation-requirements ()
  "Require repeated checks of cancellation isolation in the ordered worker scenarios."
  (let ((obligation '(:law cancellation-isolation
                      :domain :ordered-fake-worker-scenarios
                      :observation :request-results
                      :execution-model :fixed-order)))
    (register-law 'cancellation-isolation :revision 1
      :description "A cancellation from another session leaves the live request alone.")
    (register-law-set 'request-lifecycle-laws (list obligation))
    (register-requirements 'cancel-request '(request-lifecycle-laws)
      :bindings (list (list obligation '(:property cancellation-respects-session-ownership)))
      :policy '(:policy-version 1
                :requirements ((:kind :min-checked-trials :count 12))))))

(defun register-specifications ()
  "Install this file's contracts, properties and requirements in CL-SPEC:*REGISTRY*.
Registering again replaces each definition by name."
  (defgenerator request-scenario-generator ()
    "Draw a behavior, a cancellation point and a queued request (DRAW-SCENARIO)."
    (draw-scenario))
  (defspec request-scenario list (:generator request-scenario-generator))

  (defproperty request-lifecycle-keeps-its-promises
      ((scenario request-scenario))
    "Every request gets exactly one result and is sent at most once.  A
request the worker never received reports not-executed; one it received
never does; one it answered gets the answer, or completed for a worker error;
one whose connection was dropped mid-run reports execution-unknown.  A
cancellation acts on the request it names -- before the request reaches the
worker it only withdraws it, and the worker is kept; while the worker runs it
the worker is stopped, and a request waiting behind is told it did not run;
between reading the answer and delivering it the cancellation stands and the
answer is withheld, never both; after the answer, or from another session,
nothing changes -- and nothing is left registered."
    (:about proxy-to-worker cancel-request)
    (:kind :invariant)
    (:trials (:smoke 12 :normal 48))
    (null (scenario-violations (run-scenario scenario))))

  (defproperty cancellation-respects-session-ownership
      ((scenario request-scenario))
    "A different session cannot cancel the owner's live request using its client ID."
    (:about cancel-request)
    (:kind :invariant)
    (:trials (:smoke 12 :normal 24))
    (let ((foreign-cancel (list :behavior (getf scenario :behavior)
                                :queued (getf scenario :queued)
                                :cancel :other-session)))
      (null (scenario-violations (run-scenario foreign-cancel)))))

  (%register-unregister-request-contract)
  (%register-cancellation-requirements))
