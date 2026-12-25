;;;; src/test-runner/fiveam.lisp
;;;;
;;;; The FiveAM backend.

(defpackage #:cl-mcp/src/test-runner/fiveam
  (:use #:cl)
  (:import-from #:cl-mcp/src/log
                #:log-event)
  (:import-from #:cl-mcp/src/utils/bounded-stream
                #:bounded-output-string)
  (:import-from #:cl-mcp/src/test-runner/printing
                #:%printed
                #:%render-framework-report)
  (:import-from #:cl-mcp/src/test-runner/result
                #:%make-capture-stream
                #:%test-name-package
                #:*test-debug-output*
                #:make-failure-detail
                #:make-test-observations
                #:make-test-result
                #:record-test-observations
                #:test-resolution-error)
  (:import-from #:cl-mcp/src/test-runner/protocol
                #:%call-with-framework-hook
                #:%qualified-test-name
                #:%selected-test-symbols
                #:backend-forget-before-clear
                #:backend-discover-tests
                #:backend-registered-tests
                #:backend-run-selected
                #:backend-run-system
                #:call-with-test-registration)
  (:import-from #:cl-mcp/src/test-runner/detection
                #:%transitive-dependency-names)
  (:import-from #:cl-mcp/src/test-runner/reload
                #:%packages-also-defined-outside
                #:%packages-defined-by
                #:%reloaded-files
                #:%removed-test-file-package-p)
  (:export #:%find-fiveam-suites-for-system))

(in-package #:cl-mcp/src/test-runner/fiveam)

;;; ---------------------------------------------------------------------------
;;; FiveAM
;;; ---------------------------------------------------------------------------

(defun %collapse-blank-lines (text)
  "Return TEXT with its blank lines dropped, so runs of them become one break.
Anything that is not a string passes through untouched, so callers need no
type check of their own.

FiveAM composes a failure message one fragment per paragraph, which renders
`1200 /= 1201' as ten lines: the assertion form, a blank line, `evaluated
to', a blank line, and so on.  The summary text is the part of the response
most clients show, and every failure in a run pays that cost."
  (if (stringp text)
      (format nil "~{~A~^~%~}"
              (remove-if (lambda (line)
                           (string= ""
                                    (string-trim '(#\Space #\Tab #\Return) line)))
                         (uiop:split-string text :separator '(#\Newline))))
      text))

(defun %fiveam-extract-failure-detail (result)
  "Extract a failure detail hash-table from a FiveAM TEST-FAILURE result object.
Uses dynamic symbol resolution so FiveAM is an optional dependency.

The test's docstring is carried through as the detail's description.  FiveAM
records no source location for a test, so a FiveAM failure arrives without the
file and line a Rove one has; the docstring is then the only statement of what
was being asserted, and leaving it out reduced the report to a bare test name."
  (flet ((fiveam-slot (obj slot-name)
           (let* ((pkg (find-package :fiveam))
                  (slot-sym (and pkg (find-symbol slot-name pkg))))
             (when (and slot-sym obj)
               (ignore-errors (slot-value obj slot-sym)))))
         (fiveam-class (class-name)
           (and (find-package :fiveam)
                (find-class (find-symbol class-name :fiveam) nil))))
    (declare (ignorable (function fiveam-class)))
    (let* ((test-case (fiveam-slot result "TEST-CASE"))
           (test-name (and test-case (fiveam-slot test-case "NAME")))
           (description (fiveam-slot test-case "DESCRIPTION"))
           (reason (fiveam-slot result "REASON"))
           (test-expr (fiveam-slot result "TEST-EXPR")))
      (make-failure-detail :test-name (or test-name "<unknown>")
                           :description (and (stringp description)
                                             (plusp (length description))
                                             description)
                           ;; Handed over unrendered: MAKE-FAILURE-DETAIL
                           ;; prints it with escapes on, which PRINC-TO-STRING
                           ;; here would have already thrown away.
                           :form test-expr
                           :package (%test-name-package test-name)
                           :reason
                           (%collapse-blank-lines
                            (or (and (stringp reason) reason)
                                (%printed (or reason "no reason given") :escape nil)))))))

(defun %fiveam-result-test-case (result)
  "Return the FiveAM TEST-CASE object that RESULT belongs to, or NIL.
Every assertion result FiveAM produces carries the test-case it ran under;
this is used to group per-assertion results back into per-test counts.
Uses dynamic symbol resolution so FiveAM is an optional dependency."
  (let* ((pkg (find-package :fiveam))
         (slot-sym (and pkg (find-symbol "TEST-CASE" pkg))))
    (when (and slot-sym result)
      (ignore-errors (slot-value result slot-sym)))))

(defun %fiveam-extract-results (results started recorded-p)
  "Group FiveAM assertion results by test, including bodies with no results.
STARTED also contains the names of nested runs, with zero outer entries.
If the recorder is unavailable, keep the check counts but omit body counts."
  (let ((failure-class (%fiveam-symbol "TEST-FAILURE"))
        (error-class (%fiveam-symbol "UNEXPECTED-TEST-FAILURE"))
        (skip-class (%fiveam-symbol "TEST-SKIPPED"))
        (name-slot (%fiveam-symbol "NAME"))
        (reason-slot (%fiveam-symbol "REASON"))
        (groups (make-hash-table :test 'eq))
        (observations (make-test-observations :bodies (and recorded-p 0)))
        (order nil)
        (passed 0) (failed 0) (pending 0) (failure-details nil))
    (dolist (result results)
      (let* ((test (%fiveam-result-test-case result))
             (name (and test (slot-value test name-slot))))
        (unless (gethash name groups) (push name order))
        (push result (gethash name groups))))
    ;; FiveAM leaves no result for a body that only returns normally.
    (when recorded-p
      (maphash (lambda (name count)
                 (when (and (plusp count) (null (gethash name groups)))
                   (push name order)))
               started))
    (dolist (name (nreverse order))
      (let ((checks 0) (reasons nil) (failed-p nil))
        (dolist (result (reverse (gethash name groups)))
          (cond ((typep result skip-class)
                 (let ((reason (slot-value result reason-slot)))
                   (push (if (stringp reason) reason (%printed reason :escape nil)) reasons)))
                ((typep result failure-class)
                 (setf failed-p t)
                 (unless (typep result error-class) (incf checks))
                 (push (%fiveam-extract-failure-detail result) failure-details))
                (t (incf checks))))
        (ecase (record-test-observations
                observations (or name "<unknown>") checks (nreverse reasons) failed-p
                :entries (gethash name started 0))
          (:passed (incf passed))
          (:failed (incf failed))
          (:pending (incf pending)))))
    (values passed failed pending (nreverse failure-details) observations)))

(defun %name-matches-candidate-p (name candidate)
  "Return true when NAME is CANDIDATE or a namespace *below* it.

Case-insensitive.  A name is below CANDIDATE when it starts with CANDIDATE
followed by \"/\" or \".\" -- the two characters Lisp projects use to nest a
package under another (FOO/TESTS/UNIT, CL-YAML-TEST.PARSER).

\"-\" is deliberately not one of them.  It is an ordinary word separator, so
growing a candidate across it made every sibling sharing a prefix a match:
\"local-time\" selected LOCAL-TIME-DURATION's suite, \"log4cl\" selected
LOG4CL-EXTRAS's, \"mito\" selected MITO-ATTACHMENT's -- separate upstream
projects whose fixtures then fired.  Dash-joined names that really do belong
to the system are reached by %FIVEAM-EXACT-CANDIDATES instead, which matches
them whole."
  (let ((candidate-length (length candidate)))
    (or (string-equal name candidate)
        (and (> (length name) candidate-length)
             (string-equal candidate name :end2 candidate-length)
             (find (char name candidate-length) "/.")))))

(defun %fiveam-name-candidates (system-name)
  "Return the namespace candidate for SYSTEM-NAME: the system's own name.

A suite or package matches this one by equality or by nesting below it (see
%NAME-MATCHES-CANDIDATE-P), which is what finds FA/TESTS::ALL-TESTS and
FA/TESTS/UNIT::UNIT-SUITE for system \"fa/tests\".

STRING, not the raw argument: RUN-TESTS is exported and the Rove path reaches
SYSTEM-NAME through STRING-UPCASE, so a symbol is a legal designator on that
path and must not become a type error on this one."
  (list (string system-name)))

(defun %fiveam-exact-candidates (system-name)
  "Return the names that identify SYSTEM-NAME's own suite, matched WHOLE.

These are never grown into: an exact hit is the whole test.  That distinction
is what lets the matcher be both complete and narrow, because over-matching
and under-matching turned out to come from different halves of the old rule.

For \"my-project/tests\" the names are:

  my-project         the primary system.  `(def-suite :my-project)` is the
                     dominant idiom in the wild, and a keyword suite has no
                     package to fall back on, so without this candidate a
                     survey of 89 FiveAM test systems from Quicklisp selected
                     nothing for 69 of them -- run-tests would report
                     `unresolved` with zero tests run.
  my-project-tests   the system name written with dashes, and the singular
  my-project-test    and slash spellings of the same convention, for projects
  my-project/test    that keep their suite in MY-PROJECT-TEST or similar.
  my-project/tests

Growing these by prefix is what previously swallowed sibling projects, so
they are compared whole and nothing else."
  (let* ((name (string system-name))
         (slash (position #\/ name))
         ;; The primary-derived names describe the "<primary>/<tests>" shape
         ;; only.  A deeper system such as "foo/tests/unit" is a component of
         ;; the test system, not another spelling of it, so deriving from
         ;; "foo" there would select the PARENT's suite -- asking for one
         ;; sub-system would run the whole test system.  Deeper names get the
         ;; full name and its dashed form, and reach their own sub-packages
         ;; through the namespace candidate.
         (primary (cond ((null slash) name)
                        ((find #\/ name :start (1+ slash)) nil)
                        (t (subseq name 0 slash))))
         (names '()))
    (when primary
      (push primary names)
      (dolist (suffix '("-test" "-tests" "/test" "/tests"))
        (pushnew (concatenate 'string primary suffix) names
                 :test #'string-equal)))
    (when slash
      (pushnew (substitute #\- #\/ name) names :test #'string-equal))
    (nreverse names)))

(defun %fiveam-suite-matches-system-p (suite-sym system-name)
  "Return true when the FiveAM suite SUITE-SYM is a candidate for SYSTEM-NAME.
%CHECK-FIVEAM-SCOPE checks ownership before execution.

Both the suite's own name and its package name are tested, because neither
alone identifies a suite: the package clause finds the package-inferred layout
where the suite is an ordinary symbol such as ALL-TESTS interned in
MY-PROJECT/TESTS, and the symbol clause finds `(def-suite :my-project)`, whose
keyword has no package of its own.

Two candidate sets, matched differently.  %FIVEAM-NAME-CANDIDATES gives the
system's namespace, which a name may also nest below; %FIVEAM-EXACT-CANDIDATES
gives the names of the system's own suite, which must match whole.  Keeping
those apart is what makes the matcher narrow without making it miss: nesting
is what finds sub-packages, and it was growing the *dash* spellings that used
to swallow unrelated sibling projects."
  (let* ((suite-name (string suite-sym))
         (suite-package (and (symbolp suite-sym) (symbol-package suite-sym)))
         (pkg-name (and suite-package (package-name suite-package)))
         (exact (%fiveam-exact-candidates system-name)))
    (or (some (lambda (candidate)
                (or (%name-matches-candidate-p suite-name candidate)
                    (and pkg-name
                         (%name-matches-candidate-p pkg-name candidate))))
              (%fiveam-name-candidates system-name))
        (some (lambda (candidate)
                (or (string-equal suite-name candidate)
                    (and pkg-name (string-equal pkg-name candidate))))
              exact))))

(defun %find-fiveam-suites-for-system (system-name)
  "Find FiveAM test suites whose names suggest they belong to SYSTEM-NAME.
Returns the suite symbols from *TOPLEVEL-SUITES* accepted by
%FIVEAM-SUITE-MATCHES-SYSTEM-P, i.e. those whose suite name *or* package name
matches SYSTEM-NAME (or its primary system name) exactly or as a \"name/\" /
\"name-\" sub-name.
Returns NIL when nothing matches; the caller signals rather than silently
running every unrelated suite in the image (FiveAM suites are registered
globally, independent of the ASDF system, so a blanket run would execute
other systems' suites too).  Uses dynamic symbol resolution so FiveAM is
an optional dependency."
  (let* ((fiveam-pkg (find-package :fiveam))
         (toplevel-suites-var (and fiveam-pkg
                                   (find-symbol "*TOPLEVEL-SUITES*" fiveam-pkg)))
         (all-suites
           (if (and toplevel-suites-var (boundp toplevel-suites-var))
               (copy-list (symbol-value toplevel-suites-var))
               nil)))
    (remove-if-not (lambda (suite-sym)
                     (%fiveam-suite-matches-system-p suite-sym system-name))
                   all-suites)))

(defun %fiveam-symbol (name)
  "Return FiveAM's symbol NAME, or NIL when FiveAM or the symbol is absent."
  (let ((package (find-package :fiveam)))
    (and package (find-symbol name package))))

(defun %fiveam-suite-p (object)
  "True when OBJECT is a FiveAM suite."
  (let* ((name (%fiveam-symbol "TEST-SUITE"))
         (class (and name (find-class name nil))))
    (and class (typep object class))))

(defun %fiveam-test-object (name)
  "Return the FiveAM test or suite registered under NAME, or NIL."
  (let ((get-test (%fiveam-symbol "GET-TEST")))
    (and get-test (fboundp get-test) (ignore-errors (funcall get-test name)))))

(defun %fiveam-suite-children (suite)
  "Return SUITE's entries as (NAME . ENTRY) pairs, in order: ENTRY is a sub-suite
object or the name of a test.  Current FiveAM keeps them in a TEST-BUNDLE, a list
of NAMES with a TESTS hash table; older releases keep a bare hash table."
  (let* ((tests-slot (%fiveam-symbol "TESTS"))
         (names-slot (%fiveam-symbol "NAMES"))
         (table (and tests-slot (ignore-errors (slot-value suite tests-slot)))))
    (flet ((pairs-of (hash names)
             (mapcar (lambda (name) (cons name (gethash name hash))) names)))
      (cond ((hash-table-p table)
             (pairs-of table (loop for name being the hash-keys of table collect name)))
            (table
             (let ((names (and names-slot (ignore-errors (slot-value table names-slot))))
                   (hash (ignore-errors (slot-value table tests-slot))))
               (and (hash-table-p hash) (pairs-of hash names))))))))

(defun %fiveam-suite-test-names (suite-names)
  "Return the names of the tests the suites SUITE-NAMES hold, through their
sub-suites: running a suite runs each of them, or skips it with a result for a
dependency not satisfied.  A test reached only as a :depends-on is not here --
an (or a b) may never need it -- and is left to what the run recorded."
  (let ((seen (make-hash-table :test 'eq))
        (names '()))
    (labels ((visit (name entry)
               (let ((object (if (%fiveam-suite-p entry) entry (%fiveam-test-object name))))
                 (when (and object (not (gethash object seen)))
                   (setf (gethash object seen) t)
                   (if (%fiveam-suite-p object)
                       (loop for (child-name . child) in (%fiveam-suite-children object)
                             do (visit child-name child))
                       (push name names))))))
      (dolist (suite suite-names)
        (visit suite nil)))
    (nreverse names)))

(defun %fiveam-result-test-names (results)
  "Return the names of the tests RESULTS, a FiveAM run's results, came from."
  (let ((name-slot (%fiveam-symbol "NAME")))
    (when name-slot
      (remove-duplicates
       (loop for result in results
             for test = (%fiveam-result-test-case result)
             for name = (and test (ignore-errors (slot-value test name-slot)))
             when name collect name)))))

(defvar *fiveam-started-tests* nil
  "While RUN-TESTS runs FiveAM, an EQ hash table whose keys are the names of the
tests FiveAM started and whose values count outer body entries. NIL otherwise.")

(defvar *fiveam-start-method* nil
  "The recorder we installed. A different existing :BEFORE method is left alone.")

(defun %ensure-fiveam-start-recorder ()
  "Return the recorder on FiveAM's RUN-TEST-LAMBDA, installing it if possible.
A resultless body leaves no record and a nested RUN resets every status.
Before each body, record its name for reachability, counting outer entries
only. A nested RUN has its caller's CURRENT-TEST bound, and reports its own
checks separately. Use the MOP since FiveAM is loaded only at run time."
  (let* ((gf-name (%fiveam-symbol "RUN-TEST-LAMBDA"))
         (class-name (%fiveam-symbol "TEST-CASE"))
         (name-slot (%fiveam-symbol "NAME"))
         (current (%fiveam-symbol "CURRENT-TEST"))
         (gf (and gf-name (fboundp gf-name) (fdefinition gf-name)))
         (class (and class-name (find-class class-name nil))))
    (when (and (typep gf 'generic-function) class name-slot current)
      (let ((method (find-method gf '(:before) (list class) nil)))
        (cond (method (and (eq method *fiveam-start-method*) method))
              (t
               (setf method
                     (make-instance
                      'standard-method
                      :qualifiers '(:before)
                      :specializers (list class)
                      :lambda-list '(test)
                      :function (lambda (arguments next-methods)
                                  (declare (ignore next-methods))
                                  (when *fiveam-started-tests*
                                    (let ((name (slot-value (first arguments) name-slot)))
                                      (incf (gethash name *fiveam-started-tests* 0)
                                            (if (and (boundp current) (symbol-value current))
                                                0 1)))))))
               (add-method gf method)
               (setf *fiveam-start-method* method)))))))

(defun %fiveam-ran-test-names ()
  "Return the names of the FiveAM tests the last fiveam:run reached: those it ran,
and those it skipped for a dependency not satisfied.  RUN sets every test's
status to :UNKNOWN before it starts, and a test leaves :UNKNOWN only when that
run gets to it, as a suite's entry or as a dependency it needed -- so the second
test of a satisfied (or a b) stays :UNKNOWN, and so does a test with no
assertions only when it was not run.  Read it after each RUN: the next resets it.
So does a RUN a test makes itself, of the tests run before it: this alone does
not tell what ran (%FIVEAM-REACHABILITY)."
  (let ((test-names (%fiveam-symbol "TEST-NAMES"))
        (status (%fiveam-symbol "STATUS")))
    (when (and test-names (fboundp test-names) status)
      (loop for name in (remove-duplicates (funcall test-names))
            for object = (%fiveam-test-object name)
            when (and object (not (%fiveam-suite-p object))
                      (not (eq :unknown (ignore-errors (slot-value object status)))))
              collect name))))

(defvar *fiveam-origins* (make-hash-table :test 'eq :weakness :key :synchronized t)
  "Map FiveAM test and suite objects to their ASDF source files. Reusing a name
at the REPL or in another system does not give the new object the old origin.")

(defun %fiveam-system-test-names (system-name files)
  "Return the names of the FiveAM tests defined in SYSTEM-NAME's namespace
(%FIVEAM-SUITE-MATCHES-SYSTEM-P), wherever their suites hang. Exclude deleted
files and tests registered by other ASDF components. Keep tests loaded by hand
visible when their source is unknown."
  (let ((test-names (%fiveam-symbol "TEST-NAMES")))
    (when (and test-names (fboundp test-names))
      (remove-if-not
       (lambda (name)
         (and (symbolp name)
              (symbol-package name)
              (%fiveam-suite-matches-system-p name system-name)
              (let* ((object (%fiveam-test-object name))
                     (file (gethash object *fiveam-origins*)))
                (and object (not (%fiveam-suite-p object))
                     (or (null file) (member file files :test #'equal))))
              (not (%removed-test-file-package-p (symbol-package name)))))
       ;; FiveAM lists a name again each time its test is redefined.
       (remove-duplicates (funcall test-names))))))

(defun %fiveam-test-file (test)
  "Return the namestring of the file that was loading when FiveAM made TEST, or
NIL when it cannot be told.  FiveAM's REGISTER-TEST evaluates the test's
NAMED-LAMBDA as the file loads, and SBCL names a function compiled then
(LABELS NAME :IN \"<that file>\") -- the fasl, for a file ASDF compiled."
  (let* ((slot (%fiveam-symbol "TEST-LAMBDA"))
         (test-body (and slot (ignore-errors (slot-value test slot))))
         (name (and (functionp test-body) (ignore-errors (sb-kernel:%fun-name test-body))))
         (in (and (consp name) (member :in name))))
    (and in (stringp (second in)) (second in))))

(defmethod backend-registered-tests ((framework (eql :fiveam)))
  "Index the tests and suites currently registered with FiveAM, when loaded."
  (let ((names (%fiveam-symbol "TEST-NAMES"))
        (lookup (%fiveam-symbol "GET-TEST")))
    (when (and names lookup (fboundp names) (fboundp lookup))
      (let ((objects (make-hash-table :test 'eq)))
        (dolist (name (funcall names) objects)
          (let ((object (funcall lookup name)))
            (when (and object (symbolp name)) (setf (gethash name objects) object))))))))

(defmethod call-with-test-registration ((framework (eql :fiveam)) component thunk)
  ;; A suite has no test lambda, and even a test can carry "repl-eval" as
  ;; its only source. Observe registrations while ASDF knows the component.
  (let ((before (ignore-errors (backend-registered-tests framework))))
    (multiple-value-prog1 (funcall thunk)
      (when before
        (handler-case
            (let ((after (backend-registered-tests framework))
                  (file (namestring (asdf:component-pathname component))))
              (when after
                (maphash (lambda (name object)
                           (unless (or (eq object (gethash name before))
                                       ;; Preserve the origin from a nested load.
                                       (gethash object *fiveam-origins*))
                             (setf (gethash object *fiveam-origins*) file)))
                         after)))
          (error (condition)
            (log-event :warn "test.runner.fiveam-source-recording-failed"
                       "error" (princ-to-string condition))))))))

(defun %fiveam-scope-files (system-name)
  "Return the source files and FASLs of SYSTEM-NAME and its dependencies."
  (%reloaded-files (cons system-name (%transitive-dependency-names system-name :max-systems nil))))

(defun %fiveam-in-scope-p (name files &optional (object (%fiveam-test-object name)))
  "Return whether NAME has evidence of ownership by FILES.
IN-SUITE* may create a suite at compile time, before the load registers its
tests. Only for a suite without an origin, accept a local descendant as
evidence. %CHECK-FIVEAM-SCOPE still validates every live child before execution."
  (flet ((origin (object)
           (or (gethash object *fiveam-origins*) (%fiveam-test-file object))))
    (let ((file (origin object)))
      (if (and (null file) (%fiveam-suite-p object))
          (some (lambda (test)
                  (member (origin (%fiveam-test-object test)) files :test #'equal))
                (%fiveam-suite-test-names (list name)))
          (member file files :test #'equal)))))

(defun %check-fiveam-scope (system-name names files)
  "Check the entire selection before starting even its first fixture.
Follow the names FiveAM resolves at run time, including nested suites and
every potential branch of a test's dependency expression."
  (let ((seen (make-hash-table :test 'eq))
        (depends-on (%fiveam-symbol "DEPENDS-ON")))
    (labels ((dependency (expression)
               (cond ((consp expression) (mapc #'dependency (rest expression)))
                     (expression (visit expression))))
             (visit (name &optional (object (%fiveam-test-object name)))
               (unless (gethash name seen)
                 (setf (gethash name seen) t)
                 (unless (%fiveam-in-scope-p name files object)
                   (error 'test-resolution-error
                          :system-name system-name
                          :detail (format nil "FiveAM test or suite ~A has no known source ~
                                               in ASDF system ~A or its dependencies."
                                          (%qualified-test-name name) system-name)
                          :hint "Select a test from this system or request its owning system."))
                 (if (%fiveam-suite-p object)
                     (dolist (child (%fiveam-suite-children object))
                       ;; REM-TEST leaves the name in retained suites. FiveAM
                       ;; skips it, unlike missing selections or dependencies.
                       (let ((live (%fiveam-test-object (car child))))
                         (when live (visit (car child) live))))
                     (dependency (slot-value object depends-on))))))
      (mapc #'visit names))))

(defmethod backend-discover-tests ((framework (eql :fiveam)) system-name)
  ;; Check the actual test objects, independent of the naming convention
  ;; used to choose top-level suites for a whole-system run.
  (let ((files (%fiveam-scope-files system-name)))
    (loop for name being the hash-keys of (backend-registered-tests framework)
            using (hash-value object)
          when (and (symbol-package name)
                    (not (%fiveam-suite-p object))
                    (%fiveam-in-scope-p name files object)
                    ;; A local test may depend on a foreign test or suite.
                    (handler-case (progn (%check-fiveam-scope system-name (list name) files) t)
                      (test-resolution-error () nil)))
            collect (%qualified-test-name name))))

(defun %fiveam-purge-ghost-tests (system-names)
  "Remove from FiveAM the tests made by a file the reload of SYSTEM-NAMES loads
again (%RELOADED-FILES, %FIVEAM-TEST-FILE), before that reload.  FiveAM keeps
every test it was ever given, so a test deleted from its file would outlive it on
this worker, reached by no suite and reported as never run; the reload makes the
current ones again.  A test of any other file stays, whatever its package -- one
a dependency defines, even in a package a reloaded file shares, would not come
back -- and so does a test whose file cannot be told, and every suite: a
def-suite replaces its suite when it runs again.

A test whose file is no file -- compiled under repl-eval, whose compilation unit
names its source \"repl-eval\" -- goes too when a reloaded file defines its
package: that file is where it came from, and the reload makes again what it
still holds -- unless a dependency the reload leaves as it is defines the
package too (%PACKAGES-ALSO-DEFINED-OUTSIDE).  Then the test may be that
dependency's, and it stays rather than a dependency's test be lost.  A test
deleted from a reloaded file there then stays too: reported as not run when the
reload makes its suite again, and still run when that suite is the dependency's
(FiveAM runs a suite's tests by name); a fresh worker drops it."
  (let ((test-names (%fiveam-symbol "TEST-NAMES"))
        (rem-test (%fiveam-symbol "REM-TEST")))
    (when (and test-names rem-test (fboundp test-names) (fboundp rem-test))
      (let ((files (%reloaded-files system-names)))
        (when files
          (let ((packages (%packages-defined-by files))
                (by-package '()))
            (dolist (name (remove-duplicates (funcall test-names)))
              (let* ((object (%fiveam-test-object name))
                     (file (and object (%fiveam-test-file object))))
                (when (and object (not (%fiveam-suite-p object)))
                  (cond ((member file files :test #'equal)
                         (funcall rem-test name))
                        ;; repl-eval's own marker only: any other relative
                        ;; name is a file loaded apart from the system, whose
                        ;; test the reload would not make again.
                        ((and (equal file "repl-eval")
                              (symbolp name)
                              (member (symbol-package name) packages))
                         (push name by-package))))))
            ;; A test that names no file goes by its package only where no
            ;; dependency left as it is defines that package too: such a test
            ;; may be that dependency's, which the reload would not make again.
            (when by-package
              (let ((shared (%packages-also-defined-outside
                             system-names files
                             (remove-duplicates (mapcar #'symbol-package by-package)))))
                (dolist (name by-package)
                  (unless (member (symbol-package name) shared)
                    (funcall rem-test name)))))))))))

(defun %fiveam-suites-under (suite-name)
  "Return an EQ table of the suite objects the suite SUITE-NAME holds, through its
sub-suites, itself included: what running it runs."
  (let ((seen (make-hash-table :test 'eq)))
    (labels ((visit (suite)
               (when (and (%fiveam-suite-p suite) (not (gethash suite seen)))
                 (setf (gethash suite seen) t)
                 (loop for (nil . child) in (%fiveam-suite-children suite)
                       do (visit child)))))
      (visit (%fiveam-test-object suite-name)))
    seen))

(defun %fiveam-root-suite (system-name suite-symbols)
  "Return the root suite among SUITE-SYMBOLS: the one named after SYSTEM-NAME's
primary system, or NIL."
  (find (asdf:primary-system-name system-name) suite-symbols
        :key #'string :test #'string-equal))

(defun %fiveam-specs-to-run (system-name suite-symbols)
  "Return SUITE-SYMBOLS without the suites the root suite's tree already holds,
the root itself kept: running both would run those suites twice.  SUITE-SYMBOLS
unchanged when there is no root suite, or when FiveAM's internals are not what
%FIVEAM-SUITES-UNDER expects."
  (let ((root (%fiveam-root-suite system-name suite-symbols)))
    (if (null root)
        suite-symbols
        (handler-case
            (let ((under-root (%fiveam-suites-under root)))
              (remove-if (lambda (suite)
                           (and (not (eq suite root))
                                (gethash (%fiveam-test-object suite) under-root)))
                         suite-symbols))
          (error () suite-symbols)))))

(defun %fiveam-reachability (system-name suite-symbols ran-names files)
  "Return (values UNREACHED OUTSIDE) for a run of SYSTEM-NAME's SUITE-SYMBOLS that
recorded the tests RAN-NAMES as reached (%FIVEAM-RUN-AND-COLLECT).
UNREACHED: tests defined in the system's namespace the run did not reach: neither
held by a run suite (%FIVEAM-SUITE-TEST-NAMES) nor recorded.  Both are needed.  A
suite's test with no assertions leaves no result, and a fiveam:run inside a later
test resets its status; a test run only as a dependency is in no suite.  A file
that declares its suite :in the root suite but loads before the root's file, on a
worker that loaded both before, leaves its tests under the previous root suite
object: the run then reports a pass without them.  So does a test only an OR's
unneeded alternative depends on.
OUTSIDE: run suites other than the root suite, the one named after the primary
system, that the root's tree does not hold (%FIVEAM-SUITES-UNDER).  run-tests
runs them, but a test-op running the root suite -- the
scaffold's does -- never reaches them, so the two runs differ unseen.
Both are lists of qualified names; OUTSIDE is NIL when no root suite is found."
  (let ((unreached (set-difference (%fiveam-system-test-names system-name files)
                                   (union (%fiveam-suite-test-names suite-symbols)
                                          ran-names)))
        (root (%fiveam-root-suite system-name suite-symbols)))
    (values (sort (mapcar #'%qualified-test-name unreached) #'string<)
            (and root
                 (let ((under-root (%fiveam-suites-under root)))
                   ;; FiveAM never drops a name from *TOPLEVEL-SUITES*: a suite
                   ;; first defined without :in stays listed once its file nests
                   ;; it.  The root's tree is what says where it hangs now.
                   (sort (mapcar #'%qualified-test-name
                                 (remove-if (lambda (suite)
                                              (or (eq suite root)
                                                  (gethash (%fiveam-test-object suite)
                                                           under-root)))
                                            suite-symbols))
                         #'string<))))))

(defun %fiveam-test-body (reader test)
  "Return TEST's body with an error handler just inside FiveAM's own handler.
RUN-TEST-LAMBDA formats unexpected errors directly, outside PROCESS-FAILURE.
Let the body's handlers (including SIGNALS) see the condition first. Forward
an escaping error to FiveAM with safe printer settings and the stack intact.
Check failures already have a reason. In debug mode FiveAM declines the error."
  (let ((body (funcall reader test))
        (check-failure (%fiveam-symbol "CHECK-FAILURE"))
        (on-error (%fiveam-symbol "*ON-ERROR*")))
    (lambda ()
      (handler-bind
          ((error (lambda (condition)
                    (unless (or (and check-failure (typep condition check-failure))
                                (and on-error (boundp on-error)
                                     (eq (symbol-value on-error) :debug)))
                      (%render-framework-report #'signal condition)))))
        (funcall body)))))

(defun %with-fiveam-variables (fn)
  "Call FN in a fresh FiveAM run, suppressing its output.
Clear the caller's CURRENT-TEST so the recorder sees the outer run even
when another FiveAM test calls RUN-TESTS."
  (let ((current (%fiveam-symbol "CURRENT-TEST")))
    (progv (list* (%fiveam-symbol "*PRINT-NAMES*") (%fiveam-symbol "*TEST-DRIBBLE*")
                  (when current (list current)))
        (list nil (make-broadcast-stream) nil)
      ;; PROCESS-FAILURE formats the reason before it signals or records it.
      (%call-with-framework-hook
       (%fiveam-symbol "PROCESS-FAILURE") #'%render-framework-report
       (lambda ()
         (%call-with-framework-hook (%fiveam-symbol "TEST-LAMBDA") #'%fiveam-test-body fn))))))

(defun %fiveam-run (test-spec)
  "Run FiveAM TEST-SPEC and return result list.
Wraps fiveam:run with output suppression.
Uses dynamic symbol resolution so FiveAM is an optional dependency."
  (let* ((fiveam-pkg (find-package :fiveam))
         (run-fn (and fiveam-pkg (fdefinition (find-symbol "RUN" fiveam-pkg)))))
    (if run-fn
        (%with-fiveam-variables (lambda () (funcall run-fn test-spec)))
        (error "FiveAM package not found; cannot run tests"))))

(defun %fiveam-attach-output (ht stdout stderr debug-output)
  "Attach captured STDOUT/STDERR/DEBUG-OUTPUT to a FiveAM result hash HT.
Each stream is added only when non-empty, mirroring the Rove backend.
Returns HT."
  (when (plusp (length stdout)) (setf (gethash "stdout" ht) stdout))
  (when (plusp (length stderr)) (setf (gethash "stderr" ht) stderr))
  (when (plusp (length debug-output))
    (setf (gethash "debug_output" ht) debug-output))
  ht)

(defun %fiveam-run-and-collect (specs crash-test-names)
  "Run each FiveAM spec in SPECS with output capture and return a result hash.
SPECS is a list of suite/test symbols passed to %FIVEAM-RUN.  On a runner
crash, returns a failure result with one failed entry per CRASH-TEST-NAMES
designator.  Shared by RUN-FIVEAM-TESTS and RUN-FIVEAM-SELECTED-TESTS so the
stream-capture, crash-handling, and result-assembly logic lives in one place.
Two more values follow the hash of a run that finished: the names of the tests
it reached -- started (%ENSURE-FIVEAM-START-RECORDER), skipped or left results
(%FIVEAM-RAN-TEST-NAMES, %FIVEAM-RESULT-TEST-NAMES) -- and T.
A crashed run returns its hash only.

Capture covers the thread the suite runs on.  Output from threads the suite
spawns is not captured and reaches the process's own stdout: in SBCL a new
thread starts from the GLOBAL value of a special, so these bindings are
invisible to it.  The Rove backend has the same property."
  (let ((start-time (get-internal-real-time))
        (stdout-stream (%make-capture-stream))
        (stderr-stream (%make-capture-stream))
        (debug-stream (%make-capture-stream))
        (started (make-hash-table :test 'eq))
        (recorder (ignore-errors (%ensure-fiveam-start-recorder)))
        all-results
        ran-names)
    (flet ((duration-ms ()
             (round (* 1000 (/ (- (get-internal-real-time) start-time)
                               internal-time-units-per-second))))
           (stdout () (bounded-output-string stdout-stream))
           (stderr () (bounded-output-string stderr-stream))
           (debug-output () (bounded-output-string debug-stream)))
      (handler-case
          (dolist (spec specs)
            (let ((results
                    (let ((*test-debug-output* debug-stream)
                          (*standard-output* stdout-stream)
                          (*error-output* stderr-stream)
                          (*fiveam-started-tests* started))
                      (%fiveam-run spec))))
              ;; Now: the next spec's run resets what this one reached.  The
              ;; started tests and the results keep what a run inside a test
              ;; reset already; the statuses add the skipped tests.
              (setf ran-names (union ran-names
                                     (union (%fiveam-ran-test-names)
                                            (%fiveam-result-test-names results))))
              (when results
                (setf all-results (append all-results results)))))
        (error (c)
          (return-from %fiveam-run-and-collect
            (%fiveam-attach-output
             (make-test-result
              :passed 0 :failed (length crash-test-names)
              :failed-tests
              (mapcar (lambda (name)
                        (make-failure-detail
                         :test-name name
                         :reason (format nil "FiveAM runner crashed: ~A"
                                         (%printed c :escape nil))))
                      crash-test-names)
              :framework :fiveam :duration (duration-ms))
             (stdout) (stderr) (debug-output)))))
      (multiple-value-bind (passed failed pending failure-details observations)
          (%fiveam-extract-results all-results started recorder)
        (values
         (%fiveam-attach-output
          (make-test-result
           :passed passed :failed failed :pending pending
           :failed-tests failure-details :observations observations
           :framework :fiveam :duration (duration-ms))
          (stdout) (stderr) (debug-output))
         (union ran-names (loop for name being the hash-keys of started collect name))
         t)))))

(defun run-fiveam-tests (system-name)
  "Run the FiveAM suites belonging to SYSTEM-NAME and return results.
Names identify candidate suites. Run only those belonging to SYSTEM-NAME
or its ASDF dependencies. Check every live child before running any suite.
Signals an error when no suite name matches SYSTEM-NAME instead of running
every suite registered in the image, so an explicit system name is never
silently widened into a full-image run.  When suite names do not follow the
system-name convention, pass TEST/TESTS to RUN-TESTS to select tests directly.
The result names the system's tests the run did not reach (\"unreached_tests\")
and the run suites outside the root suite (\"suites_outside_root\"), the two
ways a FiveAM run and the system's test-op silently part (%FIVEAM-REACHABILITY)."
  (log-event :info "test.runner" "framework" "fiveam" "system" system-name)
  (let* ((files (%fiveam-scope-files system-name))
         ;; A name shared by a sibling system makes it a candidate only.
         ;; Discard foreign roots before looking for nested suites.
         (suite-symbols (remove-if-not (lambda (name) (%fiveam-in-scope-p name files))
                                       (%find-fiveam-suites-for-system system-name))))
    (unless suite-symbols
      (error 'test-resolution-error
             :system-name system-name
             :detail (format nil "No FiveAM suite matches system ~A and belongs to it ~
                                  or its ASDF dependencies." system-name)
             :hint "Name a suite or its package after the system, or pass TEST/TESTS instead."))
    ;; FiveAM never drops a name from *TOPLEVEL-SUITES*, so a suite nested
    ;; since it was first defined is listed there too.  fiveam:run of it and of
    ;; the root suite would run it twice; the root's run covers it.
    (setf suite-symbols (%fiveam-specs-to-run system-name suite-symbols))
    (%check-fiveam-scope system-name suite-symbols files)
    (multiple-value-bind (result ran-names finished)
        (%fiveam-run-and-collect suite-symbols (list system-name))
      (multiple-value-bind (unreached outside)
          ;; A check on top of a finished run: if FiveAM's internals are not
          ;; what it expects, the run's own result stands as it is.
          (if finished
              (handler-case (%fiveam-reachability system-name suite-symbols ran-names files)
                (error () (values nil nil)))
              (values nil nil))
        (when unreached
          (setf (gethash "unreached_tests" result) (coerce unreached 'vector)))
        (when outside
          (setf (gethash "suites_outside_root" result) (coerce outside 'vector))))
      result)))

(defun run-fiveam-selected-tests (test-symbols)
  "Run the resolved FiveAM tests or suites in TEST-SYMBOLS and return structured results."
  (log-event :info "test.runner" "framework" "fiveam" "selected_tests"
             (format nil "~{~A~^, ~}" test-symbols))
  (values (%fiveam-run-and-collect test-symbols test-symbols)))

(defmethod backend-run-system ((framework (eql :fiveam)) system-name)
  (run-fiveam-tests system-name))

(defmethod backend-run-selected ((framework (eql :fiveam)) system-name test tests)
  (let ((names (%selected-test-symbols test tests framework)))
    (%check-fiveam-scope system-name names (%fiveam-scope-files system-name))
    (run-fiveam-selected-tests names)))

(defmethod backend-forget-before-clear ((framework (eql :fiveam)) system-names)
  (%fiveam-purge-ghost-tests system-names))
