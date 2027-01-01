;;;; src/test-runner/reload.lisp
;;;;
;;;; Force-reloading a test system and knowing which files and packages a reload touches.

(defpackage #:cl-mcp/src/test-runner/reload
  (:use #:cl)
  (:import-from #:cl-mcp/src/log
                #:log-event)
  (:import-from #:cl-mcp/src/utils/paths
                #:discover-asd-in-project)
  (:import-from #:cl-mcp/src/project-root
                #:system-left-by-root-change)
  (:import-from #:cl-mcp/src/utils/fasls
                #:delete-same-second-fasls
                #:fasl-source-directory
                #:prepare-local-dependencies)
  (:import-from #:cl-mcp/src/utils/compilation-unit
                #:call-with-own-compilation-unit)
  (:import-from #:cl-mcp/src/warning-records
                #:%in-project-predicate
                #:%make-warning-record
                #:%redefinition-warning-p
                #:%warning-record-tables
                #:load-failure-kind)
  (:import-from #:cl-mcp/src/test-runner/detection
                #:%transitive-dependency-names)
  (:import-from #:cl-mcp/src/test-runner/result
                #:%erring-file-text
                #:%format-load-error
                #:test-system-compile-failed
                #:test-system-load-failed
                #:test-system-not-found)
  (:import-from #:cl-mcp/src/test-runner/protocol
                #:*test-backends*
                #:backend-forget-after-asd-reload
                #:backend-forget-before-clear)
  (:export #:load-test-systems
           #:%call-with-load-lock
           #:%ensure-system-loaded
           #:%find-rove-test-sub-systems
           #:%function-file
           #:%packages-also-defined-outside
           #:%packages-defined-by
           #:%planned-loads
           #:%reloaded-file-names
           #:%reloaded-files
           #:%removed-test-file-package-p
           #:*load-lock-wrapper*
           #:*preparing-test-reload*))

(in-package #:cl-mcp/src/test-runner/reload)

(defvar *load-lock-wrapper* nil
  "Optional function of one argument (a thunk) wrapping RUN-TESTS' load phase.
When non-NIL, RUN-TESTS calls it with a thunk that force-reloads the test
system, so a caller can serialize ASDF loads without holding its lock for the
whole test run.  The worker binds this to an *ASDF-LOAD-LOCK* acquisition (see
cl-mcp/src/worker/handlers); test execution itself deliberately runs outside
the wrapper, because arbitrary test code may block on that same lock and the
worker dispatches handlers on the calling thread.")

(defun %call-with-load-lock (thunk)
  "Call THUNK, routing it through *LOAD-LOCK-WRAPPER* when one is installed."
  (if *load-lock-wrapper*
      (funcall *load-lock-wrapper* thunk)
      (funcall thunk)))

(defun %extract-defpackage-names-from-file (pathname &optional scan-package)
  "Return a list of package names mentioned in `(defpackage ...)' forms
of the Lisp source file at PATHNAME, top level or inside an EVAL-WHEN, PROGN or
LOCALLY; one a macro the file defines writes is not seen. Silently returns NIL
on any error.

READ interns every unqualified symbol it reads into *PACKAGE*, so the scan
must not run in CL-USER: one %ROVE-PURGE-GHOST-SUITES traversal of a large
dependency graph reads over a thousand files and would leave every symbol
in them behind.  SCAN-PACKAGE names a throwaway package to intern into.
When it is NIL one is created and deleted around the read; a caller
scanning many files should create one and pass it in.

The scan package uses CL, so DEFPACKAGE, keywords, #:-prefixed uninterned
symbols and package-qualified symbols all read exactly as they did in
CL-USER -- only the resting place of newly created symbols changes.  The
names returned are strings and stay valid after the package is deleted."
  (let ((own-package (unless scan-package
                       (make-package (gensym "CL-MCP-DEFPACKAGE-SCAN")
                                     :use '(:cl)))))
    (unwind-protect
        (handler-case
            (with-open-file (stream pathname :direction :input)
              (let ((*read-eval* nil)
                    (*package* (or scan-package own-package))
                    (names nil))
                (labels ((note (form)
                           (when (and (consp form) (symbolp (car form)))
                             (let ((head (symbol-name (car form))))
                               (cond
                                 ((and (member head '("DEFPACKAGE" "DEFINE-PACKAGE")
                                               :test #'string=)
                                       (consp (cdr form)))
                                  (let ((name-form (second form)))
                                    (push (cond ((stringp name-form) name-form)
                                                ((symbolp name-form) (symbol-name name-form))
                                                (t nil))
                                          names)))
                                 ;; Still top level: a DEFPACKAGE inside one is
                                 ;; the file's as much as a bare one.
                                 ((and (string= head "EVAL-WHEN") (listp (cdr form)))
                                  (mapc #'note (cddr form)))
                                 ((member head '("PROGN" "LOCALLY") :test #'string=)
                                  (mapc #'note (cdr form))))))))
                  (loop
                   (let ((form (handler-case (read stream nil :eof)
                                 (error () :eof))))
                     (when (eq form :eof) (return))
                     ;; A malformed form -- (progn . x) -- skips itself only.
                     (ignore-errors (note form)))))
                (remove-if-not #'stringp (nreverse names))))
          (error () nil))
      (when own-package
        (ignore-errors (delete-package own-package))))))

(defun %loaded-system-by-name (name)
  "Return the system named NAME that this image may have loaded: the registered
one, or else the one a root change unregistered (SYSTEM-LEFT-BY-ROOT-CHANGE),
whose files' packages and tests are still here.  NIL when neither exists.
Never FIND-SYSTEM; see %TRANSITIVE-DEPENDENCY-NAMES."
  (or (ignore-errors (asdf:registered-system name))
      (system-left-by-root-change name)))

(defvar *preparing-test-reload* nil
  "True while reading definitions and planning a test reload. A build helper
loaded during this phase needs its own cleanup before its load action.")

(defvar *reload-plan* nil
  "Pair of system name and ASDF plan while the backends forget tests before a load.")

(defun %planned-loads (system-name)
  "Return the Lisp files ASDF still has to load.
Use the actual plan when called from its pre-load hook. Outside a reload, ask
ASDF for a plan without performing any of its actions."
  (asdf/session:with-asdf-session ()
    (let ((plan (if (and *reload-plan* (equal system-name (car *reload-plan*)))
                    (cdr *reload-plan*)
                    (asdf:make-plan nil 'asdf:load-op (asdf:find-system system-name)))))
      (loop for (operation . component) in (asdf/plan:plan-actions plan)
            when (and (typep operation 'asdf:load-op)
                      (typep component 'asdf:cl-source-file)
                      ;; A :defsystem-depends-on encountered later in planning
                      ;; can have loaded this file already. PERFORM-PLAN skips it.
                      (not (asdf/plan:action-already-done-p plan operation component)))
              collect component))))

(defun %function-file (function)
  "Return the namestring of the file FUNCTION was compiled in, as SBCL names a
function compiled there -- (LAMBDA () :IN \"<file>\") -- or NIL when its name
tells none.  A file compiled under repl-eval is named \"repl-eval\"."
  (let* ((name (and (functionp function)
                    (ignore-errors (sb-kernel:%fun-name function))))
         (in (and (consp name) (member :in name))))
    (and in (stringp (second in)) (second in))))

(defun %reloaded-file-names (components)
  "Return (values FILES PACKAGES) for COMPONENTS, the source files a load is
about to load again: FILES, the namestrings each may be known by -- its source,
its fasl, and the truenames of both -- and PACKAGES, those the sources define
with DEFPACKAGE that exist in this image."
  (let ((files '())
        (packages '())
        (scan-package (make-package (gensym "CL-MCP-DEFPACKAGE-SCAN") :use '(:cl))))
    (flet ((note (path)
             (when path
               (pushnew (namestring path) files :test #'string=)
               (let ((true (ignore-errors (probe-file path))))
                 (when true (pushnew (namestring true) files :test #'string=))))))
      (unwind-protect
           (dolist (component components)
             (let ((source (ignore-errors (asdf:component-pathname component))))
               (note source)
               (mapc #'note (ignore-errors (asdf:output-files 'asdf:compile-op component)))
               (when (and source (probe-file source))
                 (dolist (name (%extract-defpackage-names-from-file source scan-package))
                   (let ((package (find-package name)))
                     (when package (pushnew package packages)))))))
        (ignore-errors (delete-package scan-package))))
    (values files packages)))

(defclass %test-system-load-plan (asdf/plan:sequential-plan)
  ((sources :initform (make-hash-table :test 'eq) :reader %plan-sources)
   (before-load :initarg :before-load :initform nil :reader %before-load))
  (:documentation "ASDF's sequential plan with the dependency files visited during planning."))

(defmethod asdf/plan:record-dependency :after ((plan %test-system-load-plan)
                                                operation (file asdf:cl-source-file))
  ;; PLAN-ACTIONS alone omits up-to-date dependencies, including files whose
  ;; source and output have the same timestamp but different contents.
  (declare (ignore operation))
  (setf (gethash file (%plan-sources plan)) t))

(defmethod asdf/plan:perform-plan :around ((plan %test-system-load-plan) &key)
  ;; Discard invalid plans before ASDF opens its compilation unit. Unwinding
  ;; through that unit would add a spurious fatal error to SBCL's diagnostics.
  (when (%before-load plan)
    (funcall (%before-load plan) plan))
  (call-next-method))

(defun %rove-main-load-action-p (action)
  (destructuring-bind (operation . component) action
    (and (typep operation 'asdf:load-op)
         (typep component 'asdf:cl-source-file)
         (string= "rove/main" (asdf:component-name (asdf:component-system component))))))

(defmethod asdf/plan:perform-plan ((plan %test-system-load-plan) &key)
  (let* ((actions (asdf/plan:plan-actions plan))
         (rove-main-load (find-if #'%rove-main-load-action-p actions)))
    (if rove-main-load
        ;; ASDF's standard sequential execution, preserving action order,
        ;; application methods, restarts, and completed-action bookkeeping.
        (dolist (action actions)
          (destructuring-bind (operation . component) action
            (unless (asdf/plan:action-already-done-p plan operation component)
              (if (eq action rove-main-load)
                  (with-standard-io-syntax
                    (asdf/action:perform-with-restarts operation component))
                  (asdf/action:perform-with-restarts operation component))
              (asdf/plan:mark-as-done plan operation component))))
        (call-next-method))))

(defun %prepare-plan-dependencies (system-name plan)
  "Check all files ASDF visited, including local subtrees visited before PLAN."
  (let ((sources (%plan-sources plan)))
    ;; FIND-SYSTEM can load :defsystem-depends-on before RECORD-DEPENDENCY
    ;; sees a file. Only a local candidate among those files needs a full walk.
    (prepare-local-dependencies
     system-name
     (loop for file being the hash-keys of sources collect file)
     (loop for action being the hash-keys of
             (asdf/session:visited-actions asdf/session:*asdf-session*)
           for component = (asdf/action:action-component action)
           when (and (typep component 'asdf:cl-source-file)
                     (not (gethash component sources)))
             collect component))))

(defun %load-test-system (system-name &optional invalidate-session)
  "Check dependencies and forget tests before executing ASDF's load actions.
Use the actual plan on an ordinary worker reload. A surrounding TEST-OP can
have marked whole subtrees done, and a custom plan need not record visits.
In those cases keep the independent dependency walk."
  (let ((after-load nil)
        (session asdf/session:*asdf-session*))
    (flet ((forget-tests (plan)
             (let ((*reload-plan* (when plan (cons system-name plan))))
               (dolist (framework *test-backends*)
                 (ignore-errors (backend-forget-after-asd-reload framework system-name))))
             ;; With no supplied plan, a backend can itself start a nested load.
             (when *preparing-test-reload* (setf *preparing-test-reload* nil)))
           (load-with-hook (hook)
             (asdf:load-system system-name :plan-class '%test-system-load-plan
                                           :plan-options (list :before-load hook))))
      (if (or (and asdf/session:*asdf-session* (not invalidate-session))
              (not (eq asdf/plan:*plan-class* 'asdf/plan:sequential-plan)))
          (progn
            (multiple-value-bind (callbacks invalidated)
                ;; Keep lookup's system definitions in the session cache so
                ;; REQUIRED-COMPONENTS doesn't re-run a :defsystem-depends-on
                ;; inside its walk and lose the files it marks as visited.
                (asdf/session:with-asdf-session ()
                  (prepare-local-dependencies system-name))
              (setf after-load callbacks)
              (when invalidated
                (when invalidate-session (funcall invalidate-session))
                (setf asdf/session:*asdf-session* nil)))
            (forget-tests nil)
            (if (eq asdf/plan:*plan-class* 'asdf/plan:sequential-plan)
                (load-with-hook nil)
                (asdf/session:with-asdf-session ()
                  (asdf:load-system system-name)
                  (setf session asdf/session:*asdf-session*))))
          (unless (block first-plan
                    (load-with-hook
                     (lambda (plan)
                       (multiple-value-bind (callbacks invalidated)
                           (%prepare-plan-dependencies system-name plan)
                         (setf after-load callbacks)
                         ;; Unwind ASDF's session before replanning. No actions or
                         ;; registry deletions may use the discarded plan.
                         (when invalidated (return-from first-plan nil)))
                       (forget-tests plan))))
            ;; Signal before the second plan. Even if it fails, the old
            ;; session can no longer vouch for any of its completed actions.
            (when invalidate-session (funcall invalidate-session))
            (let ((asdf/session:*asdf-session* nil))
              (asdf/session:with-asdf-session ()
                (load-with-hook #'forget-tests)
                (setf session asdf/session:*asdf-session*))))))
    (mapc #'funcall after-load)
    (if invalidate-session session t)))

(defstruct test-reload
  "The work to do before loading any of the requested systems."
  (scanned (make-hash-table :test 'equal))
  (targets nil)
  (definitions nil))

(defun %collect-test-system (system-name reload)
  "Read registered components before clearing any of them. Siblings in the
same primary system and source directory share one FASL scan."
  (unless (asdf:find-system system-name nil)
    (let ((asd (discover-asd-in-project system-name)))
      (when asd
        (log-event :info "test.runner.discover"
                   "system" system-name "asd_path" (namestring asd))
        (asdf:load-asd asd))))
  (let ((tree (cons (asdf:primary-system-name system-name)
                    (fasl-source-directory system-name))))
    (unless (gethash tree (test-reload-scanned reload))
      ;; A file edited in the second its FASL was written looks current to ASDF.
      (let ((stale (delete-same-second-fasls system-name)))
        (setf (gethash tree (test-reload-scanned reload)) t)
        (when (plusp stale)
          (log-event :info "test.runner.same-second-fasls"
                     "system" system-name "deleted" stale)))))
  (let ((system (asdf:find-system system-name nil)))
    (when system
      (let ((source (ignore-errors (asdf:system-source-file system))))
        (when source
          (pushnew (cons source system-name) (test-reload-definitions reload)
                   :key #'car :test #'equal)))
      (dolist (name (cons system-name (%find-rove-test-sub-systems system-name)))
        (pushnew name (test-reload-targets reload) :test #'equal)))))

(defun %refresh-test-definitions (reload &optional starting)
  "Forget the union of the targets once, then re-read each .asd once.
A later sibling must never clear a suite that was just loaded."
  (let ((targets (nreverse (test-reload-targets reload)))
        (*preparing-test-reload* t))
    (when targets
      (dolist (framework *test-backends*)
        (ignore-errors (backend-forget-before-clear framework targets)))
      ;; Rove must see the sub-systems' DEFTEST forms again after purging.
      (dolist (name targets)
        (ignore-errors (asdf:clear-system name)))
      (loop for (source . name) in (nreverse (test-reload-definitions reload))
            do (when starting (funcall starting name))
               (ignore-errors (asdf:load-asd source))))))

(defun %ensure-system-loaded (system-name &key collect-into invalidate-session)
  "Force-reload SYSTEM-NAME so tests always run against the latest source.
Clears ASDF's loaded state for the system, then reloads.  This ensures
that files edited on disk (e.g., via lisp-edit-form in the parent process)
are recompiled before tests execute.  Dependencies whose source files
have not changed are skipped by ASDF's timestamp check (negligible overhead).
That check has one-second resolution. Invalidate ambiguous FASLs in the test
system's own tree and in local dependencies with a different primary name
before asking the backends which files will reload.

With COLLECT-INTO, only collect work for a shared reload. With INVALIDATE-SESSION,
load in the prepared session and call that function before replanning.

Captures compile-time diagnostics during the load phase so that on
failure the tail of the captured output is included in the error
message. Two complementary capture paths are used:
  1. HANDLER-BIND on WARNING collects individual warning conditions as
     they fire.
  2. The ASDF:LOAD-SYSTEM call runs with *ERROR-OUTPUT* bound to a
     string stream, inside a compilation unit that ends within that
     binding (CALL-WITH-OWN-COMPILATION-UNIT), so SBCL's
     compilation-unit summary (which enumerates caught fatal errors and
     non-fatal warnings) fires into our capture before exiting the
     scope.
Package-variance warnings and 'caught N ERROR condition' summaries
surface to the caller instead of being swallowed into an opaque
COMPILE-FILE-ERROR."
  (let ((*preparing-test-reload* t)
        (asdf/session:*asdf-session* asdf/session:*asdf-session*)
        (captured-warnings (make-string-output-stream))
        (captured-stderr (make-string-output-stream))
        ;; Full warnings signalled while a file compiled: what ASDF refuses a
        ;; file for.  Recorded in the handler, where the compiler's place for
        ;; them can still be read.
        (refusing '())
        ;; The file being compiled or loaded when the last error was
        ;; signalled, as (VERB PATHNAME): an error FiveAM signals there, such
        ;; as "Unknown suite", names no file of its own.
        (erring-file nil)
        ;; True while ASDF:LOAD-SYSTEM runs with *ERROR-OUTPUT* captured.
        (loading nil))
    (handler-case
        (handler-bind
            ((error
              (lambda (c)
                (declare (ignore c))
                (let ((file (or (and *compile-file-truename*
                                     (list "compiling" *compile-file-truename*))
                                (and *load-truename* (list "loading" *load-truename*)))))
                  (when file (setf erring-file file)))))
             (warning
              (lambda (c)
                ;; A bare copy only where nothing else writes the warning: the
                ;; compiler writes one signalled while a file compiles, with
                ;; its place, and WARN one signalled during the load into
                ;; CAPTURED-STDERR.  A redefinition notice is muffled below.
                (unless (or *compile-file-truename* loading (%redefinition-warning-p c))
                  (format captured-warnings "~A~%" c))
                (when (and *compile-file-truename*
                           (not (typep c 'style-warning))
                           (not (%redefinition-warning-p c)))
                  (push (%make-warning-record c) refusing))
                ;; Dropped as load-system drops it: redefining is what a reload
                ;; does.  A style warning, so no compile's failure-p changes.
                (when (and (%redefinition-warning-p c) (find-restart 'muffle-warning c))
                  (invoke-restart 'muffle-warning)))))
          (progn
            (unless invalidate-session
              (let ((reload (or collect-into (make-test-reload))))
                (%collect-test-system system-name reload)
                (unless collect-into
                  (%refresh-test-definitions reload))))
            (unless collect-into
              (setf loading t)
              (let ((*error-output* captured-stderr))
                (call-with-own-compilation-unit
                 (lambda () (%load-test-system system-name invalidate-session)))))))
      (error (c)
        (let* ((warnings-text (get-output-stream-string captured-warnings))
               (stderr-text (get-output-stream-string captured-stderr))
               (combined (concatenate 'string warnings-text stderr-text)))
          (cond
            ((and (typep c 'asdf:missing-component)
                  (null (asdf:find-system system-name nil)))
             ;; Not a load that went wrong: there is no such system.  Its
             ;; own condition, so the result does not blame the worker.
             (error 'test-system-not-found
                    :format-control "~A"
                    :format-arguments
                    (list (%format-load-error system-name c combined))))
            ;; A file that did not compile: the file is the cause.  When it
            ;; was refused for a warning, the records say where that is.
            ((typep c 'uiop:compile-file-error)
             (error 'test-system-compile-failed
                    :format-control "~A"
                    :format-arguments
                    (list (%format-load-error system-name c combined))
                    :records (and refusing
                                  (%warning-record-tables
                                   (reverse refusing)
                                   :in-project (%in-project-predicate system-name)))))
            (t
             (multiple-value-bind (kind detail) (load-failure-kind c)
               (if kind
                   (error 'test-system-load-failed
                          :kind kind :detail detail
                          :format-control "~A"
                          :format-arguments
                          (list (%format-load-error system-name c combined
                                                    (%erring-file-text erring-file))))
                   (error "~A"
                          (%format-load-error system-name c combined
                                              (%erring-file-text erring-file))))))))))))

(defun %forget-incomplete-actions ()
  "Do not let a failed plan satisfy a later sibling's dependencies."
  (let ((visited (asdf/session:visited-actions asdf/session:*asdf-session*)))
    (loop for action being the hash-keys of visited using (hash-value status)
          unless (asdf/plan:status-done-p status)
            do (remhash action visited))))

(defun load-test-systems (names starting loaded failed)
  "Prepare NAMES together, then load them in a shared ASDF session.
Call STARTING with the active name, LOADED with the name and session
on success, or FAILED with the name and condition. The caller holds its load lock."
  (let ((reload (make-test-reload))
        (pending nil))
    (dolist (name names)
      (funcall starting name)
      (handler-case
          (progn
            (%ensure-system-loaded name :collect-into reload)
            (push name pending))
        (simple-error (e) (funcall failed name e))))
    (%refresh-test-definitions reload starting)
    (setf pending (nreverse pending))
    ;; Invalidation needs a fresh session. On ordinary load failure keep
    ;; successful dependencies but forget incomplete actions. ASDF otherwise
    ;; sees them as planned and skips them in a later dependent's plan.
    (loop while pending
          do (asdf/session:with-asdf-session (:override t :override-cache t)
               (let ((discard nil))
                 (flet ((invalidate () (setf discard t)))
                   (loop for name = (pop pending)
                         while name
                         do (funcall starting name)
                            (handler-case
                                (funcall loaded name
                                         (%ensure-system-loaded
                                          name :invalidate-session #'invalidate))
                              (simple-error (e)
                                (funcall failed name e)
                                (unless discard (%forget-incomplete-actions))))
                         until discard)))))))

(defun %find-rove-test-sub-systems (system-name)
  "Return test sub-system names from SYSTEM-NAME's ASDF :depends-on.
Filters string dependencies that have SYSTEM-NAME/ as a prefix.
Used to detect aggregate test systems (e.g., my-proj/tests) whose
sub-systems (my-proj/tests/foo-test) hold the actual Rove suites."
  (let* ((sys (ignore-errors (asdf:find-system system-name nil)))
         (deps (when sys
                 (ignore-errors (asdf:system-depends-on sys))))
         (prefix (concatenate 'string (string-downcase system-name) "/")))
    (remove-if-not (lambda (dep)
                     (and (stringp dep)
                          (uiop:string-prefix-p prefix dep)))
                   deps)))

(defun %removed-test-file-package-p (package)
  "True when PACKAGE is a package-inferred component's whose file is gone: a test
file deleted while this worker kept what it had loaded from it."
  (let ((system (ignore-errors
                 (asdf:find-system (string-downcase (package-name package)) nil))))
    (and system
         (typep system 'asdf:package-inferred-system)
         (let ((files (remove-if-not #'asdf:component-pathname
                                     (asdf:component-children system))))
           (and files
                (notany (lambda (file) (probe-file (asdf:component-pathname file)))
                        files))))))

(defun %reloaded-files (system-names)
  "Return the namestrings of the files a reload of SYSTEM-NAMES, systems just
cleared, loads again: each source file component of theirs, and its fasl.  A
dependency is not followed -- a system not cleared is not reloaded."
  (let ((files '()))
    (labels ((note (path)
               (when path
                 (pushnew (namestring path) files :test #'string=)
                 (let ((true (ignore-errors (probe-file path))))
                   (when true (pushnew (namestring true) files :test #'string=)))))
             (walk (component)
               (cond ((typep component 'asdf:cl-source-file)
                      (note (ignore-errors (asdf:component-pathname component)))
                      (mapc #'note (ignore-errors
                                    (asdf:output-files 'asdf:compile-op component))))
                     ((typep component 'asdf:parent-component)
                      (mapc #'walk (asdf:component-children component))))))
      (dolist (name system-names)
        (let ((system (%loaded-system-by-name name)))
          (when system (walk system)))))
    files))

(defun %packages-defined-by (files)
  "Return the packages the Lisp source files among FILES, namestrings, define with
DEFPACKAGE or DEFINE-PACKAGE, as far as they exist in this image."
  (let ((scan-package (make-package (gensym "CL-MCP-DEFPACKAGE-SCAN") :use '(:cl))))
    (unwind-protect
         (remove-duplicates
          (loop for file in files
                when (and (member (pathname-type (uiop:parse-native-namestring file))
                                  '("lisp" "cl" "lsp") :test #'equalp)
                          (probe-file file))
                  append (loop for name in (%extract-defpackage-names-from-file
                                            file scan-package)
                               for package = (find-package name)
                               when package collect package)))
      (ignore-errors (delete-package scan-package)))))

(defun %packages-also-defined-outside (system-names files packages)
  "Return those of PACKAGES that a source file of a dependency of SYSTEM-NAMES
also defines, a file not among FILES (%RELOADED-FILES): a dependency the reload
does not load again.  Only a file whose text names the package is read."
  (let ((outside '())
        (names (mapcar #'package-name packages)))
    (dolist (dependency (remove-duplicates
                         (loop for name in system-names
                               append (ignore-errors (%transitive-dependency-names name)))
                         :test #'string=))
      (let ((system (and (not (member dependency system-names :test #'string=))
                         (%loaded-system-by-name dependency))))
        (when system
          (dolist (file (%source-files-of system))
            (let ((namestring (namestring file)))
              (unless (member namestring files :test #'string=)
                (let ((text (ignore-errors (uiop:read-file-string file))))
                  (when (and text
                             (some (lambda (name) (search name text :test #'char-equal))
                                   names))
                    (dolist (package (%packages-defined-by (list namestring)))
                      (when (member package packages)
                        (pushnew package outside)))))))))))
    outside))

(defun %source-files-of (system)
  "Return the pathnames of SYSTEM's Lisp source file components."
  (let ((files '()))
    (labels ((walk (component)
               (cond ((typep component 'asdf:cl-source-file)
                      (let ((path (ignore-errors (asdf:component-pathname component))))
                        (when path (push path files))))
                     ((typep component 'asdf:parent-component)
                      (mapc #'walk (asdf:component-children component))))))
      (walk system))
    files))
