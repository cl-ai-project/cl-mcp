;;;; src/utils/lenient-read.lisp
;;;;
;;;; Lenient package resolution for reader operations.
;;;; Creates ephemeral stub packages on demand when the reader encounters
;;;; unknown package-qualified symbols, and cleans them up afterward.

(defpackage #:cl-mcp/src/utils/lenient-read
  (:use #:cl)
  (:import-from #:eclector.reader
                #:package-does-not-exist
                #:symbol-does-not-exist
                #:symbol-is-not-external)
  (:export #:call-with-lenient-packages
           #:call-with-managed-packages
           #:with-source-package-recovery
           #:lenient-package-p
           #:*homeless-due-to-teardown*
           #:record-homeless-on-teardown))

(in-package #:cl-mcp/src/utils/lenient-read)

(defvar *managed-lenient-packages* nil
  "Additional package objects treated as writable temporary packages.
Bound by parent-side package-context synthesis so the lenient reader can
intern/export symbols into pre-created local nickname target stubs.")

(defvar *homeless-due-to-teardown*
  #+sbcl (make-hash-table :test #'eq :weakness :key :synchronized t)
  #-sbcl (make-hash-table :test #'eq)
  "Weak-key hash table of symbols that became homeless because the
synthesized package they were interned in was torn down at the end
of a reader operation (either a lenient stub or a file-package
context). Used by display code like lisp-read-file's form printer to
decide whether to render a homeless symbol as `#:foo' (genuinely
uninterned in source) or as plain `foo' (became homeless only as a
side effect of package teardown).

Entries are weakly held, so they disappear automatically when the
owning CST form is garbage-collected.")

(defun record-homeless-on-teardown (pkg)
  "Register every symbol whose home is PKG as becoming homeless due
to teardown. Must be called BEFORE `delete-package' so that the
symbols' home-package relationship is still intact. Silently does
nothing for NIL or deleted packages."
  (when (and pkg (packagep pkg) (package-name pkg))
    (do-symbols (s pkg)
      (when (eq (symbol-package s) pkg)
        (setf (gethash s *homeless-due-to-teardown*) t)))))

(defun %find-restart-by-name (name-string condition)
  "Find the first restart whose name matches NAME-STRING by string comparison.
Uses SYMBOL-NAME to avoid package-qualification issues with restart names
that may be internal to other packages (e.g., Eclector)."
  (dolist (r (compute-restarts condition))
    (when (and (restart-name r)
               (string= name-string
                        (symbol-name (restart-name r))))
      (return r))))

#+sbcl
(defun %find-restart-by-name-and-description (name-string desc-pattern
                                              condition)
  "Find a restart matching NAME-STRING whose description contains DESC-PATTERN.
Used for SBCL reader restarts where multiple restarts share the same name
but differ in scope (e.g., reader RETRY vs file-loader RETRY)."
  (dolist (r (compute-restarts condition))
    (when (and (restart-name r)
               (string= name-string
                        (symbol-name (restart-name r))))
      (let ((desc (format nil "~A" r)))
        (when (search desc-pattern desc :test #'char-equal)
          (return r))))))

(defun %handle-eclector-package-missing (condition stubs)
  "Handle Eclector's package-does-not-exist condition.
Creates a stub package and invokes the USE-PACKAGE restart."
  (let ((name (eclector.reader::desired-package-name condition)))
    (unless (find-package name)
      (push (make-package name :use nil) (car stubs)))
    (let ((r (%find-restart-by-name "USE-PACKAGE" condition)))
      (when r
        (invoke-restart r (find-package name))))))

(defun %bare-symbol-in-user (name provider)
  "Return the temporary symbol read for NAME before PROVIDER:NAME.
Both packages must belong to the synthesized reader context. A shadowing
symbol stays local, and a second provider must still conflict with the first."
  (when (and (member *package* *managed-lenient-packages*)
             (member provider *managed-lenient-packages*)
             (member provider (package-use-list *package*)))
    (multiple-value-bind (symbol status) (find-symbol name *package*)
      (when (and (eq status :internal)
                 (eq (symbol-package symbol) *package*)
                 (not (member symbol (package-shadowing-symbols *package*)))
                 (notany (lambda (used)
                           (eq :external (nth-value 1 (find-symbol name used))))
                         (package-use-list *package*)))
        symbol))))

(defun %export-stub-symbol (name package)
  "Make NAME external in the temporary PACKAGE for a single-colon read.
If a bare token came first, the reader has already put a symbol for it in
the package using this stub. Export that very symbol so both tokens agree."
  (multiple-value-bind (symbol status) (find-symbol name package)
    (unless status
      (setf symbol (or (%bare-symbol-in-user name package) (make-symbol name)))
      (import symbol package))
    (export symbol package)
    symbol))

(defun %handle-eclector-symbol-missing (condition stubs)
  "Handle Eclector's symbol-does-not-exist condition.
Only handles the condition if the symbol's package is a stub we created.
For real packages, lets the error propagate so typos are reported normally.
Interns and exports the symbol via USE-VALUE to prevent subsequent
symbol-is-not-external errors on repeated single-colon access."
  (let ((pkg (eclector.reader::desired-symbol-package condition)))
    (when (and pkg
               (or (member pkg (car stubs) :test #'eq)
                   (member pkg *managed-lenient-packages* :test #'eq)))
      (let* ((name (eclector.reader::desired-symbol-name condition))
             (symbol (%export-stub-symbol name pkg))
             (restart (%find-restart-by-name "USE-VALUE" condition)))
        (when restart (invoke-restart restart symbol))))))

(defun %handle-eclector-symbol-not-external (condition stubs)
  "Handle Eclector's symbol-is-not-external condition.
Only handles the condition if the symbol's package is a stub we created.
Invokes the USE-ANYWAY restart to accept the internal symbol as-is."
  (let ((pkg (eclector.reader::desired-symbol-package condition)))
    (when (and pkg
               (or (member pkg (car stubs) :test #'eq)
                   (member pkg *managed-lenient-packages* :test #'eq)))
      (let ((r (%find-restart-by-name "USE-ANYWAY" condition)))
        (when r
          (invoke-restart r))))))

#+sbcl
(defun %handle-sbcl-reader-package-error (condition stubs)
  "Resolve an absent package or a symbol in a temporary package.
For a missing package SBCL supplies the package name. For a missing or
non-external symbol it supplies the actual package object. Only temporary
packages of this read, including those of enclosing contexts, may change."
  (let ((package (package-error-package condition)))
    (cond
      ((stringp package)
       (let ((retry (%find-restart-by-name-and-description "RETRY" "finding" condition)))
         (when retry
           (unless (find-package package)
             (push (make-package package :use nil) (car stubs)))
           (invoke-restart retry))))
      ((and (packagep package) (lenient-package-p package))
       (let ((name (first (simple-condition-format-arguments condition)))
             (continue (find-restart 'continue condition)))
         (when (and continue (stringp name))
           (%export-stub-symbol name package)
           (invoke-restart continue)))))))

(defun %cleanup-stub-packages (stubs)
  "Delete all stub packages, first recording their soon-to-be-homeless
symbols in *HOMELESS-DUE-TO-TEARDOWN* and uninterning them.
Safe to call even if packages have already been deleted."
  (dolist (pkg stubs)
    (let ((name (ignore-errors (package-name pkg))))
      (when (and name (find-package name))
        (record-homeless-on-teardown pkg)
        (do-symbols (s pkg)
          (unintern s pkg))
        (delete-package pkg)))))

(defvar *lenient-stub-cells* '()
  "The stub cells of the CALL-WITH-LENIENT-PACKAGES calls in progress,
innermost first: each a list whose car is the stub packages that call made.")

(defun lenient-package-p (package)
  "True when PACKAGE is a temporary one a reader operation in progress owns:
a stub CALL-WITH-LENIENT-PACKAGES made for a package the image lacks, or one
of *MANAGED-LENIENT-PACKAGES*.  Any other package is a real one of this image,
which a lenient read must not intern into."
  (or (member package *managed-lenient-packages* :test #'eq)
      (some (lambda (cell) (member package (car cell) :test #'eq))
            *lenient-stub-cells*)))

#+sbcl
(defun %recover-source-package-error (condition)
  "Handle only absent packages and temporary packages owned by this read."
  (when *lenient-stub-cells*
    (let ((package (package-error-package condition)))
      ;; For an absent package SBCL supplies its name and the reader's
      ;; UNINTERN restart. Use the token it has already scanned, without
      ;; creating a globally visible package or replaying a reader macro.
      (when (stringp package)
        (let ((restart (find-restart 'unintern condition)))
          (when restart (invoke-restart restart))))
      ;; A preceding Eclector pass or a synthesized local nickname may
      ;; already own a stub. Keep the existing fallback on older SBCLs.
      (%handle-sbcl-reader-package-error condition (first *lenient-stub-cells*)))))

(defmacro with-source-package-recovery (&body body)
  "Let SBCL finish reading qualified tokens inside CALL-WITH-LENIENT-PACKAGES.
Wrap the actual CL read, inside the HANDLER-CASE that records a partial parse.
Otherwise that handler unwinds the package restarts before the outer handler
can use them. Errors for real packages still reach the caller."
  #+sbcl
  `(handler-bind ((sb-int:simple-reader-package-error #'%recover-source-package-error))
     ,@body)
  #-sbcl
  `(progn ,@body))

(defun call-with-lenient-packages (thunk)
  "Call THUNK with handler-bind that intercepts unknown-package conditions.

When the reader (Eclector or SBCL's CL reader) encounters a package-qualified
symbol whose package does not exist, this function creates an ephemeral stub
package so the read can proceed. After THUNK returns (or signals an error),
all stub packages are cleaned up via UNWIND-PROTECT.

Handles four condition types:
  1. ECLECTOR.READER:PACKAGE-DOES-NOT-EXIST -- invokes USE-PACKAGE restart
  2. ECLECTOR.READER:SYMBOL-DOES-NOT-EXIST -- interns+exports via USE-VALUE
  3. ECLECTOR.READER:SYMBOL-IS-NOT-EXTERNAL -- invokes USE-ANYWAY restart
  4. SB-INT:SIMPLE-READER-PACKAGE-ERROR (SBCL) -- creates stub, retries

While THUNK runs, LENIENT-PACKAGE-P is true of the stubs it made.

Arguments:
  THUNK -- A function of zero arguments to call under lenient resolution.

Returns:
  The values returned by THUNK.

Examples:
  (call-with-lenient-packages
    (lambda ()
      (eclector.reader:read-from-string \"(unknown-pkg:sym)\")))
  => (UNKNOWN-PKG::SYM)"
  (let* ((stubs-cell (list nil))
         (*lenient-stub-cells* (cons stubs-cell *lenient-stub-cells*)))
    (unwind-protect
         (handler-bind
             ((package-does-not-exist
                (lambda (c)
                  (%handle-eclector-package-missing c stubs-cell)))
              (symbol-does-not-exist
                (lambda (c)
                  (%handle-eclector-symbol-missing c stubs-cell)))
              (symbol-is-not-external
                (lambda (c)
                  (%handle-eclector-symbol-not-external c stubs-cell)))
              #+sbcl
              (sb-int:simple-reader-package-error
                (lambda (c)
                 (%handle-sbcl-reader-package-error c stubs-cell))))
           (funcall thunk))
      (%cleanup-stub-packages (car stubs-cell)))))

(defun call-with-managed-packages (packages thunk)
  "Call THUNK with PACKAGES added to the managed temporary package set.
These packages are treated like writable stubs by call-with-lenient-packages,
but their lifecycle is owned by the caller."
  (let ((*managed-lenient-packages*
          (append packages *managed-lenient-packages*)))
    (call-with-lenient-packages thunk)))
