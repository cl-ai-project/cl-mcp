;;;; src/utils/fasls.lisp
;;;;
;;;; Where a system's cached fasls live, and which of them cannot be trusted.
;;;; Shared by load-system's clear_fasls and run-tests' reload, which depend on
;;;; nothing of each other.

(defpackage #:cl-mcp/src/utils/fasls
  (:use #:cl)
  (:shadowing-import-from #:cl-mcp/src/utils/file-discovery
                          #:collect-target-files)
  (:import-from #:cl-mcp/src/project-root
                #:*project-root*)
  (:import-from #:cl-mcp/src/utils/project-files
                #:project-file-predicate
                #:project-ignored-predicate
                #:vendored-project-path-p)
  (:export #:delete-project-fasls
           #:fasl-source-directory
           #:delete-same-second-fasls
           #:prepare-local-dependencies
           #:registered-source-fasl-pairs
           #:registered-source-owners
           #:registered-project-source-p
           #:registered-system-files
           #:registered-fasl-sources))

(in-package #:cl-mcp/src/utils/fasls)

(defun fasl-source-directory (system-name)
  "Return the directory of SYSTEM-NAME's FASLs and the system that owns it.
An inferred child may have no source directory or inherit its primary's
directory, depending on ASDF. Both cases describe the same cache."
  (let* ((primary (asdf:primary-system-name system-name))
         (system (ignore-errors (asdf:find-system system-name nil)))
         (dir (and system (asdf:system-source-directory system)))
         (parent (and (string/= system-name primary)
                      (or (null dir) (typep system 'asdf:package-inferred-system))
                      (or (asdf:registered-system primary)
                          (ignore-errors (asdf:find-system primary nil)))))
         (parent-dir (and parent (asdf:system-source-directory parent))))
    (cond ((and parent-dir (or (null dir) (equal dir parent-dir)))
           (values parent-dir primary))
          (dir (values dir system-name))
          (t (values nil nil)))))

(defun %project-systems (system-name)
  "Return the registered systems of SYSTEM-NAME's project: its primary system and
every system named after it, PRIMARY/..., the package-inferred subsystems among
them.  Only systems already registered: one never loaded has no fasl to doubt."
  (let ((primary (asdf:primary-system-name system-name)))
    (loop for name in (asdf:registered-systems)
          for system = (and (string= primary (asdf:primary-system-name name))
                            (asdf:registered-system name))
          when system collect system)))

(defun %source-file-components (component)
  "Return the CL source file components in COMPONENT's tree."
  (cond ((typep component 'asdf:cl-source-file) (list component))
        ((typep component 'asdf:parent-component)
         (loop for child in (asdf:component-children component)
               append (%source-file-components child)))))

(defun registered-project-source-p (source system-name)
  "Return true when SOURCE is a component of SYSTEM-NAME's registered project."
  (some (lambda (system)
          (find source (%source-file-components system)
                :key #'asdf:component-pathname :test #'uiop:pathname-equal))
        (%project-systems system-name)))

(defun registered-source-owners (system-name)
  "Map registered CL sources to :PROJECT or :DEPENDENCY for SYSTEM-NAME.
The requested primary and its subsystems take precedence for shared sources."
  (let ((owners (make-hash-table :test #'equal))
        (primary (asdf:primary-system-name system-name)))
    (dolist (name (asdf:registered-systems) owners)
      (let ((system (asdf:registered-system name))
            (project-p (equal primary (asdf:primary-system-name name))))
        (dolist (file (%source-file-components system))
          (let ((path (namestring (asdf:component-pathname file))))
            (when (or project-p (null (gethash path owners)))
              (setf (gethash path owners) (if project-p :project :dependency)))))))))

(defun %compiled-fasl (component)
  "Return the fasl ASDF compiles COMPONENT, a source file, into, or NIL."
  (find "fasl" (ignore-errors (asdf:output-files 'asdf:compile-op component))
        :key #'pathname-type :test #'equal))

(defun registered-source-fasl-pairs (system-name)
  "Return (SOURCE . FASL) for each source file component of SYSTEM-NAME's
project's registered systems (%PROJECT-SYSTEMS), which name a source of any
extension -- (:file \"main\" :type \"cl\") -- with the fasl the output
translations give it.  No directory is walked, so it is cheap; after a load
every subsystem the load reached is registered."
  (let ((pairs '()))
    (dolist (system (%project-systems system-name) pairs)
      (dolist (file (%source-file-components system))
        (let ((source (asdf:component-pathname file))
              (fasl (%compiled-fasl file)))
          (when (and source fasl)
            (push (cons source fasl) pairs)))))))

(defun registered-system-files (system-name)
  "Return the .asd files that define SYSTEM-NAME's project's registered systems
(%PROJECT-SYSTEMS), each once.  A warning signalled while one of them loads, such
as ASDF's about a system named against its conventions, is the project's."
  (remove-duplicates
   (remove nil (mapcar (lambda (system) (ignore-errors (asdf:system-source-file system)))
                       (%project-systems system-name)))
   :test #'equal :key #'namestring))

(defun registered-fasl-sources ()
  "Return an EQUAL table from the namestring of the FASL each source file
component of every registered system compiles to, to that source.  It tells
which file a FASL being loaded was compiled from, which the output translations
cannot be asked in reverse."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (name (asdf:registered-systems) table)
      (let ((system (ignore-errors (asdf:registered-system name))))
        (when system
          (dolist (file (%source-file-components system))
            (let ((source (asdf:component-pathname file))
                  (fasl (%compiled-fasl file)))
              (when (and source fasl)
                (setf (gethash (namestring fasl) table) source)))))))))

(defun %project-vendored-root (system-name)
  "Return the directory under which .qlot marks vendoring for the ASDF primary."
  (let ((primary (or (asdf:registered-system (asdf:primary-system-name system-name))
                     (asdf:registered-system system-name))))
    (when primary
      (let ((components (asdf:component-pathname primary))
            (definition (asdf:system-source-directory primary)))
        ;; A primary can put its own components in src/ while .qlot/ sits
        ;; beside the .asd. A standalone system with components in .qlot/
        ;; can still be cleared explicitly.
        (if (and definition components (uiop:subpathp components definition)
                 (not (vendored-project-path-p components definition)))
            definition
            components)))))

(defun %project-source-fasl-pairs (system-name root)
  "Return registered SOURCE and FASL pairs eligible for project cleanup."
  (remove-if (lambda (pair) (vendored-project-path-p (car pair) root))
             (registered-source-fasl-pairs system-name)))

(defun %source-fasl-pairs (system-name &key (ignored-p (project-ignored-predicate)))
  "Return (SOURCE . FASL) for each source file of SYSTEM-NAME's project, from two
places, since neither alone sees every file: %PROJECT-SOURCE-FASL-PAIRS, and
every .lisp file under the project's source directory (FASL-SOURCE-DIRECTORY),
which reaches a package-inferred subsystem this worker has not registered or has
just cleared.  The walk leaves out what the directory's .gitignore does
(COLLECT-TARGET-FILES) and what IGNORED-P, by default the project root's
.gitignore (PROJECT-IGNORED-PREDICATE), does: a dependency vendored there is not
the project's, and walking it cost seconds on every load of a large project.
When the directory itself is left out -- the system being loaded is such a
dependency -- IGNORED-P would leave out everything, so it is not applied."
  (let* ((source-dir (fasl-source-directory system-name))
         (vendored-root (or (%project-vendored-root system-name) source-dir))
         (pairs (%project-source-fasl-pairs system-name vendored-root))
         (owners (and source-dir (registered-source-owners system-name)))
         (filter-p (and source-dir (not (funcall ignored-p source-dir)))))
    (when source-dir
      (dolist (source (ignore-errors (collect-target-files source-dir)))
        (when (and (equal "lisp" (pathname-type source))
                   (not (eq :dependency (gethash (namestring source) owners)))
                   ;; The .asd directory can also contain unregistered
                   ;; siblings of a standalone vendored system.
                   (not (or (vendored-project-path-p source source-dir)
                            (vendored-project-path-p source vendored-root)))
                   (not (and filter-p (funcall ignored-p source))))
          (let ((fasl (ignore-errors
                       (asdf:apply-output-translations (compile-file-pathname source)))))
            (when fasl
              (push (cons source fasl) pairs))))))
    (remove-duplicates pairs :key (lambda (pair) (namestring (cdr pair))) :test #'string=)))

(defun %forget-file-stamp (file)
  "Tell an ASDF session in progress that FILE no longer exists.  A session caches
the stamps of the files it has looked at, so one taken before FILE was deleted
would have ASDF load FILE rather than compile its source again -- which a load
run inside another ASDF operation, such as a test-op, does.  Outside a session
this does nothing."
  (let ((register (uiop:find-symbol* '#:register-file-stamp '#:asdf/session nil)))
    (when (and register (fboundp register))
      (ignore-errors (funcall register file nil)))))

(defun delete-project-fasls (system-name)
  "Delete the ASDF outputs of project components and return the count and owning system.
Resolve the load's component graph before collecting outputs. This registers
package-inferred subsystems in a fresh image. Keep the outputs of sources in
.qlot directories under the primary project's root."
  (multiple-value-bind (directory owner) (fasl-source-directory system-name)
    (let ((system (and directory (asdf:find-system system-name nil))))
      (when system
        (asdf:required-components system))
      (let ((root (%project-vendored-root system-name)))
        (values (loop for (nil . fasl) in (%project-source-fasl-pairs system-name root)
                      when (ignore-errors (delete-file fasl) t)
                        count t and do (%forget-file-stamp fasl))
                owner)))))

(defun delete-same-second-fasls (system-name)
  "Delete the fasl of each source file of SYSTEM-NAME's project (%SOURCE-FASL-PAIRS)
whose source was written in the same second as the fasl, or later.  Return the
number deleted of the first kind, written in the same second.  Call it before
clearing the project's systems from ASDF: the registered components are half of
what it reads.

ASDF judges a fasl current when its FILE-WRITE-DATE is not older than its
source's, and those dates are whole seconds: an edit landing in the second the
fasl was written leaves the two equal, so ASDF keeps the fasl and loads the code
from before the edit.  Such a fasl cannot be told from a current one, so it is
deleted and ASDF compiles the file again; one written a second or more after
its source is kept, so a run recompiles only what may be stale, unlike
clear_fasls, which drops them all.  A source written later than its fasl is
one ASDF recompiles by itself -- unless an ASDF session in progress still has
the source's older date -- so its fasl goes too, but is not counted: the count
is of the fasls ASDF would have kept."
  (let ((deleted 0))
    (loop for (source . fasl) in (%source-fasl-pairs system-name)
          for fasl-date = (ignore-errors (file-write-date fasl))
          for source-date = (ignore-errors (file-write-date source))
          when (and fasl-date source-date (>= source-date fasl-date)
                    (ignore-errors (delete-file fasl) t))
            do (%forget-file-stamp fasl)
               (when (= source-date fasl-date)
                 (incf deleted)))
    deleted))

(defvar *dependency-fingerprints* (make-hash-table :weakness :key :synchronized t)
  "Source and FASL digests for ambiguous builds, keyed by the live ASDF component.")

(defun %file-digest (file)
  "Return a content fingerprint or NIL when the SBCL contrib is unavailable."
  (ignore-errors
    (unless (find-package :sb-md5) (require :sb-md5))
    (uiop:symbol-call :sb-md5 :md5sum-file file)))

(defun %remember-dependency (file fasl source-date digest)
  "Keep the input and output fingerprints only if their write dates coincide."
  (when (eql source-date (ignore-errors (file-write-date fasl)))
    (let ((output (%file-digest fasl)))
      (when output
        (setf (gethash file *dependency-fingerprints*) (cons digest output))))))

(defun %prepare-dependency (file)
  "Remove a suspect FASL. Return a thunk to remember an ambiguous rebuild."
  (let* ((source (asdf:component-pathname file))
         (fasl (%compiled-fasl file))
         (source-date (ignore-errors (file-write-date source)))
         (fasl-date (and fasl (ignore-errors (file-write-date fasl)))))
    (when (and fasl source-date (or (not fasl-date) (>= source-date fasl-date)))
      ;; Compare bytes only for ties. Read the input before compiling so an
      ;; edit after the compile cannot be mistaken for the compiled source.
      (let* ((tie (eql source-date fasl-date))
             (digest (when (or tie (>= source-date (get-universal-time)))
                       (%file-digest source)))
             (known (gethash file *dependency-fingerprints*)))
        (unless (and tie digest known (equalp digest (car known))
                     (equalp (%file-digest fasl) (cdr known)))
          (remhash file *dependency-fingerprints*)
          (when fasl-date
            (delete-file fasl)
            (%forget-file-stamp fasl))
          (values (when digest
                    (lambda () (%remember-dependency file fasl source-date digest)))
                  (not (null fasl-date))))))))

(defun prepare-local-dependencies (system-name &optional (components nil supplied-p) previsited)
  "Invalidate suspect outputs of local dependencies of the test system.
Return callbacks to run after a successful load and whether an existing output
was deleted. Keep a dependency's output if it is strictly newer than the source
or if both files match a known equal-date build. Only check ASDF components
required by this load and owned by systems inside the project. When supplied,
COMPONENTS includes even files that ASDF considers current. PREVISITED lists
other files visited before planning. If one is eligible for checking, ask ASDF
for the exact closure so an unrelated file is never invalidated."
  (let* ((system (asdf:find-system system-name))
         (directory (fasl-source-directory system-name))
         (root (if (and directory *project-root* (uiop:subpathp directory *project-root*))
                   *project-root*
                   directory))
         (local-p (and root (project-file-predicate root)))
         (primary (asdf:primary-system-name system-name))
         (after-load nil)
         (invalidated nil))
    (when local-p
      (flet ((local-dependency-p (file)
               (and (typep file 'asdf:cl-source-file)
                    (let ((owner (asdf:component-system file)))
                      (and (string/= primary (asdf:primary-system-name owner))
                           (funcall local-p (asdf:system-source-file owner))
                           (funcall local-p (asdf:component-pathname file)))))))
        (dolist (file (if (and supplied-p (notany #'local-dependency-p previsited))
                          components
                          (asdf:required-components system :other-systems t)))
          (when (local-dependency-p file)
            (multiple-value-bind (remember deleted) (%prepare-dependency file)
              (when deleted (setf invalidated t))
              (when remember (push remember after-load)))))))
    (values after-load invalidated)))
