;;;; src/utils/project-files.lisp

(defpackage #:cl-mcp/src/utils/project-files
  (:use #:cl)
  (:import-from #:cl-mcp/src/project-root
                #:*project-root*)
  (:import-from #:cl-mcp/src/utils/paths
                #:path-inside-p #:native-path-namestring)
  (:shadowing-import-from #:cl-mcp/src/utils/file-discovery
                          #:root-ignore-patterns
                          #:path-ignored-p)
  (:export #:registered-system-source
           #:add-system-source
           #:project-file-predicate
           #:project-ignored-predicate
           #:vendored-project-path-p))

(in-package #:cl-mcp/src/utils/project-files)

(defun %absolute-path (designator)
  "Return DESIGNATOR, a pathname or namestring, as an absolute pathname, or NIL."
  (let ((path (and designator (ignore-errors (pathname designator)))))
    (and path (uiop:absolute-pathname-p path) path)))

(defun registered-system-source (system-name)
  "Snapshot the loaded target's definition while still holding the ASDF load lock.
Do not start a new search or load another .asd just to report a path."
  (let* ((system (asdf:registered-system system-name))
         (file (and system (asdf:system-source-file system)))
         ;; Before ASDF 3.3.2 only the primary had a source file.
         (parent (and (null file) (typep system 'asdf:package-inferred-system)
                      (asdf:registered-system (asdf:primary-system-name system-name))))
         (source (or file (and parent (asdf:system-source-file parent)))))
    (when source (ignore-errors (truename source)))))

(defun add-system-source (result file root)
  "Record the resolved ASDF definition FILE and its relation to ROOT in RESULT.
Compare physical paths, independently of ignore rules and vendoring."
  (let ((directory (and root (ignore-errors (truename root)))))
    (when file
      (setf (gethash "resolved_asd" result) (native-path-namestring file)))
    (setf (gethash "asd_location" result)
          (cond ((null file) "unknown")
                ((null root) "no-root")
                ((null directory) "unknown")
                ((path-inside-p file directory) "project")
                (t "external"))))
  result)

(defun vendored-project-path-p (path root)
  "Return true when PATH is in a .qlot directory below ROOT.
ROOT is an absolute directory pathname, or NIL when there is no root."
  (let ((relative (and root (uiop:subpathp path root))))
    (and relative
         (member ".qlot" (pathname-directory relative) :test #'equal)
         t)))

(defun project-ignored-predicate (&optional (root *project-root*))
  "Return a function of a pathname that is true when the file is under ROOT but
left out by ROOT's .gitignore or .git/ -- the rules the source scan collects
files by (COLLECT-TARGET-FILES), so the two agree.  A dependency qlot vendors
under the root is such a file.  With no ROOT nothing is left out.

The .gitignore is read once, here, so a caller testing many files makes one
predicate and keeps it."
  (if (null root)
      (constantly nil)
      (let* ((root-dir (uiop:ensure-directory-pathname root))
             (patterns (ignore-errors (root-ignore-patterns root-dir))))
        (lambda (pathname)
          (let ((path (%absolute-path pathname)))
            (and path
                 (path-inside-p path root-dir)
                 (path-ignored-p path root-dir patterns)
                 t))))))

(defun project-file-predicate (&optional (root *project-root*))
  "Return a function of a pathname that is true when the file is the project's
own: under ROOT and not left out by its .gitignore (PROJECT-IGNORED-PREDICATE).
With no ROOT every file is the project's."
  (if (null root)
      (lambda (pathname) (and pathname t))
      (let ((root-dir (uiop:ensure-directory-pathname root))
            (ignored-p (project-ignored-predicate root)))
        (lambda (pathname)
          (let ((path (%absolute-path pathname)))
            (and path
                 (path-inside-p path root-dir)
                 (not (vendored-project-path-p path root-dir))
                 (not (funcall ignored-p path))))))))
