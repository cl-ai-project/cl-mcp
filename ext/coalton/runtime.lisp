(defpackage #:cl-mcp/ext/coalton/runtime
  (:use #:cl)
  (:import-from #:cl-mcp/ext/coalton/paths #:regular-file-p)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/fs-read #:fs-read-file #:*fs-read-max-bytes*)
  (:import-from #:cl-mcp/src/source-snapshot #:read-source-snapshot)
  (:import-from #:cl-mcp/src/utils/paths #:native-path-namestring)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht #:json-bool)
  (:import-from #:cl-mcp/worker #:register-worker-handler)
  (:export #:registered-metadata))

(in-package #:cl-mcp/ext/coalton/runtime)

(defun %project-path (path root)
  (let ((physical (and path (ignore-errors (truename path)))))
    (when (and physical (uiop:subpathp physical root) (regular-file-p physical))
      physical)))

(defun %source-paths (root profile)
  (let ((ct-file (find-symbol "CT-FILE" "ASDF"))
        (paths nil)
        (complete t))
    (labels ((visit (component)
               (cond
                 ((and ct-file (find-class ct-file nil) (typep component ct-file))
                  (let ((file (%project-path (asdf:component-pathname component) root)))
                    (when (and file (string-equal (pathname-type file) "ct"))
                      (pushnew file paths :test #'equal))))
                 ((typep component 'asdf:module)
                  (mapc #'visit (asdf:component-children component))))))
      (loop for name across (gethash "systems" profile #())
            for system = (asdf:registered-system name)
            do (if (and system (%project-path (asdf:system-source-file system) root))
                   (visit system)
                   (setf complete nil))))
    (loop for name across (gethash "additional_sources" profile #())
          for file = (%project-path (uiop:parse-native-namestring name) root)
          when file do (pushnew file paths :test #'equal))
    (values paths complete)))

(defun %type-metadata (paths)
  ;; The compiler API is used only after the user's explicit load has provided it.
  (let* ((entry (find-package "COALTON-IMPL/ENTRY"))
         (global (and entry (find-symbol "*GLOBAL-ENVIRONMENT*" entry)))
         (types (make-hash-table :test #'equal)))
    (when (and global (boundp global))
      (let* ((env (symbol-value global))
             (name-env (uiop:symbol-call :coalton-impl/typechecker/environment
                                         :environment-name-environment env)))
        (uiop:symbol-call
         :coalton-impl/algorithm :immutable-map-foreach
         (lambda (name entry)
           (let* ((location (uiop:symbol-call :coalton-impl/source :location entry))
                  (source (and location (uiop:symbol-call :coalton-impl/source
                                                         :location-source location)))
                  (path (and source (uiop:symbol-call :coalton-impl/source
                                                     :source-file-path source)))
                  (path (and path (ignore-errors (truename path)))))
             (when (and path (member path paths :test #'equal) (symbol-package name))
               (let ((type (uiop:symbol-call :coalton-impl/typechecker/environment
                                             :lookup-value-type env name :no-error t)))
                 (when type
                   (push (make-ht "name" (symbol-name name)
                                  "package" (package-name (symbol-package name))
                                  "display" (princ-to-string type)
                                  "offset" (ignore-errors
                                             (car (uiop:symbol-call :coalton-impl/source
                                                                    :location-span location))))
                         (gethash path types)))))))
         name-env)))
    types))

(defun registered-metadata (profile)
  "Return name, type, and path observations for authorized registered sources."
  (let ((root (and *project-root* (uiop:ensure-directory-pathname (truename *project-root*)))))
    (when root
      (multiple-value-bind (paths complete) (%source-paths root profile)
        (let ((types (ignore-errors (%type-metadata paths))))
          (make-ht "complete" (json-bool complete)
                   "worker_id" (uiop:getenv "MCP_WORKER_ID")
                   "sources"
                   (map 'vector
                        (lambda (path)
                          (let* ((bytes (ignore-errors
                                          (nth-value 2 (fs-read-file path :limit 1))))
                                 (snapshot (and bytes (<= bytes *fs-read-max-bytes*)
                                                (read-source-snapshot path)))
                                 (text (getf snapshot :text))
                                 (entries (and types (gethash path types))))
                            (dolist (entry entries)
                              (let ((offset (gethash "offset" entry)))
                                (when (and text (integerp offset) (<= 0 offset (length text)))
                                  (setf (gethash "load_line" entry)
                                        (1+ (count #\Newline text :end offset))))))
                            (make-ht "path" (native-path-namestring path)
                                     "observed_digest" (getf snapshot :digest)
                                     "types" (coerce entries 'vector))))
                        paths)))))))

(register-worker-handler "worker/coalton-metadata" #'registered-metadata)
