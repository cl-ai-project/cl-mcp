(defpackage #:cl-mcp/ext/coalton/profile
  (:use #:cl)
  (:import-from #:cl-mcp/ext/coalton/paths #:regular-file-p)
  (:import-from #:yason)
  (:import-from #:bordeaux-threads #:make-lock #:with-lock-held)
  (:import-from #:cl-mcp/src/fs-read #:fs-read-file #:fs-resolve-read-path)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/proxy #:*use-worker-pool* #:*current-session-id*)
  (:import-from #:cl-mcp/src/pool #:find-session-worker)
  (:import-from #:cl-mcp/src/worker-client #:worker-id)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:import-from #:cl-mcp/src/utils/sanitize #:decode-json-text #:sanitize-error-message)
  (:import-from #:cl-mcp/src/utils/paths #:native-path-namestring)
  (:export #:read-profile #:profile-problem #:profile-root
           #:profile-request #:publish-metadata #:metadata-for
           #:source-target #:project-sources))

(in-package #:cl-mcp/ext/coalton/profile)

(defstruct profile
  "The explicit Coalton settings of one canonical project root."
  root systems sources problem)

(defstruct publication root worker request data)

(defvar *publications* (make-hash-table :test #'eq :weakness :key))
(defvar *publications-lock* (make-lock "Coalton load publications"))

(defun %string-array (settings key)
  (let ((value (gethash key settings #())))
    (unless (and (vectorp value) (not (stringp value))
                 (every (lambda (entry) (and (stringp entry) (plusp (length entry)))) value))
      (error "~A must be an array of nonempty strings." key))
    value))

(defun %relative-source (name)
  (let ((pn (uiop:parse-native-namestring name)))
    (unless (and (not (uiop:absolute-pathname-p pn))
                 (not (wild-pathname-p pn))
                 (notany (lambda (part)
                           (or (member part '(:up :back :wild :wild-inferiors))
                               (equal part "..")))
                         (pathname-directory pn))
                 (member (pathname-type pn) '("ct" "lisp") :test #'string-equal))
      (error "Each additional_sources entry must be a relative .ct or .lisp path."))
    pn))

(defun %load-profile (file root)
  (multiple-value-bind (text truncated bytes remaining) (fs-read-file file :limit 65536)
    (declare (ignore bytes))
    (when (or truncated remaining) (error "The Coalton project profile exceeds 65536 characters."))
    (let ((data (decode-json-text text :preserve-json-types t)))
      (unless (and (hash-table-p data) (eql (gethash "version" data) 1)
                   (loop for key being the hash-keys of data
                         always (member key '("version" "systems" "additional_sources")
                                        :test #'equal)))
        (error "Expected a version 1 Coalton project profile."))
      (make-profile :root root
                    :systems (%string-array data "systems")
                    :sources (map 'list #'%relative-source
                                  (%string-array data "additional_sources"))))))

(defun read-profile ()
  "Read the current project's profile when it exists."
  (let ((root (and *project-root*
                   (ignore-errors (uiop:ensure-directory-pathname (truename *project-root*))))))
    (when root
      (let ((file (merge-pathnames #P".cl-mcp/coalton.json" root)))
        (handler-case
            (when (probe-file file)
              (cond
                ((not (uiop:subpathp (truename file) root))
                 (make-profile :root root :problem "The profile is outside the project root."))
                ((not (regular-file-p file))
                 (make-profile :root root :problem "The Coalton profile must be an ordinary file."))
                (t (%load-profile file root))))
          (error (condition)
            (make-profile :root root :problem (sanitize-error-message condition))))))))

(defun %in-project (path root)
  (let ((resolved (and path (ignore-errors (truename (fs-resolve-read-path path))))))
    (when (and resolved (uiop:subpathp resolved root) (regular-file-p resolved))
      resolved)))

(defun %additional-sources (profile)
  (let ((root (profile-root profile)))
    (loop for relative in (profile-sources profile)
          for file = (%in-project (merge-pathnames relative root) root)
          when (and file (member (pathname-type file) '("ct" "lisp") :test #'string-equal))
            collect file)))

(defun profile-request (profile)
  "Return the source selection for the internal explicit-load request."
  (make-ht "systems" (profile-systems profile)
           "additional_sources" (map 'vector #'native-path-namestring
                                     (%additional-sources profile))))

(defun %worker-generation ()
  (if *use-worker-pool*
      (let ((worker (find-session-worker *current-session-id*)))
        (when worker (worker-id worker)))
      :inline))

(defun publish-metadata (state profile request data)
  "Keep DATA associated with the REPL and project that produced it."
  (let ((generation (%worker-generation)))
    (with-lock-held (*publications-lock*)
      (let ((entries (or (gethash state *publications*)
                         (setf (gethash state *publications*)
                               (make-hash-table :test #'equal)))))
        (if (and generation (hash-table-p data)
                 (or (eq generation :inline)
                     (equal (princ-to-string generation) (gethash "worker_id" data))))
            (setf (gethash *current-session-id* entries)
                  (make-publication :root (profile-root profile) :worker generation
                                    :request request :data data))
            (remhash *current-session-id* entries))))))

(defun %same-source-selection-p (left right)
  (every (lambda (key)
           (let ((a (gethash key left))
                 (b (gethash key right)))
             (and (= (length a) (length b)) (every #'string= a b))))
         '("systems" "additional_sources")))

(defun %published-data (state profile)
  (let ((generation (%worker-generation))
        (request (profile-request profile)))
    (with-lock-held (*publications-lock*)
      (let* ((entries (gethash state *publications*))
             (record (and entries (gethash *current-session-id* entries))))
        (when (and generation record
                   (equal generation (publication-worker record))
                   (equal (profile-root profile) (publication-root record))
                   (%same-source-selection-p request (publication-request record)))
          (publication-data record))))))

(defun metadata-for (state profile path)
  "Return the publication entry for PATH in this session and worker."
  (let ((data (%published-data state profile)))
    (when data
      (find (native-path-namestring path) (gethash "sources" data)
            :key (lambda (entry) (gethash "path" entry)) :test #'equal))))

(defun source-target (state profile path)
  "Return an authorized Coalton file and any membership diagnostic."
  (when (and profile (stringp path)
             (not (string-equal "asd" (ignore-errors
                                       (pathname-type (uiop:parse-native-namestring path))))))
    (let* ((resolved (%in-project path (profile-root profile)))
           (type (and resolved (pathname-type resolved))))
      (when (and resolved (member type '("ct" "lisp") :test #'string-equal))
        (cond
          ((and (profile-problem profile) (string-equal type "ct"))
           (values nil (profile-problem profile)))
          ((profile-problem profile) nil)
          ((member resolved (%additional-sources profile) :test #'equal) resolved)
          ((not (string-equal type "ct")) nil)
          ((metadata-for state profile resolved) resolved)
          ((and (plusp (length (profile-systems profile)))
                (not (eq yason:true
                         (let ((data (%published-data state profile)))
                           (and data (gethash "complete" data))))))
           (values nil "Load the configured Coalton systems to determine which .ct files belong to them.")))))))

(defun project-sources (state profile)
  "Return the authorized Coalton paths and any incomplete-inventory explanation."
  (cond
    ((null profile) (values nil nil))
    ((profile-problem profile) (values nil (profile-problem profile)))
    (t
     (let* ((data (%published-data state profile))
            (paths (%additional-sources profile)))
       (when data
         (loop for entry across (gethash "sources" data #())
               for path = (%in-project (gethash "path" entry) (profile-root profile))
               when path do (pushnew path paths :test #'equal)))
       (values (sort paths #'string< :key #'native-path-namestring)
               (when (and (plusp (length (profile-systems profile)))
                          (not (and data (eq (gethash "complete" data) yason:true))))
                 "Some configured Coalton systems are not registered in this REPL. Use load-system."))))))
