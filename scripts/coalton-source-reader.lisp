(in-package #:cl-user)

(defun coalton-reader-system-searchers (project)
  "Limit source analysis to installed ASDF definitions outside PROJECT."
  (let* ((server (asdf:registered-system "cl-mcp"))
         (server-asd (and server (probe-file (asdf:system-source-file server)))))
    (labels ((installed-dist-system (name)
               (let ((system (uiop:symbol-call :ql-dist :find-system name)))
                 (when (and system (uiop:symbol-call :ql-dist :installedp system))
                   (let ((path (uiop:symbol-call :ql-dist :installed-asdf-system-file system)))
                     (when (and path (equal (pathname-name path) name)) path)))))
             (allowed (found name)
               (let* ((path (typecase found
                              (asdf:system (asdf:system-source-file found))
                              ((or pathname string) found)))
                      (real (and path (probe-file path))))
                 (or (null path)
                     (and real
                          (or (null project) (not (uiop:subpathp real project))
                              (and (equal (asdf:primary-system-name name) "cl-mcp")
                                   (equal real server-asd)))))))
             (guard (searcher)
               (lambda (name)
                 (let ((found (funcall searcher name)))
                   (when (allowed found name) found)))))
      (loop for searcher in asdf:*system-definition-search-functions*
            for name = (and (symbolp searcher) (symbol-name searcher))
            unless (equal name "ROSWELL-INSTALLABLE-SEARCHER")
              collect (guard (if (equal name "SYSTEM-DEFINITION-SEARCHER")
                                 #'installed-dist-system searcher))))))

(defun coalton-source-request ()
  "Read one source snapshot and write an analysis response."
  (let ((response-stream *standard-output*))
    (let ((*standard-output* *error-output*)
          (*trace-output* *error-output*))
      (asdf:load-system "cl-mcp/src/utils/sanitize")
      (let* ((request (uiop:symbol-call :cl-mcp/src/utils/sanitize :decode-json-text
                                       (read-line)))
             (source (gethash "text" request))
             (path (gethash "path" request))
             (root (gethash "project_root" request))
             (asdf:*system-definition-search-functions*
               (coalton-reader-system-searchers
                (and (stringp root)
                     (uiop:ensure-directory-pathname
                      (truename (uiop:parse-native-namestring root))))))
             (response
               (handler-case
                   (progn
                     (asdf:load-system "coalton/library")
                     (asdf:load-system "cl-mcp/ext/coalton/reader")
                     (uiop:symbol-call :cl-mcp/ext/coalton/reader :analyze-source
                                       source :path path))
                 (error (condition)
                   (let ((response (make-hash-table :test #'equal)))
                     (setf (gethash "status" response) "unsupported"
                           (gethash "message" response)
                           (uiop:symbol-call :cl-mcp/src/utils/sanitize
                                             :sanitize-error-message condition))
                     response)))))
        (setf (gethash "snapshot_id" response) (gethash "snapshot_id" request))
        (write-line (uiop:symbol-call :cl-mcp/src/utils/sanitize :encode-json-text response)
                    response-stream)))))

(coalton-source-request)
