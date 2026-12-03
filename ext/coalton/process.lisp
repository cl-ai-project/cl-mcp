(defpackage #:cl-mcp/ext/coalton/process
  (:use #:cl)
  (:import-from #:cl-mcp/src/inline-cancel #:call-cancellable)
  (:import-from #:cl-mcp/src/state #:*current-session-id* #:*transport-session-id*)
  (:import-from #:cl-mcp/src/worker-client #:%find-ros-path)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:import-from #:cl-mcp/src/source-snapshot #:digest-string-octets)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/utils/sanitize #:encode-json-text #:decode-json-text)
  (:import-from #:cl-mcp/src/utils/paths #:native-path-namestring)
  (:export #:analyze-snapshot #:*source-deadline* #:deadline-after))

(in-package #:cl-mcp/ext/coalton/process)

(defvar *source-deadline* nil
  "Absolute INTERNAL-REAL-TIME deadline shared across an optional source request.")

(defun deadline-after (seconds)
  "Return a monotonic deadline SECONDS from now."
  (+ (get-internal-real-time) (ceiling (* seconds internal-time-units-per-second))))

(defun %quicklisp-setup ()
  (let* ((package (find-package "QUICKLISP"))
         (home (and package (find-symbol "*QUICKLISP-HOME*" package))))
    (when (and home (boundp home) (symbol-value home))
      (probe-file (merge-pathnames "setup.lisp" (symbol-value home))))))

(defun %reader-arguments ()
  (let* ((setup (%quicklisp-setup))
         (asd (asdf:system-source-file "cl-mcp"))
         (script (asdf:system-relative-pathname "cl-mcp" "scripts/coalton-source-reader.lisp"))
         (register (format nil "(progn (asdf:initialize-source-registry
                                  '(:source-registry (:directory ~S) :inherit-configuration))
                                (asdf:load-asd ~S))"
                           (namestring (uiop:pathname-directory-pathname asd))
                           (namestring asd))))
    (if (member :ros.init *features*)
        (list "run" "-e" "(require :asdf)"
              "-e" (format nil "(progn ~A (load ~S))" register (namestring script)))
        (append (list "--noinform" "--no-userinit" "--no-sysinit" "--non-interactive"
                      "--eval" "(require :asdf)")
                (when setup (list "--load" (native-path-namestring setup)))
                (list "--eval" register "--load" (native-path-namestring script))))))

(defun %analysis-error (message)
  (make-ht "status" "unsupported" "message" message))

(defun %write-request (path text source snapshot-id)
  (with-open-file (stream path :direction :output :external-format :utf-8)
    (write-line (encode-json-text (make-ht "text" text "path" source "snapshot_id" snapshot-id
                                      "project_root" (and *project-root*
                                                          (native-path-namestring *project-root*)))) stream)))

(defun %read-response (path snapshot-id)
  ;; The child emits one bounded response containing source spans and diagnostics.
  (with-open-file (stream path :external-format :utf-8)
    (when (> (file-length stream) (* 8 1024 1024))
      (return-from %read-response (%analysis-error "Coalton analysis response is too large.")))
    (let ((result (decode-json-text (read-line stream) :preserve-json-types t)))
      (if (and (hash-table-p result)
               (equal snapshot-id (gethash "snapshot_id" result))
               (member (gethash "status" result) '("ok" "invalid" "unsupported")
                       :test #'equal))
          result
          (%analysis-error "Coalton analysis returned an invalid response.")))))

(defun %run-reader (input output deadline snapshot-id)
  (let ((process nil))
    (unwind-protect
         (progn
           (setf process
                 (sb-ext:run-program (if (member :ros.init *features*)
                                         (%find-ros-path)
                                         sb-ext:*runtime-pathname*)
                                     (%reader-arguments) :search t
                                     :input input :output output :error nil
                                     :wait nil :external-format :utf-8
                                     :directory (asdf:system-source-directory "cl-mcp")))
           (loop while (sb-ext:process-alive-p process)
                 do (when (>= (get-internal-real-time) deadline)
                      (return-from %run-reader
                        (%analysis-error "Coalton source analysis timed out.")))
                    (sb-sys:with-interrupts (sleep 0.02)))
           (if (eql (sb-ext:process-exit-code process) 0)
               (%read-response output snapshot-id)
               (%analysis-error "Could not start the isolated Coalton source reader.")))
      (when process
        (when (sb-ext:process-alive-p process)
          (ignore-errors (sb-ext:process-kill process 9)))
        (ignore-errors (sb-ext:process-wait process))
        (sb-ext:process-close process)))))

(defun analyze-snapshot (snapshot id)
  "Analyze only the authorized SNAPSHOT in a disposable process."
  (let* ((deadline (or *source-deadline* (deadline-after 30)))
         (snapshot-id (or (digest-string-octets (getf snapshot :text))
                          (symbol-name (gensym "SOURCE-"))))
         (dir (make-pathname
               :directory
               (pathname-directory
                (uiop:ensure-directory-pathname
                 (sb-posix:mkdtemp
                  (native-path-namestring
                   (merge-pathnames #P"cl-mcp-coalton-XXXXXX" (uiop:temporary-directory))))))))
         (input (merge-pathnames #P"request" dir))
         (output (merge-pathnames #P"response" dir)))
    (unwind-protect
         (call-cancellable (or *transport-session-id* *current-session-id*) id
                           (lambda ()
                             (%write-request input (getf snapshot :text)
                                             (getf snapshot :abs-path) snapshot-id)
                             (%run-reader input output deadline snapshot-id)))
      (ignore-errors (delete-file input))
      (ignore-errors (delete-file output))
      (ignore-errors (sb-posix:rmdir (native-path-namestring dir))))))
