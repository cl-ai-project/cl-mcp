(defpackage #:cl-mcp/ext/coalton/parent
  (:use #:cl)
  (:import-from #:cl-mcp/ext/coalton/profile
                #:read-profile #:profile-problem #:profile-root
                #:profile-request #:publish-metadata #:metadata-for
                #:source-target #:project-sources)
  (:import-from #:cl-mcp/ext/coalton/process #:deadline-after #:*source-deadline*)
  (:import-from #:cl-mcp/ext/coalton/source
                #:checked-snapshot #:index-snapshot #:source-index #:analysis-message)
  (:import-from #:cl-mcp/src/source-snapshot #:snapshot-range-digest)
  (:import-from #:cl-mcp/ext/coalton/edit #:coalton-edit-request-p #:edit-source)
  (:import-from #:cl-mcp/ext/coalton/navigation #:navigation-result)
  (:import-from #:cl-mcp/src/lisp-edit-form-core
                #:+edit-guard-version+ #:edit-guard-conflict-error #:edit-guard-conflict)
  (:import-from #:cl-mcp/src/fs-read #:fs-resolve-read-path)
  (:import-from #:cl-mcp/src/proxy #:*use-worker-pool*)
  (:import-from #:cl-mcp/src/system-loader #:*coalton-load-profile*)
  (:import-from #:cl-mcp/src/state
                #:protocol-version #:*transport-session-id* #:*current-session-id*)
  (:import-from #:cl-mcp/src/inline-cancel #:inline-request-cancelled #:call-cancellable)
  (:import-from #:cl-mcp/src/clgrep #:%parse-form-types)
  (:import-from #:cl-mcp/src/utils/paths #:native-path-namestring)
  (:import-from #:cl-mcp/src/utils/project-files #:project-file-predicate)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result #:rpc-error #:tool-error #:text-content #:json-bool
                #:extract-arg #:extract-array-arg #:extract-boolean-arg
                #:arg-validation-error #:validation-message)
  (:import-from #:cl-mcp/src/utils/sanitize #:sanitize-error-message)
  (:import-from #:cl-ppcre #:create-scanner #:scan #:split)
  (:export #:dispatch-tool))

(in-package #:cl-mcp/ext/coalton/parent)

(defun %response (id text &rest fields)
  (result id (apply #'make-ht "content" (text-content text) fields)))

(defun %diagnostic (state id text)
  (tool-error id text :protocol-version (protocol-version state)))

(defun %result-payload (response)
  (and (hash-table-p response) (gethash "result" response)))

(defun %lines (text)
  (split (string #\Newline) text))

(defun %source-outline (index source name-pattern content-pattern)
  (let ((name-test (and name-pattern (create-scanner name-pattern :case-insensitive-mode t)))
        (body-test (and content-pattern
                        (create-scanner content-pattern :case-insensitive-mode t)))
        (records
          (sort (append (coerce (gethash "forms" index) 'list)
                        (coerce (gethash "common_lisp_forms" index) 'list))
                #'< :key (lambda (record) (gethash "start" record)))))
    (with-output-to-string (stream)
      (dolist (form records)
        (let* ((type (gethash "type" form))
               (name (gethash "name" form))
               (from (gethash "start" form))
               (to (gethash "end" form))
               (text (or (gethash "text" form)
                         (and (integerp from) (integerp to) (<= 0 from to (length source))
                              (subseq source from to)))))
          (when text
            (if (or (and name name-test (scan name-test name))
                    (and body-test (scan body-test text)))
                (format stream "~D: ~A~%" (gethash "line" form) text)
                (format stream "~D: (~A~@[ ~A~] ...)~%" (gethash "line" form) type name))))))))

(defun %add-edit-guards (index snapshot)
  (when (getf snapshot :digest)
    (loop for form across (gethash "forms" index)
          for start = (gethash "start" form)
          for end = (gethash "end" form)
          do (setf (gethash "edit_guard" form)
                   (make-ht "version" +edit-guard-version+
                            "abs_path" (getf snapshot :abs-path)
                            "file_digest" (getf snapshot :digest)
                            "form_start" start "form_end" end
                            "form_digest" (snapshot-range-digest snapshot start end))))))

(defun %read-coalton (handler path state id args)
  (if (not (extract-boolean-arg args "collapsed" :default t))
      (funcall handler state id args)
      (let* ((snapshot (checked-snapshot path))
             (index (index-snapshot snapshot id)))
        (if (equal (gethash "status" index) "ok")
            (let* ((name (extract-arg args "name_pattern" :type :string))
                   (content (extract-arg args "content_pattern" :type :string))
                   (text (%source-outline index (getf snapshot :text) name content)))
              (%add-edit-guards index snapshot)
              (%response id text "text" text "path" (gethash "path" args)
                         "mode" "collapsed" "meta" (make-ht "language" "coalton")
                         "forms" (gethash "forms" index)))
            (%diagnostic state id (analysis-message index))))))

(defun %append-note (payload note)
  (when (and payload note)
    (let* ((old (gethash "content" payload))
           (text (and (plusp (length old)) (gethash "text" (elt old 0)))))
      (setf (gethash "content" payload)
            (text-content (format nil "~A~%~A" (or text "") note))))))

(defun %search-scope (profile path)
  (let* ((resolved (if path (truename (fs-resolve-read-path path)) (profile-root profile)))
         (directory (and resolved (uiop:directory-pathname-p resolved))))
    (when (and resolved (uiop:subpathp resolved (profile-root profile)))
      (values resolved directory))))

(defun %selected-for-search (state profile scope directory recursive)
  (multiple-value-bind (paths note) (project-sources state profile)
    (let ((accepted (project-file-predicate (profile-root profile))))
      (values (remove-if-not
               (lambda (path)
                 (and (funcall accepted path)
                      (cond
                        ((not directory) (equal path scope))
                        (recursive (uiop:subpathp path scope))
                        (t (equal (uiop:pathname-directory-pathname path) scope)))))
               paths)
              (and directory note)))))

(defun %relative-name (path profile)
  (native-path-namestring (uiop:enough-pathname path (profile-root profile))))

(defun %search-forms (path profile scanner kinds include-form remaining id)
  (let ((index (source-index path id))
        (found nil)
        (name (%relative-name path profile)))
    (unless (equal "ok" (gethash "status" index))
      (return-from %search-forms (values nil remaining (analysis-message index))))
    (let ((seconds (/ (- *source-deadline* (get-internal-real-time))
                      internal-time-units-per-second)))
      (when (plusp seconds)
        (handler-case
            (call-cancellable
             (or *transport-session-id* *current-session-id*) id
             (lambda ()
               (sb-ext:with-timeout seconds
                 (loop for form across (gethash "forms" index)
                       while (plusp remaining)
                       for type = (gethash "type" form)
                       when (or (null kinds) (find type kinds :test #'string-equal))
                         do (let ((lines
                                    (loop for line in (%lines (gethash "text" form))
                                          for row from (gethash "line" form)
                                          while (plusp remaining)
                                          when (sb-sys:with-interrupts (scan scanner line))
                                            collect (make-ht "line" row "match" line)
                                            and do (decf remaining))))
                              (when lines
                                (let ((match
                                        (make-ht "file" name
                                                 "line" (gethash "line" (first lines))
                                                 "match" (gethash "match" (first lines))
                                                 "package" (gethash "package" form)
                                                 "form-type" type
                                                 "form-name" (gethash "name" form)
                                                 "form-start-line" (gethash "line" form)
                                                 "form-end-line"
                                                 (+ (gethash "line" form)
                                                    (count #\Newline (gethash "text" form)))
                                                 "match_lines" (coerce lines 'vector))))
                                  (when include-form
                                    (setf (gethash "form" match) (gethash "text" form)))
                                  (push match found))))))))
          (sb-ext:timeout ()
            (return-from %search-forms
              (values (nreverse found) remaining "Coalton search reached its time limit."))))))
    (values (nreverse found) remaining nil)))

(defun %search-coalton (handler state id args profile)
  (let ((pattern (gethash "pattern" args))
        (path (gethash "path" args)))
    ;; Let the ordinary handler validate args or report an unauthorized search path.
    (unless (and (stringp pattern) (or (null path) (stringp path)))
      (return-from %search-coalton (funcall handler state id args)))
    (multiple-value-bind (scope directory)
        (handler-case (%search-scope profile path) (error () nil))
      (unless scope (return-from %search-coalton (funcall handler state id args)))
      (multiple-value-bind (paths note)
          (%selected-for-search state profile scope directory
                                (extract-boolean-arg args "recursive" :default t))
        (when (and (not directory) (null paths))
          (setf note (nth-value 1 (source-target state profile path))))
        (when (and (null paths) (null note))
          (return-from %search-coalton (funcall handler state id args)))
        (let* ((seconds (extract-arg args "timeout_seconds" :type :number))
               (*source-deadline* (deadline-after (if (and seconds (plusp seconds))
                                                    seconds 15)))
               (response (funcall handler state id args))
               (data (%result-payload response))
               (base (and data (gethash "matches" data))))
          (unless (and data (vectorp base) (not (member (gethash "isError" data)
                                                      (list t yason:true))))
            (return-from %search-coalton response))
          (%append-note data note)
          (when (and paths
                     (not (member (gethash "limited" data) (list t yason:true)))
                     (not (member (gethash "timed_out" data) (list t yason:true))))
            (let* ((scanner (create-scanner pattern :case-insensitive-mode
                                            (extract-boolean-arg args "case_insensitive")))
                   (limit (or (extract-arg args "limit" :type :integer) 200))
                   (remaining (max 0 (- limit
                                        (reduce #'+ base
                                                :key (lambda (match)
                                                       (length (gethash "match_lines" match)))
                                                :initial-value 0))))
                   (kinds (%parse-form-types (gethash "form_types" args)))
                   (include-form (extract-boolean-arg args "include_form"))
                   (new nil))
              (dolist (file paths)
                (when (zerop remaining) (return))
                (let ((seconds-left (/ (- *source-deadline* (get-internal-real-time))
                                       internal-time-units-per-second)))
                  (when (plusp seconds-left)
                    (multiple-value-bind (matches rest failure)
                        (handler-case
                            (%search-forms file profile scanner kinds include-form remaining id)
                          (inline-request-cancelled (condition) (error condition))
                          (error (condition)
                            (values nil remaining (sanitize-error-message condition))))
                      (setf new (nconc new matches) remaining rest)
                      (when failure
                        (%append-note data (format nil "Skipped ~A (~A)."
                                                   (%relative-name file profile) failure)))))
                  (when (>= (get-internal-real-time) *source-deadline*)
                    (setf (gethash "timed_out" data) yason:true)
                    (%append-note data "Coalton search reached its time limit.")
                    (return))))
              (when new
                (setf (gethash "matches" data) (concatenate 'vector base new)
                      (gethash "count" data) (+ (length base) (length new)))
                (%append-note data
                              (with-output-to-string (stream)
                                (format stream "Coalton matches (~D)" (length new))
                                (dolist (match new)
                                  (format stream "~%  ~A:~D (~A ~A)"
                                          (gethash "file" match) (gethash "line" match)
                                          (gethash "form-type" match)
                                          (gethash "form-name" match))))))
              (when (zerop remaining) (setf (gethash "limited" data) yason:true))))
          response)))))

(defun %metadata-after-load (handler state id args profile)
  (let* ((*coalton-load-profile* (profile-request profile))
         (response (funcall handler state id args))
         (data (%result-payload response))
         (publication (and data (gethash "_coalton_metadata" data))))
    (when data (remhash "_coalton_metadata" data))
    (when (and data (not *use-worker-pool*) (equal (gethash "status" data) "loaded"))
      (setf publication
            (ignore-errors
              (asdf:load-system "cl-mcp/ext/coalton/runtime")
              (uiop:symbol-call :cl-mcp/ext/coalton/runtime
                                :registered-metadata *coalton-load-profile*))))
    (publish-metadata state profile *coalton-load-profile* publication)
    response))

(defun %dispatch-profile (handler state id name args profile)
  (cond
    ((equal name "load-system")
     (if (profile-problem profile)
         (funcall handler state id args)
         (%metadata-after-load handler state id args profile)))
    ((equal name "clgrep-search")
     (%search-coalton handler state id args profile))
    ((equal name "lisp-read-file")
     (multiple-value-bind (path note) (source-target state profile (gethash "path" args))
       (cond
         (path (%read-coalton handler path state id args))
         (note (let ((response (funcall handler state id args)))
                 (%append-note (%result-payload response) note)
                 response))
         (t (funcall handler state id args)))))
    ((member name '("lisp-edit-form" "lisp-patch-form") :test #'equal)
     (multiple-value-bind (path note) (source-target state profile (gethash "file_path" args))
       (cond
         (note (%diagnostic state id note))
         ((and path (coalton-edit-request-p name args))
          (edit-source name path id args))
         (t (funcall handler state id args)))))
    ((member name '("code-find" "code-find-references" "code-describe") :test #'equal)
     (let ((payload (navigation-result state profile name id args)))
       (if payload (result id payload) (funcall handler state id args))))
    (t (funcall handler state id args))))

(defun dispatch-tool (handler state id name args)
  "Dispatch selected requests for an explicit Coalton project."
  (let ((profile (and (hash-table-p args) (read-profile)))
        (*source-deadline* (deadline-after 40)))
    (if profile
        (handler-case
            (%dispatch-profile handler state id name args profile)
          (arg-validation-error (condition)
            (%diagnostic state id (validation-message condition)))
          (edit-guard-conflict-error (condition)
            (let* ((conflict (edit-guard-conflict condition))
                   (data (make-ht "reason" (getf conflict :reason)
                                  "expected" (getf conflict :expected)
                                  "actual" (getf conflict :actual)))
                   (message (format nil "Edit guard conflict: ~A. Refresh the source with lisp-read-file."
                                    (getf conflict :reason))))
              (if (and (protocol-version state)
                       (string>= (protocol-version state) "2025-11-25"))
                  (%response id message "isError" t "conflict" data)
                  (rpc-error id -32602 message data))))
          (inline-request-cancelled ()
            (%diagnostic state id "Coalton source request cancelled."))
          (error (condition)
            (%diagnostic state id (sanitize-error-message condition))))
        (funcall handler state id args))))
