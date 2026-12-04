(defpackage #:cl-mcp/ext/coalton/parent
  (:use #:cl)
  (:import-from #:cl-mcp/ext/coalton/profile
                #:read-profile #:profile-problem #:profile-root
                #:profile-request #:publish-metadata
                #:source-target #:project-sources)
  (:import-from #:cl-mcp/ext/coalton/process #:deadline-after #:*source-deadline*)
  (:import-from #:cl-mcp/ext/coalton/source
                #:checked-snapshot #:index-snapshot #:analysis-message)
  (:import-from #:cl-mcp/src/source-snapshot #:snapshot-range-digest)
  (:import-from #:cl-mcp/ext/coalton/edit #:coalton-edit-request-p #:edit-source)
  (:import-from #:cl-mcp/ext/coalton/navigation #:navigation-result)
  (:import-from #:cl-mcp/src/lisp-edit-form-core
                #:+edit-guard-version+ #:edit-guard-conflict-error #:edit-guard-conflict
                #:format-edit-guard-token)
  (:import-from #:cl-mcp/src/fs-read #:fs-resolve-read-path)
  (:import-from #:cl-mcp/src/log #:log-event)
  (:import-from #:cl-mcp/ext/coalton/instances #:list-instances-response)
  (:import-from #:cl-mcp/src/code-refs-core #:parse-symbol-text)
  (:import-from #:cl-mcp/src/tools/define-tool #:define-tool)
  (:import-from #:cl-mcp/src/proxy #:*use-worker-pool* #:with-proxy-dispatch)
  (:import-from #:cl-mcp/src/system-loader #:*coalton-load-profile*)
  (:import-from #:cl-mcp/src/state #:protocol-version)
  (:import-from #:cl-mcp/src/inline-cancel #:inline-request-cancelled)
  (:import-from #:cl-mcp/src/clgrep)
  (:import-from #:cl-mcp/src/utils/clgrep #:*file-search-provider* #:*search-deadline* #:search-in-file
                #:build-package-map)
  (:import-from #:cl-mcp/src/utils/paths #:native-path-namestring)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result #:rpc-error #:tool-error #:text-content
                #:extract-arg #:extract-boolean-arg
                #:arg-validation-error #:validation-message)
  (:import-from #:cl-mcp/src/utils/sanitize #:sanitize-error-message)
  (:import-from #:cl-ppcre #:create-scanner #:do-matches #:scan)
  (:export #:dispatch-tool))

(in-package #:cl-mcp/ext/coalton/parent)

(defun %response (id text &rest fields)
  (result id (apply #'make-ht "content" (text-content text) fields)))

(defun %diagnostic (state id text)
  (tool-error id text :protocol-version (protocol-version state)))

(defun %result-payload (response)
  (and (hash-table-p response) (gethash "result" response)))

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
                (progn
                  (format stream "~D: ~A~%" (gethash "line" form) text)
                  (let ((guard (gethash "edit_guard" form)))
                    (when guard
                      (format stream "  ~A ~A [guard: ~A]~%"
                              type name (format-edit-guard-token guard)))))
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
                   (text (progn
                           (%add-edit-guards index snapshot)
                           (%source-outline index (getf snapshot :text) name content))))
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

(defun %relative-name (path profile)
  (native-path-namestring (uiop:enough-pathname path (profile-root profile))))

(defun %search-form (file source form previous-end ordinary-end next-start
                     scanner kinds include-form collect)
  (let ((type (gethash "type" form))
        (text (gethash "text" form))
        (first-line (gethash "line" form))
        (start (gethash "start" form))
        (end (gethash "end" form)))
    (when (or (null kinds) (member type kinds :test #'string-equal))
      (let ((end-line (+ first-line (count #\Newline text))))
        (loop for row from first-line to end-line
              for from = (1+ (or (position #\Newline source :end start :from-end t) -1))
                then (min (length source) (1+ to))
              for to = (or (position #\Newline source :start from) (length source))
              for line = (subseq source from to)
              ;; Keep anchors and trailing comments in the original line. When
              ;; children share a line, attribute a match by its start column.
              for left = (- (max from (or ordinary-end 0)
                                 (if (and previous-end (> previous-end from)) start from))
                            from)
              for right = (if (and next-start (<= next-start to))
                              (- next-start from)
                              (1+ (length line)))
              when (sb-sys:with-interrupts
                     (block matched
                       (do-matches (match-start match-end scanner line)
                         (declare (ignore match-end))
                         (when (<= left match-start (1- right))
                           (return-from matched t)))))
                do (funcall collect
                            (list* (cons :file file) (cons :line row) (cons :match line)
                                   (cons :package (gethash "package" form))
                                   (cons :form-type type) (cons :form-name (gethash "name" form))
                                   (cons :form-start-line first-line) (cons :form-end-line end-line)
                                   (cons :form-start-byte start) (cons :form-end-byte end)
                                   (when include-form (list (cons :form text))))))))))

(defun %search-snapshot (file source index pattern case-insensitive kinds include-form collect)
  (let* ((mixed (string-equal "lisp" (pathname-type file)))
         (scanner (create-scanner pattern :case-insensitive-mode case-insensitive))
         (packages (and mixed (build-package-map source)))
         (ordinary (coerce (gethash "common_lisp_forms" index) 'list))
         (forms (gethash "forms" index))
         (child-index 0)
         (previous-end nil)
         (ordinary-end nil)
         (cursor 0)
         (line-offset 0))
    (flet ((ordinary-span (end)
             (when (and mixed (< cursor end))
               (search-in-file file pattern :case-insensitive case-insensitive
                               :form-types kinds :include-form include-form :collect collect
                               :content (subseq source cursor end) :character-offset cursor
                               :line-offset line-offset :package-map packages))))
      (loop for container across (gethash "coalton_containers" index)
            for start = (gethash "start" container)
            for end = (gethash "end" container)
            do (ordinary-span start)
               (loop while (and ordinary (<= (gethash "end" (first ordinary)) start))
                     do (setf ordinary-end (gethash "end" (pop ordinary))))
               (loop while (< child-index (length forms))
                     for form = (aref forms child-index)
                     while (< (gethash "start" form) end)
                     do (incf child-index)
                        (let ((next-child (and (< child-index (length forms))
                                               (gethash "start" (aref forms child-index))))
                              (next-ordinary (and ordinary (gethash "start" (first ordinary)))))
                          (%search-form file source form previous-end ordinary-end
                                        (if (and next-child next-ordinary)
                                            (min next-child next-ordinary)
                                            (or next-child next-ordinary))
                                        scanner kinds include-form collect))
                        (setf previous-end (gethash "end" form)))
               (incf line-offset (count #\Newline source :start cursor :end end))
               (setf cursor end))
      (ordinary-span (length source)))))

(defun %search-selected-file (file pattern case-insensitive kinds include-form collect note)
  (let* ((*source-deadline* *search-deadline*)
         (snapshot (checked-snapshot file))
         ;; The core search already owns the cancellable region for this request.
         (index (index-snapshot snapshot nil)))
    (when (and *search-deadline* (>= (get-internal-real-time) *search-deadline*))
      (error 'sb-ext:timeout))
    (cond
      ((equal "ok" (gethash "status" index))
       (%search-snapshot file (getf snapshot :text) index
                         pattern case-insensitive kinds include-form collect))
      (t
       (funcall note file (analysis-message index))
       (when (string-equal "lisp" (pathname-type file))
         (search-in-file file pattern :case-insensitive case-insensitive :form-types kinds
                         :include-form include-form :collect collect
                         :content (getf snapshot :text)))))))

(defun %search-coalton (handler state id args profile)
  (let ((path (gethash "path" args)))
    (multiple-value-bind (scope directory)
        (ignore-errors (%search-scope profile path))
      (unless scope (return-from %search-coalton (funcall handler state id args)))
      (multiple-value-bind (paths note)
          (if directory
              (project-sources state profile)
              (multiple-value-bind (target problem) (source-target state profile path)
                (values (when target (list target)) problem)))
        (when (and (null paths) (null note))
          (return-from %search-coalton (funcall handler state id args)))
        (let ((approved (make-hash-table :test #'equal))
              (diagnostics nil))
          (dolist (file paths) (setf (gethash file approved) t))
          (labels ((record-problem (file message)
                     (push (format nil "Skipped Coalton analysis for ~A (~A)."
                                   (%relative-name file profile) message)
                           diagnostics))
                   (search-selected (file pattern &key case-insensitive form-types include-form
                                                       collect)
                     (handler-case
                         (%search-selected-file file pattern case-insensitive form-types
                                                include-form collect #'record-problem)
                       (inline-request-cancelled (condition) (error condition))
                       (error (condition) (record-problem file (sanitize-error-message condition)))))
                   (searcher (file) (when (gethash file approved) #'search-selected)))
            (let* ((*file-search-provider* (when paths #'searcher))
                   (response (funcall handler state id args))
                   (payload (%result-payload response)))
              (when (and payload (gethash "matches" payload))
                (%append-note payload note)
                (dolist (message (nreverse diagnostics)) (%append-note payload message)))
              response)))))))

(defun %metadata-after-load (handler state id args profile)
  (let* ((request (profile-request profile))
         (response (let ((*coalton-load-profile* request))
                     (funcall handler state id args)))
         (data (%result-payload response))
         (publication (and data (gethash "_coalton_metadata" data))))
    (when data (remhash "_coalton_metadata" data))
    (when (and data (not *use-worker-pool*) (equal (gethash "status" data) "loaded"))
      (setf publication
            (handler-case
                (progn
                  (asdf:load-system "cl-mcp/ext/coalton/runtime")
                  (uiop:symbol-call :cl-mcp/ext/coalton/runtime
                                    :registered-metadata request (profile-root profile)))
              (error (condition)
                (log-event :debug "coalton.metadata-unavailable"
                           "reason" (sanitize-error-message condition))
                nil))))
    (publish-metadata state profile request publication)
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
          (or (edit-source name path id args) (funcall handler state id args)))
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

(define-tool "coalton-list-instances"
  :group :coalton
  :description "List registered instances of a Coalton type class in this REPL.
Use a package-qualified class name. Results include instance heads and constraints.
Load Coalton or your application in the same REPL before querying it."
  :args ((designator :json-name "class" :type :string :required t
         :description "Package-qualified class, such as COALTON/CLASSES:Functor")
         (limit :type :integer :description "Page size from 1 to 100. Defaults to 20.")
         (offset :type :integer :description "Instances to skip. Defaults to 0."))
  :body
  (multiple-value-bind (name package problem) (parse-symbol-text designator :require-package t)
    (unless (and name package)
      (error 'arg-validation-error :arg-name "class"
             :message (or problem "class must be package-qualified")))
    (let ((limit (or limit 20))
          (offset (or offset 0)))
      (unless (<= 1 limit 100)
        (error 'arg-validation-error :arg-name "limit" :message "limit must be from 1 to 100"))
      (when (minusp offset)
        (error 'arg-validation-error :arg-name "offset" :message "offset must be non-negative"))
      (let ((params (make-ht "class" designator "class_name" name "class_package" package
                             "limit" limit "offset" offset
                             "protocol_version" (protocol-version state))))
        (with-proxy-dispatch (id "worker/coalton-list-instances" params)
          (result id (list-instances-response params)))))))
