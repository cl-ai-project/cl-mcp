(defpackage #:cl-mcp/ext/coalton/navigation
  (:use #:cl)
  (:import-from #:cl-mcp/ext/coalton/profile #:metadata-for #:profile-root #:project-sources)
  (:import-from #:cl-mcp/ext/coalton/process #:*source-deadline*)
  (:import-from #:cl-mcp/ext/coalton/source #:checked-snapshot #:index-snapshot #:analysis-message)
  (:import-from #:cl-mcp/src/inline-cancel #:inline-request-cancelled)
  (:import-from #:cl-mcp/src/utils/sanitize #:sanitize-error-message)
  (:import-from #:cl-mcp/src/code-refs-core #:build-references-report)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:text-content #:extract-arg #:extract-boolean-arg)
  (:import-from #:cl-mcp/src/tools/response-builders
                #:build-code-find-response #:build-code-describe-response
                #:build-code-find-references-response)
  (:import-from #:cl-mcp/src/utils/paths #:native-path-namestring)
  (:import-from #:cl-mcp/src/utils/project-files #:project-file-predicate)
  (:import-from #:cl-ppcre #:scan-to-strings)
  (:export #:navigation-result))

(in-package #:cl-mcp/ext/coalton/navigation)

(defun %relative-path (path profile)
  (native-path-namestring (uiop:enough-pathname path (profile-root profile))))

(defun %query-name (args)
  ;; Leave other symbol syntax to the normal introspection handler.
  (let ((name (gethash "symbol" args))
        (package (gethash "package" args)))
    (when (and (stringp name) (or (null package) (stringp package)))
      (multiple-value-bind (matched groups)
          (scan-to-strings "^(?:([^:|\\s]+)::?)?([^:|\\s]+)$" name)
        (when matched
          (values (aref groups 1) (or (aref groups 0) package)))))))

(defun %same-name-p (record name package)
  (and (stringp (gethash "package" record))
       (stringp (gethash "name" record))
       (string-equal name (gethash "name" record))
       (string-equal package (gethash "package" record))))

(defun %definitions (index name package)
  (remove-if-not
   (lambda (record)
     (and (not (equal "declare" (gethash "type" record)))
          (%same-name-p record name package)))
   (gethash "forms" index)))

(defun %type-info (source snapshot form)
  (let ((type (find-if (lambda (entry)
                         (%same-name-p entry (gethash "name" form) (gethash "package" form)))
                       (and source (gethash "types" source)))))
    (when type
      (let* ((observed (gethash "observed_digest" source))
             (current (getf snapshot :digest))
             (freshness (if (and (stringp current) (stringp observed)
                                 (not (equal observed current)))
                            "stale" "unverified")))
        (make-ht "display" (gethash "display" type)
                 "freshness" freshness "origin" "worker-load")))))

(defun %describe (state profile path snapshot form display)
  (let* ((source (metadata-for state profile path))
         (type (%type-info source snapshot form))
         (result (build-code-describe-response display (gethash "type" form) nil nil
                                                (%relative-path path profile)
                                                (gethash "line" form)))
         (text (gethash "text" (elt (gethash "content" result) 0))))
    (when type (setf (gethash "coalton_type" result) type))
    (setf (gethash "language" result) "coalton"
          (gethash "content" result)
          (text-content (if type
                            (format nil "~A~%Coalton type (~A): ~A" text
                                    (gethash "freshness" type) (gethash "display" type))
                            (format nil "~A~%Coalton type is unavailable from this worker."
                                    text))))
    result))

(defun %call-site (reference text)
  (let* ((start (gethash "start" reference))
         (line-start (let ((previous (position #\Newline text :end start :from-end t)))
                       (if previous (1+ previous) 0)))
         (line-end (or (position #\Newline text :start start) (length text))))
    (make-ht "kind" "call" "line" (gethash "line" reference)
             "column" (1+ (- start line-start))
             "context" (string-right-trim '(#\Return) (subseq text line-start line-end))
             "start" start "end" (gethash "end" reference))))

(defun %reference-report (args limit profile indexes name package definition notes)
  ;; The caller supplies the one indexed definition of this name in PACKAGE.
  (let ((refs nil)
        (accept-imports (equal "define" (gethash "type" definition))))
    (dolist (entry indexes)
      (destructuring-bind (path snapshot index) entry
        (let ((by-form (make-hash-table))
              (relative (%relative-path path profile)))
          (loop for ref across (gethash "references" index #())
                for start = (gethash "start" ref)
                when (and (%same-name-p ref name package)
                          (or accept-imports (not (gethash "unresolved_import" ref))))
                  do (let ((form (find-if
                                  (lambda (form)
                                    (<= (gethash "start" form) start
                                        (1- (gethash "end" form))))
                                  (gethash "forms" index))))
                       (when form (push ref (gethash form by-form)))))
          (loop for form across (gethash "forms" index)
                for sites = (gethash form by-form)
                when sites
                  do (push (make-ht "path" relative "line" (gethash "line" form)
                                    "origin" "source" "type" "call" "form_type" (gethash "type" form)
                                    "form_name" (gethash "name" form)
                                    "call_sites" (map 'vector
                                                      (lambda (ref)
                                                        (%call-site ref (getf snapshot :text)))
                                                      (nreverse sites)))
                           refs)))))
    (let ((report (build-references-report
                   :symbol (gethash "symbol" args)
                   :resolved-symbol (format nil "~A::~A" package name)
                   :lookup-name name :lookup-package package :kind "function"
                   :project-only (extract-boolean-arg args "project_only" :default t)
                   :files-scanned (length indexes) :limit limit :refs refs
                   :notes (cons "Coalton results cover direct calls in supported project source."
                                notes))))
      (setf (gethash "language" report) "coalton")
      (build-code-find-references-response report))))

(defun %load-location (state profile paths name package display)
  (let ((matches
          (loop for path in paths
                for source = (metadata-for state profile path)
                when source
                  append (loop for entry across (gethash "types" source #())
                               for line = (gethash "load_line" entry)
                               when (and (integerp line) (%same-name-p entry name package))
                                 collect (cons path line)))))
    (when (and matches (null (cdr matches)))
      (let* ((path (%relative-path (caar matches) profile))
             (line (cdar matches))
             (payload (build-code-find-response display path line t)))
        (setf (gethash "language" payload) "coalton"
              (gethash "location_origin" payload) "worker-load"
              (gethash "location_freshness" payload) "unverified"
              (gethash "content" payload)
              (text-content (format nil "~A was loaded from ~A (approximately line ~D)."
                                    display path line)))
        payload))))

(defun %indexed-source (path id)
  (handler-case
      (let* ((snapshot (checked-snapshot path))
             (index (index-snapshot snapshot id)))
        (if (equal (gethash "status" index) "ok")
            (values snapshot index nil)
            (values nil nil (analysis-message index))))
    (inline-request-cancelled (condition) (error condition))
    (error (condition) (values nil nil (sanitize-error-message condition)))))

(defun navigation-result (state profile tool id args)
  "Return TOOL's payload for an unambiguous Coalton symbol in PROFILE."
  (multiple-value-bind (name package) (%query-name args)
    (unless (and name package
                 (not (member package '("CL" "COMMON-LISP" "KEYWORD") :test #'string-equal)))
      (return-from navigation-result nil))
    (let ((limit (and (equal tool "code-find-references")
                      (or (extract-arg args "limit" :type :integer) 50))))
      (when (and limit (not (plusp limit))) (return-from navigation-result nil))
      (multiple-value-bind (paths note) (project-sources state profile)
        (let ((accept (project-file-predicate (profile-root profile)))
              (definitions nil)
              (indexes nil)
              (notes (and note (list note))))
          (dolist (path paths)
            (when (and *source-deadline* (>= (get-internal-real-time) *source-deadline*))
              (push "The Coalton source scan reached its deadline." notes)
              (return))
            (when (funcall accept path)
              (multiple-value-bind (snapshot index problem) (%indexed-source path id)
                (if index
                    (progn
                      (push (list path snapshot index) indexes)
                      (loop for form across (%definitions index name package)
                            do (push (list path snapshot form) definitions)))
                    (push (format nil "Skipped ~A (~A)." (%relative-path path profile) problem)
                          notes)))))
          (when (and (null definitions) (equal tool "code-find"))
            (return-from navigation-result
              (%load-location state profile paths name package (gethash "symbol" args))))
          (when (and definitions (null (rest definitions)))
            (destructuring-bind (path snapshot form) (first definitions)
              (cond
                ((equal tool "code-find")
                 (let ((payload
                         (build-code-find-response (gethash "symbol" args)
                                                   (%relative-path path profile)
                                                   (gethash "line" form) t)))
                   (setf (gethash "language" payload) "coalton"
                         (gethash "location_origin" payload) "source")
                   payload))
                ((equal tool "code-describe")
                 (%describe state profile path snapshot form (gethash "symbol" args)))
                (t (%reference-report args limit profile indexes name package form notes))))))))))
