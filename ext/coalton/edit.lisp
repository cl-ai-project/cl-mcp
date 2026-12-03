(defpackage #:cl-mcp/ext/coalton/edit
  (:use #:cl)
  (:import-from #:cl-mcp/ext/coalton/source
                #:checked-snapshot #:index-snapshot #:analysis-message #:coalton-form-type-p)
  (:import-from #:cl-mcp/src/inline-cancel #:inline-request-cancelled)
  (:import-from #:cl-mcp/src/cst #:make-cst-node #:parse-top-level-forms #:*standard-readtable*)
  (:import-from #:cl-mcp/src/package-context #:extract-in-package-name-from-text)
  (:import-from #:cl-mcp/src/fs #:with-file-lock #:fs-write-file)
  (:import-from #:cl-mcp/src/lisp-edit-form
                #:%resolve-guard-argument #:%attached-comment-start #:%trailing-line-comment-end
                #:%ends-in-line-comment-p)
  (:import-from #:cl-mcp/src/lisp-edit-form-core
                #:%normalize-paths #:%find-target #:%strip-name-prefix #:%split-feature-qualified-name
                #:%skip-blank-and-comments
                #:%check-edit-guard-pre-parse #:feature-key #:source-newline
                #:normalize-edit-guard #:check-edit-guard #:edit-guard-conflict-error)
  (:import-from #:cl-mcp/src/lisp-patch-form #:%apply-patch-operation #:%check-patch-arguments #:%bound-snippet)
  (:import-from #:cl-mcp/src/paren-diagnostics #:format-source-line-endings)
  (:import-from #:cl-mcp/src/source-snapshot #:snapshot-decode-lossy-p)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result #:text-content #:json-bool
                #:extract-arg #:extract-boolean-arg)
  (:import-from #:cl-ppcre #:scan-to-strings)
  (:export #:edit-source #:coalton-edit-request-p))

(in-package #:cl-mcp/ext/coalton/edit)

(defun coalton-edit-request-p (tool args)
  "Return true if TOOL requests a Coalton child form in ARGS."
  (or (coalton-form-type-p (gethash "form_type" args))
      (and (string= tool "lisp-patch-form")
           (let ((patches (gethash "patches" args)))
             (and (typep patches 'sequence) (not (stringp patches))
                  (some (lambda (patch)
                          (and (hash-table-p patch)
                               (coalton-form-type-p (gethash "form_type" patch))))
                        patches))))))

(defun %required-string (args key)
  (extract-arg args key :type :string :required t))

(defun %suffix (designator)
  (let ((colon (position #\: designator :from-end t)))
    (if colon (subseq designator (1+ colon)) designator)))

(defun %mask-source-span (text span)
  (loop for offset from (gethash "start" span) below (gethash "end" span)
        unless (find (char text offset) '(#\Return #\Newline))
          do (setf (char text offset) #\Space)))

(defun %ordinary-target (snapshot index type name)
  ;; Apply exactly the legacy selector to the verified Common Lisp portion.
  ;; Keep source coordinates and package context, and disable readtable changes.
  (let ((text (copy-seq (getf snapshot :text)))
        (path (getf snapshot :abs-path))
        (*read-eval* nil))
    (loop for container across (gethash "coalton_containers" index)
          do (%mask-source-span text container))
    (loop for form across (gethash "common_lisp_forms" index)
          when (equal "in-readtable" (gethash "type" form))
            do (%mask-source-span text form))
    (multiple-value-bind (nodes stopped) (parse-top-level-forms text :source-path path)
      (when stopped
        (error "Cannot identify the ordinary Common Lisp target: ~A" stopped))
      (%find-target nodes type name :text text
                    :package-name (extract-in-package-name-from-text text)))))

(defun %target (snapshot index type name)
  (unless (coalton-form-type-p type)
    (error "A Coalton edit batch accepts Coalton child form types only."))
  (unless (equal (gethash "status" index) "ok")
    (error "~A" (analysis-message index)))
  (multiple-value-bind (match groups)
      (scan-to-strings "^(.*)\\[([0-9]+)\\]$" name)
    (let ((ordinal (and match (parse-integer (aref groups 1)))))
      (multiple-value-bind (simple feature)
          (%split-feature-qualified-name (if match (aref groups 0) name))
        (let* ((name-key (%strip-name-prefix simple))
               (matches
                 (loop for form across (gethash "forms" index)
                       when (and (string-equal (%suffix type) (gethash "type" form))
                                 (string-equal name-key (gethash "name" form))
                                 (or (null feature)
                                     (equal feature
                                            (feature-key (getf snapshot :text)
                                                         (gethash "start" form)))))
                         collect form))
               (ordinary
                 (and (not (find #\: type))
                      (string-equal "lisp" (pathname-type
                                            (uiop:parse-native-namestring
                                             (getf snapshot :abs-path))))
                      (%ordinary-target snapshot index type name))))
          (cond
            ((and ordinary matches)
             (error "Ambiguous ~A ~A in a mixed source file. Qualify form_type for the intended language."
                    type name))
            (ordinary nil)
            (ordinal (or (nth ordinal matches)
                         (error "No Coalton definition at index ~D for ~A ~A." ordinal type name)))
            ((null matches) (error "No Coalton definition matches ~A ~A." type name))
            ((cdr matches) (error "Multiple matches for ~A ~A. Select one with name[N]."
                                  type name))
            (t (first matches))))))))

(defun %guard-conflict (conflict)
  (error 'edit-guard-conflict-error :conflict conflict))

(defun %check-before-index (guard snapshot)
  (when guard
    (multiple-value-bind (ok conflict)
        (%check-edit-guard-pre-parse guard (getf snapshot :abs-path) snapshot)
      (unless ok (%guard-conflict conflict)))))

(defun %check-target (guard snapshot target)
  (when guard
    (multiple-value-bind (ok conflict)
        (check-edit-guard guard (getf snapshot :abs-path) snapshot
                          (make-cst-node :start (gethash "start" target)
                                         :end (gethash "end" target)))
      (unless ok (%guard-conflict conflict)))))

(defun %indentation (text start)
  (let* ((previous (position #\Newline text :end start :from-end t))
         (line-start (if previous (1+ previous) 0))
         (prefix (subseq text line-start start)))
    (if (every (lambda (ch) (find ch '(#\Space #\Tab))) prefix)
        prefix
        "  ")))

(defun %edit-splice (text form operation content)
  (let* ((start (gethash "start" form))
         (end (gethash "end" form))
         (body (gethash "expression_start" form))
         (newline (source-newline text))
         (format-content (and content (format-source-line-endings content newline)))
         (indent (%indentation text start)))
    (cond
      ((string= operation "replace")
       (values body end format-content 1 1))
      ((string= operation "delete") (values start end "" 0 0))
      ((string= operation "insert_before")
       (let ((before (%attached-comment-start text start (gethash "container_start" form)
                                              *standard-readtable*)))
         (values before before
                 (concatenate 'string format-content newline indent) 1 nil)))
      ((string= operation "insert_after")
       (let ((after (%trailing-line-comment-end text end *standard-readtable*)))
         (values after after
                 (concatenate 'string newline indent format-content
                              (unless (or (= after (length text))
                                          (find (char text after) '(#\Newline #\Return)))
                                (concatenate 'string newline indent)))
                 1 nil)))
      (t (error "Unsupported Coalton edit operation ~S." operation)))))

(defun %patch-splice (text form old new)
  (let ((start (gethash "expression_start" form))
        (end (gethash "end" form)))
    (multiple-value-bind (updated replacement)
        (%apply-patch-operation text (make-cst-node :start start :end end) old new t)
      (declare (ignore updated))
      (values start end replacement 1 1))))

(defun %replace-span (text start end replacement)
  (concatenate 'string (subseq text 0 start) replacement (subseq text end)))

(defun %matching-record-p (new before shift)
  (and (= (gethash "start" new) (+ (gethash "start" before) shift))
       (= (gethash "end" new) (+ (gethash "end" before) shift))
       (equal (gethash "text" new) (gethash "text" before))
       (equal (gethash "package" new) (gethash "package" before))
       (equal (gethash "type" new) (gethash "type" before))))

(defun %trivia-between-p (text start end)
  (let ((gap (subseq text start end)))
    (= (%skip-blank-and-comments gap 0) (length gap))))

(defun %line-break-at-p (text offset)
  (or (= offset (length text))
      (char= (char text offset) #\Newline)
      (and (< (1+ offset) (length text))
           (char= (char text offset) #\Return)
           (char= (char text (1+ offset)) #\Newline))))

(defun %splice-gaps-valid-p (text from to forms)
  (let ((cursor from))
    (loop for child in (sort (copy-list forms) #'<
                             :key (lambda (node) (gethash "start" node)))
          for next = (max cursor (gethash "start" child))
          always (and (%trivia-between-p text cursor next)
                      (setf cursor (gethash "end" child)))
          finally
             (return (and (%trivia-between-p text cursor to)
                          (or (%line-break-at-p text to)
                              (not (%ends-in-line-comment-p (subseq text cursor to) 0))))))))

(defun %validate-splice (before after proposal-text target start end length min max)
  (unless (equal (gethash "status" after) "ok")
    (error "~A" (analysis-message after)))
  (let ((delta (- length (- end start)))
         (new-end (+ start length))
         (added (coerce (gethash "forms" after) 'list)))
    (loop for old across (gethash "forms" before)
          for finish = (gethash "end" old)
          for begins = (gethash "start" old)
          for shift = (cond ((<= finish start) 0) ((>= begins end) delta))
          when shift
            do (let ((match (find-if (lambda (new) (%matching-record-p new old shift))
                                     added)))
                 (unless match (error "The edit changes an adjacent Coalton definition."))
                 (setf added (remove match added :count 1 :test #'eq))))
    (unless (and (<= min (length added))
                 (or (null max) (<= (length added) max))
                 (every (lambda (node)
                          (and (= (gethash "container_start" target)
                                  (gethash "container_start" node))
                               (= (+ delta (gethash "container_end" target))
                                  (gethash "container_end" node))
                               (<= (min start (gethash "start" target))
                                   (gethash "start" node)
                                   (1- new-end))
                               (<= (gethash "end" node) new-end)))
                        added)
                 (%splice-gaps-valid-p proposal-text start new-end added))
      (error "Content must contain complete direct children of the same coalton-toplevel."))))

(defun %apply-splice (snapshot index target id start end replacement min max)
  (let* ((text (getf snapshot :text))
         (edited (%replace-span text start end replacement))
         (proposal (list* :text edited snapshot))
         (analysis (if (equal text edited) index (index-snapshot proposal id))))
    (unless (equal text edited)
      (%validate-splice index analysis edited target start end (length replacement) min max))
    (values proposal analysis)))

(defun %commit (path requested-path snapshot updated)
  (with-file-lock (path)
    (multiple-value-bind (resolved relative) (%normalize-paths requested-path)
      (let ((current (checked-snapshot resolved)))
        (unless (and (equal path resolved)
                     (equal (getf snapshot :text) (getf current :text))
                     (equal (getf snapshot :octet-count) (getf current :octet-count))
                     (equal (getf snapshot :digest) (getf current :digest))
                     (not (snapshot-decode-lossy-p current)))
          (%guard-conflict (list :reason "The file changed while Coalton analyzed the edit."
                                 :expected (getf snapshot :digest)
                                 :actual (getf current :digest))))
        (fs-write-file relative updated)))))

(defun %edit-one (args snapshot index guard id)
  (let* ((operation (string-downcase (%required-string args "operation")))
         (type (%required-string args "form_type"))
         (name (%required-string args "form_name"))
         (content (extract-arg args "content" :type :string
                               :required (not (string= operation "delete"))))
         (target (%target snapshot index type name)))
    (unless target (return-from %edit-one nil))
    (%check-target guard snapshot target)
    (multiple-value-bind (start end replacement min max)
        (%edit-splice (getf snapshot :text) target operation content)
      (values (%apply-splice snapshot index target id start end replacement min max)
              operation (gethash "line" target) (gethash "text" target)
              (or content "")))))

(defun %patch-sequence (args)
  (let* ((patches (gethash "patches" args))
         (type (extract-arg args "form_type" :type :string))
         (name (extract-arg args "form_name" :type :string))
         (old (extract-arg args "old_text" :type :string))
         (new (extract-arg args "new_text" :type :string)))
    (%check-patch-arguments patches type name old new)
    (if patches
        (unless (and (typep patches 'sequence) (not (stringp patches))
                     (plusp (length patches)) (every #'hash-table-p patches))
          (error "patches must be a nonempty array of patch objects."))
        (setf patches (list args)))
    patches))

(defun %patch-all (args snapshot index id)
  (let ((patches (%patch-sequence args))
        (count 0)
        (originals nil)
        (previews nil))
    (map nil
         (lambda (patch)
           (incf count)
           (handler-case
               (let* ((type (%required-string patch "form_type"))
                      (name (%required-string patch "form_name"))
                      (old (%required-string patch "old_text"))
                      (new (%required-string patch "new_text"))
                      (target (%target snapshot index type name)))
                 (unless target
                   (when (= (length patches) 1) (return-from %patch-all nil))
                   (error "Use separate patch requests for Common Lisp and Coalton forms."))
                 (multiple-value-bind (start end replacement min max)
                     (%patch-splice (getf snapshot :text) target old new)
                   (multiple-value-setq (snapshot index)
                     (%apply-splice snapshot index target id start end replacement min max))
                   (push (gethash "text" target) originals)
                   (push replacement previews)))
             (inline-request-cancelled (condition) (error condition))
             (error (condition)
               (error "Patch ~D failed: ~A" count condition))))
         patches)
    (values snapshot "patch" nil
            (format nil "~{~A~^~%~}" (nreverse originals))
            (format nil "~{~A~^~%~}" (nreverse previews))
            count)))

(defun edit-source (tool path id args)
  "Execute TOOL against the Coalton children of authorized PATH.
Return NIL when the selector identifies an ordinary Common Lisp form."
  (when (gethash "readtable" args)
    (error "Coalton child forms use the isolated source reader. Omit readtable."))
  (when (extract-boolean-arg args "normalize_blank_lines")
    (error "Blank line normalization is unavailable for Coalton child forms."))
  (let* ((snapshot (with-file-lock (path) (checked-snapshot path)))
         (dry-run (extract-boolean-arg args "dry_run"))
         (edit-p (string= tool "lisp-edit-form"))
         (guard (when edit-p
                  (normalize-edit-guard
                   (%resolve-guard-argument args (gethash "guard" args)
                                            (gethash "guard_token" args))))))
    (when (snapshot-decode-lossy-p snapshot)
      (error "The Coalton source must decode losslessly as UTF-8 before editing."))
    (%check-before-index guard snapshot)
    (let ((index (index-snapshot snapshot id)))
      (multiple-value-bind (new operation line original preview-form count)
          (if edit-p (%edit-one args snapshot index guard id)
              (%patch-all args snapshot index id))
        (unless new (return-from edit-source nil))
        (let* ((updated (getf new :text))
               (changed (not (equal updated (getf snapshot :text))))
               (name (gethash "file_path" args))
               (payload
                 (make-ht "path" name "operation" operation "would_change" (json-bool changed)
                          "content" (text-content
                                     (format nil "~A ~A in ~A~@[ (line ~D)~]~A~@[~%~%--- original ---~%~A~]~
                                                  ~@[~%~%--- preview ---~%~A~]"
                                             (if dry-run "Preview" "Coalton")
                                             operation name line
                                             (if changed "" " (no change)")
                                             (and dry-run original (%bound-snippet original))
                                             (and dry-run preview-form
                                                  (%bound-snippet preview-form)))))))
          (when (and changed (not dry-run)) (%commit path name snapshot updated))
          (when edit-p
            (setf (gethash "line" payload) line
                  (gethash "form_type" payload) (gethash "form_type" args)
                  (gethash "form_name" payload) (gethash "form_name" args)))
          (when count (setf (gethash "patches" payload) count))
          (if dry-run
              (setf (gethash "preview" payload) updated
                    (gethash "original" payload) original
                    (gethash "preview_form" payload) preview-form)
              (setf (gethash "bytes" payload) (length updated)))
          (result id payload))))))
