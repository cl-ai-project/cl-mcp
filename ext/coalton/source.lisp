(defpackage #:cl-mcp/ext/coalton/source
  (:use #:cl)
  (:import-from #:cl-mcp/ext/coalton/process #:analyze-snapshot)
  (:import-from #:cl-mcp/ext/coalton/paths #:regular-file-p)
  (:import-from #:cl-mcp/src/fs-read #:fs-read-file #:*fs-read-max-bytes*)
  (:import-from #:cl-mcp/src/source-snapshot #:read-source-snapshot)
  (:export #:checked-snapshot #:index-snapshot #:source-index #:analysis-message
           #:coalton-form-type-p))

(in-package #:cl-mcp/ext/coalton/source)

(defun analysis-message (result)
  "Return the reader's diagnostic for RESULT."
  (or (gethash "message" result) "The Coalton source could not be analyzed."))

(defun coalton-form-type-p (name)
  "Return true for an unqualified or explicitly Coalton child form type."
  (when (stringp name)
    (let ((colon (position #\: name))
          (last-colon (position #\: name :from-end t)))
      (and (or (null colon)
               (and (<= (- last-colon colon) 1)
                    (string-equal name "coalton" :end1 colon)))
           (member (if last-colon (subseq name (1+ last-colon)) name)
                   '("define" "declare" "define-type" "define-struct"
                     "define-class" "define-instance")
                   :test #'string-equal)))))

(defun checked-snapshot (path)
  "Read one bounded, authorized snapshot for PATH."
  (unless (regular-file-p path) (error "Coalton source must be an ordinary file."))
  (multiple-value-bind (prefix truncated bytes remaining)
      (fs-read-file path :limit 1)
    (declare (ignore prefix truncated remaining))
    (when (and bytes (> bytes *fs-read-max-bytes*))
      (error "Coalton source exceeds the read limit.")))
  (multiple-value-bind (snapshot problem) (read-source-snapshot path)
    (unless snapshot
      (error "Cannot read Coalton source (~A)." problem))
    (when (> (getf snapshot :octet-count) *fs-read-max-bytes*)
      (error "Coalton source exceeds the read limit."))
    snapshot))

(defun %valid-record-p (record text)
  (and (hash-table-p record)
       (let ((start (gethash "start" record))
             (end (gethash "end" record))
             (container-start (gethash "container_start" record))
             (container-end (gethash "container_end" record)))
         (and (integerp start) (integerp end)
              (< -1 start end (1+ (length text)))
              (integerp (gethash "expression_start" record))
              (<= start (gethash "expression_start" record) (1- end))
              (integerp container-start) (integerp container-end)
              (<= 0 container-start start end container-end (length text))
              (typep (gethash "line" record) '(integer 1))
              (stringp (gethash "type" record))
              (stringp (gethash "name" record))
              (equal (gethash "text" record) (subseq text start end))))))

(defun %valid-reference-p (reference text)
  (and (hash-table-p reference)
       (let ((start (gethash "start" reference))
             (end (gethash "end" reference)))
         (and (integerp start) (integerp end)
              (< -1 start end (1+ (length text)))
              (typep (gethash "line" reference) '(integer 1))
              (stringp (gethash "name" reference))
              (stringp (gethash "package" reference))))))

(defun index-snapshot (snapshot id)
  "Analyze SNAPSHOT and check every returned source span."
  (let ((index (analyze-snapshot snapshot id)))
    (when (equal (gethash "status" index) "ok")
      (let ((forms (gethash "forms" index))
            (references (gethash "references" index))
            (text (getf snapshot :text)))
        (unless (and (vectorp forms) (not (stringp forms))
                     (every (lambda (form) (%valid-record-p form text)) forms)
                     (vectorp references) (not (stringp references))
                     (every (lambda (reference) (%valid-reference-p reference text)) references))
          (error "The Coalton reader returned invalid source ranges."))))
    index))

(defun source-index (path id)
  "Analyze a bounded snapshot of PATH for request ID."
  (index-snapshot (checked-snapshot path) id))
