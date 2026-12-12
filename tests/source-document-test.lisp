(defpackage #:cl-mcp/tests/source-document-test
  (:use #:cl)
  (:import-from #:cl-mcp/src/utils/clgrep #:search-in-file)
  (:import-from #:cl-mcp/src/lisp-edit-form-core
                #:locate-form-in-text #:form-location-node #:form-location-inactive-p)
  (:import-from #:rove #:deftest #:ok)
  (:import-from #:cl-mcp/src/source-document
                #:make-source-document #:document-position #:document-slice
                #:document-nodes #:document-read-error #:document-list-spans
                #:span-start #:span-end #:span-end-line #:span-unterminated-p)
  (:import-from #:cl-mcp/src/cst
                #:parse-source-document #:node-span #:wrapper-definitions
                #:cst-node-kind))

(in-package #:cl-mcp/tests/source-document-test)

(deftest source-document-coordinates
  (dolist (text (list "" (format nil "日~C~%~%a~%" #\Return) "abc"))
    (let ((doc (make-source-document text)))
      (loop for i from 0 to (length text)
            do (ok (equal (list (1+ (count #\Newline text :end i))
                                (- i (or (position #\Newline text :end i :from-end t) -1)))
                          (multiple-value-list (document-position doc i)))))
      (ok (handler-case (progn (document-position doc (1+ (length text))) nil)
            (error () t))))))

(deftest source-document-conditional-spans
  (let* ((inactive "#+(or) (progn (defun a () 0))")
         (child "#+(and) (defun a () 1)")
         (body (format nil "(progn~C~%  ~A)" #\Return child))
         (active (format nil "#+(and)~%#-(or) ~A" body))
         (text (format nil "~A~%~A" inactive active))
         (doc (parse-source-document text))
         (skipped (first (document-nodes doc)))
         (wrapper (car (last (document-nodes doc))))
         (definitions (wrapper-definitions wrapper)))
    (ok (null (document-read-error doc)))
    (ok (eq :skipped (cst-node-kind skipped)))
    (ok (equal inactive (document-slice doc (node-span skipped))))
    (ok (null (wrapper-definitions skipped)))
    (ok (equal active (document-slice doc (node-span wrapper))))
    (ok (equal body (document-slice doc (node-span wrapper :body t))))
    (ok (equal body (document-slice doc (car (last (document-list-spans doc))))))
    (ok (= 1 (length definitions)))
    (ok (equal child (document-slice doc (node-span (first definitions)))))
    (ok (equal "(defun a () 1)" (document-slice doc (node-span (first definitions) :body t))))))

(deftest source-document-lexical-spans
  (let* ((text (format nil "#.(error \"do not read\")~%(|)| #| ) |#~%"))
         (doc (make-source-document text))
         (spans (document-list-spans doc)))
    (ok (null (document-nodes doc)))
    (ok (= 2 (length spans)))
    (ok (= 2 (span-start (first spans))))
    (ok (equal "(error \"do not read\")" (document-slice doc (first spans))))
    (ok (span-unterminated-p (second spans)))
    (ok (= 2 (span-end-line (second spans))))
    (ok (= (length text) (span-end (second spans))))))

(deftest source-document-named-readtable
  (let* ((form "(progn (defun opaque () 1))")
         (doc (parse-source-document (format nil "~A~%#<oops>" form) :readtable :standard))
         (node (first (document-nodes doc))))
    (ok (document-read-error doc))
    (ok (= 1 (length (document-nodes doc))))
    (ok (equal form (document-slice doc (node-span node))))
    (ok (null (wrapper-definitions node)))))

(deftest source-document-search-and-edit-spans
  (let* ((crlf (format nil "~C~%" #\Return))
         (text (format nil ";; 日本語~A#+(or) (defun off () 0)~A#+(and)~A(progn~A  (defun on () 1))"
                       crlf crlf crlf crlf))
         (path (asdf:system-relative-pathname "cl-mcp" "tests/tmp/doc.lisp"))
         (doc (parse-source-document text))
         (hits (search-in-file path "defun" :content text)))
    (ok (= 2 (length hits)))
    (loop for hit in hits for name in '("off" "on")
          for loc = (locate-form-in-text path text "defun" name nil)
          for span = (node-span (form-location-node loc))
          for start = (cdr (assoc :form-start-byte hit))
          for end = (cdr (assoc :form-end-byte hit))
          do (ok (string= name (cdr (assoc :form-name hit))))
             (ok (= end (span-end span)))
             (ok (equal (subseq text start end) (cdr (assoc :form hit))))
             (if (string= name "off")
                 (progn
                   (ok (form-location-inactive-p loc))
                   (ok (equal "#+(or) " (subseq text (span-start span) start))))
                 (progn
                   (ok (not (form-location-inactive-p loc)))
                   (ok (= start (span-start span)))
                   (ok (equal (document-slice doc span) (cdr (assoc :form hit)))))))))

(deftest source-document-same-line-siblings
  (let* ((text "#+(and) (progn (defun first-doc () 1) #+(and) (defun second-doc () 2))")
         (hit (first (search-in-file "unused" "second-doc" :content text))))
    (ok (equal "second-doc" (cdr (assoc :form-name hit))))
    (ok (equal "(defun second-doc () 2)" (cdr (assoc :form hit))))))
