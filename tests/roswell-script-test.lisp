;;;; tests/roswell-script-test.lisp
;;;; Common script behavior across reading, validation, editing and the overwrite guard.

(defpackage #:cl-mcp/tests/roswell-script-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok #:ng)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/fs #:fs-read-file)
  (:import-from #:cl-mcp/src/package-context #:extract-in-package-name-from-text)
  (:import-from #:cl-mcp/src/source-document
                #:document-text #:document-nodes #:document-list-spans
                #:document-slice #:document-read-error #:span-start #:span-start-line)
  (:import-from #:cl-mcp/src/cst #:parse-source-document #:node-span)
  (:import-from #:cl-mcp/src/lisp-read-file #:lisp-read-file)
  (:import-from #:cl-mcp/src/validate #:lisp-check-parens)
  (:import-from #:cl-mcp/src/lisp-edit-form-core #:%file-unparseable-by-edit-tools-p)
  (:import-from #:cl-mcp/src/lisp-edit-form #:lisp-edit-form)
  (:import-from #:cl-mcp/src/lisp-patch-form #:lisp-patch-form))

(in-package #:cl-mcp/tests/roswell-script-test)

(defmacro with-script ((path type text) &body body)
  (let ((out (gensym)) (file (gensym)))
    `(let ((*project-root* (asdf:system-source-directory :cl-mcp)))
       (uiop:with-temporary-file (:directory *project-root* :type ,type
                                  :pathname ,file :stream ,out :external-format :utf-8)
         (write-string ,text ,out)
         :close-stream
         (let ((,path (uiop:native-namestring ,file)))
           ,@body)))))

(deftest roswell-read-check-and-edit
  (let* ((prefix "#!/bin/sh
#|-*- mode:lisp -*-|#
#|
exec ros -Q -- $0 \"$@\"
|#

(in-package :cl-user)

")
         (form "(defun main () :before)")
         (source (format nil "~A~A~%" prefix form))
         (replacement "(defun main () :after)"))
    (with-script (path "ros" source)
      (let ((listing (lisp-read-file path :name-pattern "^main$")))
        (ok (search form (gethash "content" listing)))
        (ng (gethash "unparseable" (gethash "meta" listing)))
        (ng (search "recovery" (gethash "content" listing))))
      (ok (equal source (gethash "content" (lisp-read-file path :collapsed nil))))
      (ok (gethash "ok" (lisp-check-parens :path path)))
      (flet ((replace-main (dry-run)
               (lisp-edit-form :file-path path :form-type "defun" :form-name "main"
                               :operation "replace" :content replacement :dry-run dry-run)))
        (ok (eql 9 (gethash "line" (replace-main t))))
        (ok (equal source (fs-read-file path)))
        (replace-main nil)
        (ok (equal (format nil "~A~A~%" prefix replacement) (fs-read-file path))))
      (lisp-patch-form :file-path path :form-type "defun" :form-name "main"
                       :old-text ":after" :new-text ":before")
      (ok (equal source (fs-read-file path))))))

(deftest script-source-positions
  ;; Quotes and delimiters in the interpreter line are not Lisp syntax.
  (let* ((crlf (format nil "~C~%" #\Return))
         (header (format nil "#!/tmp/日本語 ( \" #<~A" crlf))
         (form "(defun hello () 42)")
         (text (format nil "~A~A~A" header form crlf)))
    (ok (gethash "ok" (lisp-check-parens :code text)))
    (ok (equal "CL-USER" (extract-in-package-name-from-text
                          (concatenate 'string header "(in-package :cl-user)"))))
    (dolist (table '(nil :standard))
      (let* ((doc (parse-source-document text :readtable table))
             (nodes (document-nodes doc)))
        (ok (equal text (document-text doc)))
        (ng (document-read-error doc))
        (ok (= 1 (length nodes)))
        (ok (= 1 (length (document-list-spans doc))))
        (dolist (span (list (node-span (first nodes)) (first (document-list-spans doc))))
          (ok (= 2 (span-start-line span)))
          (ok (= (length header) (span-start span)))
          (ok (equal form (document-slice doc span))))))
    (with-script (path "lisp" text)
      (lisp-patch-form :file-path path :form-type "defun" :form-name "hello"
                       :old-text "42" :new-text "99" :readtable :standard)
      (ok (equal (format nil "~A(defun hello () 99)~A" header crlf) (fs-read-file path))))))

(deftest script-edits-keep-the-interpreter-line-verbatim
  ;; Do not replace the first LF with the body's dominant CRLF. On Linux
  ;; that would put a carriage return in the name of the interpreter.
  (let ((lf (string #\Newline)) (crlf (format nil "~C~%" #\Return)))
    (dolist (eol (list lf crlf))
      (let* ((body-eol (if (equal eol lf) crlf lf))
             (header (if (equal eol lf)
                         (concatenate 'string "#!/bin/sh" lf)
                         (format nil "#!/bin/sh ~C~A" #\Tab crlf)))
             (body (format nil "(defun main ()~A  1)~A" body-eol body-eol))
             (source (concatenate 'string header body)))
        (dolist (normalize '(nil t))
          (dolist (operation '("delete" "replace" "insert_before" "insert_after"))
            (with-script (path "ros" source)
              (lisp-edit-form :file-path path :form-type "defun" :form-name "main"
                              :operation operation :normalize-blank-lines normalize
                              :content (cond ((equal operation "delete") nil)
                                             ((equal operation "replace") "(defun main () 2)")
                                             (t "(defun extra () 3)")))
              (let ((updated (fs-read-file path)))
                (if (equal operation "delete")
                    (ok (equal header updated))
                    (ok (uiop:string-prefix-p header updated)))))))))))

(deftest only-the-first-script-line-is-skipped
  (ok (gethash "ok" (lisp-check-parens :code "#!/bin/sh (")))
  (dolist (text (list " #!/bin/sh" (format nil "#!/bin/sh~%#!/bin/sh")))
    (ok (equal "reader-error" (gethash "kind" (lisp-check-parens :code text)))))
  (let* ((prefix (format nil ";; comment~%"))
         (text (concatenate 'string prefix "#!/bin/sh")))
    (with-script (path "ros" text)
      (let ((check (lisp-check-parens :path path :offset (length prefix))))
        (ok (equal "reader-error" (gethash "kind" check)))
        (ok (eql 2 (gethash "line" (gethash "position" check))))))))

(deftest script-body-diagnosis
  (let* ((prefix (format nil "#!/bin/sh ( #<~%(defun main () 1)~%"))
         (broken (concatenate 'string prefix ")")))
    (with-script (path "lisp" broken)
      (let* ((check (lisp-check-parens :path path))
             (pos (gethash "position" check)))
        (ok (equal "extra-close" (gethash "kind" check)))
        (ok (eql 3 (gethash "line" pos)))
        (ok (eql 1 (gethash "column" pos)))
        (ok (eql (length prefix) (gethash "offset" pos))))
      (flet ((verdict (source)
               (nth-value 1 (%file-unparseable-by-edit-tools-p (pathname path) source))))
        (ok (eq :delimiter (verdict broken)))
        (ok (eq :parsed (verdict prefix)))
        (ok (eq :no-forms (verdict "#!/bin/sh")))
        (ok (eq :reader-level (verdict (concatenate 'string prefix "#?custom"))))))))
