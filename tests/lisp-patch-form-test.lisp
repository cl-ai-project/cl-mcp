;;;; tests/lisp-patch-form-test.lisp

(defpackage #:cl-mcp/tests/lisp-patch-form-test
  (:use #:cl)
    (:import-from #:rove
                #:deftest
                #:testing
                #:ok
                #:ng
                #:skip)
  (:import-from #:cl-mcp/src/lisp-patch-form
                #:lisp-patch-form)
  (:import-from #:cl-mcp/src/fs
                #:fs-read-file
                #:fs-write-file)
  (:import-from #:cl-mcp/src/cst
                #:parse-top-level-forms)
  (:import-from #:bordeaux-threads
                #:make-thread
                #:join-thread
                #:thread-alive-p
                #:destroy-thread
                #:make-semaphore
                #:signal-semaphore
                #:wait-on-semaphore)
  (:import-from #:asdf
                #:system-source-directory)
  (:import-from #:uiop
                #:merge-pathnames*
                #:native-namestring
                #:ensure-directories-exist))

(in-package #:cl-mcp/tests/lisp-patch-form-test)

(setf cl-mcp/src/project-root:*project-root*
      (uiop:ensure-directory-pathname (system-source-directory :cl-mcp)))

(defun project-path (relative)
  "Return an absolute namestring under the cl-mcp project for RELATIVE."
  (native-namestring
   (merge-pathnames* relative (system-source-directory :cl-mcp))))

(defun with-temp-file (relative initial thunk)
  "Create RELATIVE file with INITIAL content, call THUNK with absolute path,
then clean up."
  (let ((abs (project-path relative)))
    (ensure-directories-exist abs)
    (fs-write-file relative initial)
    (unwind-protect
         (funcall thunk abs)
      (ignore-errors (delete-file abs)))))

(defun %directory-writable-p (dir)
  "Return T when a probe file can be created inside DIR.
Used to detect processes (e.g. root) for which chmod does not deny writes."
  (let ((probe (merge-pathnames* ".cl-mcp-write-probe"
                                 (uiop:ensure-directory-pathname dir))))
    (handler-case
        (progn
          (with-open-file (stream probe :direction :output
                                        :if-exists :supersede
                                        :if-does-not-exist :create)
            (write-char #\x stream))
          (ignore-errors (delete-file probe))
          t)
      (error () nil))))

(defun with-readonly-temp-file (relative initial thunk)
  "Create RELATIVE with INITIAL content, make it and its directory read-only,
then call THUNK with the absolute path. Permissions are restored and the
fixture removed even when THUNK signals, so a failing test cannot leave the
tree unwritable. When permissions are not enforced for this process (e.g.
running as root), THUNK is skipped instead."
  (let* ((abs (project-path relative))
         (dir (native-namestring (uiop:pathname-directory-pathname abs)))
         (dir-pre-existed (probe-file dir)))
    (ensure-directories-exist abs)
    (fs-write-file relative initial)
    (unwind-protect
         (progn
           (uiop:run-program (list "chmod" "444" abs))
           (uiop:run-program (list "chmod" "555" dir))
           (if (%directory-writable-p dir)
               (skip "filesystem permissions are not enforced for this process")
               (funcall thunk abs)))
      (ignore-errors (uiop:run-program (list "chmod" "755" dir)))
      (ignore-errors (uiop:run-program (list "chmod" "644" abs)))
      (ignore-errors (delete-file abs))
      ;; Only remove the directory when this call created it, so a caller
      ;; passing a path directly under tests/tmp cannot rmdir the shared dir.
      (unless dir-pre-existed
        (ignore-errors (uiop:delete-empty-directory dir))))))

(defun %try-load (system)
  "Attempt to load SYSTEM via Quicklisp or ASDF. Returns T on success, NIL on failure."
  (handler-case
      (cond
        ((find-package :ql)
         (funcall (find-symbol "QUICKLOAD" :ql) system :silent t)
         t)
        ((asdf:find-system system nil)
         (asdf:load-system system)
         t)
        (t nil))
    (error () nil)))

;;; ============================================================
;;; Basic operations
;;; ============================================================

(deftest lisp-patch-form-preserves-conditional-wrapper-boundaries
  (let ((prefix (format nil ";; 日本語~C~%#+(and) (progn~C~%  " #\Return #\Return))
        (suffix (format nil "~C~%  (defun neighbor () 42))~C~%" #\Return #\Return)))
    (with-temp-file "tests/tmp/patch-conditional-wrapper.lisp"
        (concatenate 'string prefix "(defun target () 42)" suffix)
      (lambda (path)
        (lisp-patch-form :file-path path :form-type "defun" :form-name "target"
                         :old-text "42" :new-text "43")
        (ok (equal (concatenate 'string prefix "(defun target () 43)" suffix)
                   (fs-read-file path)))))))

(deftest lisp-patch-form-protects-a-skipped-sibling-inside-a-wrapper
  (let ((source "#+(and) (progn #+(and) #-(and) (defun off () 0) (defun live () 1))"))
    (with-temp-file "tests/tmp/patch-skipped-sibling.lisp" source
      (lambda (path)
        (let ((failure
                (handler-case
                    (progn
                      (lisp-patch-form :file-path path :form-type "defun" :form-name "live"
                                       :old-text "0" :new-text "7")
                      nil)
                  (error (e) (princ-to-string e)))))
          (ok (and failure (search "skipped" failure)))
          (ok (equal source (fs-read-file path))))))))

(defun %fresh-patch-values (path)
  "Read the patched source without :SBCL and without any old definitions."
  (let ((*features* (remove :sbcl *features*))
        (*package* (make-package (symbol-name (gensym "PATCH-TEST-")) :use '(:cl))))
    (unwind-protect
         (progn
           (load path :verbose nil :print nil)
           (loop for name in '("TARGET" "TAIL")
                 for symbol = (find-symbol name)
                 collect (and symbol (fboundp symbol) (funcall symbol))))
      (delete-package *package*))))

(deftest patch-rejects-a-redirected-reader-conditional
  ;; #552: a successful read on the server can still hide the next definition.
  (let ((*features* (set-difference *features* '(:ccl :optional))))
    (flet ((refuse (source name old new &key wrapper (expected '(42 1)) (prefix "#+sbcl"))
             (with-temp-file "tests/tmp/patch-conditional.lisp" source
               (lambda (path)
                 (let ((before (alexandria:read-file-into-byte-vector path)))
                   (dolist (reader (if wrapper '(nil) '(nil :standard)))
                     (dolist (dry '(t nil))
                       (let ((message
                               (handler-case
                                   (progn
                                     (lisp-patch-form :file-path path :form-type "defun"
                                                      :form-name name :old-text old :new-text new
                                                      :readtable reader :dry-run dry)
                                     nil)
                                 (cl-mcp/src/lisp-patch-form::patch-operation-error (e)
                                   (princ-to-string e)))))
                         (ok (and message (search prefix message) (search "argument" message)))
                         (ok (equalp before (alexandria:read-file-into-byte-vector path))))))
                   (ok (equal expected (%fresh-patch-values path))))))))
      (let ((source (format nil "#+sbcl (defun impl () 0)~C~%~
                                 (defun target () 42)~C~%(defun tail () 1)~C~%"
                            #\Return #\Return #\Return)))
        (refuse source "impl" "#+sbcl" "#+sbcl #+sbcl")
        (dolist (prefix '("#1=#+sbcl #+sbcl" "#+sbcl #1=#+sbcl" "'#+sbcl"))
          (refuse source "impl" "#+sbcl" prefix))
        ;; A skipped definition can precede the visible one in a single READ.
        (refuse source "impl" "#+sbcl" "#-sbcl (defun skipped () 9) #+sbcl #+sbcl")
        (refuse source "impl" "#+sbcl" " #+sbcl #| gap |# #-ccl #+sbcl")
        (dolist (wrapper '("progn" "eval-when (:load-toplevel :execute)"))
          (refuse (format nil "(~A ~A)" wrapper source) "impl" "#+sbcl" "#+sbcl #+sbcl"
                  :wrapper t)))
      (refuse "#+sbcl (defun impl () 0)" "impl" "#+sbcl" "#+sbcl #+sbcl"
              :expected '(nil nil))
      (refuse "#-sbcl (defun impl () 0) (defun target () 42) (defun tail () 1)"
              "impl" "#-sbcl" "#-sbcl #-optional" :prefix "#-sbcl")
      (refuse "#+sbcl #+sbcl (defun impl () 0) (defun target () 42) (defun tail () 1)"
              "target" "(defun target" "#+sbcl (defun target" :expected '(nil 1)))))

(deftest patch-keeps-bodies-and-allows-an-explicit-stack-repair
  (with-temp-file "tests/tmp/patch-repair.lisp"
      "#+sbcl #+sbcl (defun impl () 0) (defun target () 42) (defun tail () 1)"
    (lambda (path)
      (lisp-patch-form :file-path path :form-type "defun" :form-name "impl"
                       :old-text "0" :new-text "2")
      (ok (search "(defun impl () 2)" (fs-read-file path)))
      (ok (equal '(nil 1) (%fresh-patch-values path)))
      (dolist (dry '(t nil))
        (lisp-patch-form :file-path path :form-type "defun" :form-name "impl"
                         :old-text "#+sbcl #+sbcl" :new-text "#+sbcl" :dry-run dry)
        (ok (equal (if dry '(nil 1) '(42 1)) (%fresh-patch-values path)))))))

(deftest patch-conditional-failure-rolls-back-the-batch
  (let ((source "(defun first-one () 0) #+sbcl (defun impl () 1) (defun target () 42)"))
    (with-temp-file "tests/tmp/patch-conditional-batch.lisp" source
      (lambda (path)
        (dolist (dry '(t nil))
          (let ((message
                  (handler-case
                      (progn
                        (cl-mcp/src/lisp-patch-form::lisp-patch-form-many
                         :file-path path :dry-run dry
                         :patches '((:form-type "defun" :form-name "first-one"
                                     :old-text "0" :new-text "7")
                                    (:form-type "defun" :form-name "impl"
                                     :old-text "#+sbcl" :new-text "#+sbcl #+sbcl")))
                        nil)
                    (error (e) (princ-to-string e)))))
            (ok (and message (search "Patch 2 of 2" message) (search "#+sbcl" message)))
            (ok (equal source (fs-read-file path)))))))))

(deftest patch-checks-the-children-when-targeting-the-wrapper
  (dolist (source '("(progn nil #+sbcl (defun impl () 0) (defun target () 42) (defun tail () 1))"
                    "(progn nil (progn #+sbcl (defun impl () 0) (defun target () 42)
                                  (defun tail () 1)))"))
    (with-temp-file "tests/tmp/patch-wrapper-children.lisp" source
      (lambda (path)
        (dolist (reader '(nil :standard))
          (dolist (dry '(t nil))
            (ok (rove:signals
                 (lisp-patch-form :file-path path :form-type "progn" :form-name "nil"
                                  :old-text "#+sbcl" :new-text "#+sbcl #+sbcl"
                                  :dry-run dry :readtable reader)))
            (ok (equal source (fs-read-file path)))))
        (ok (equal '(42 1) (%fresh-patch-values path)))
        (lisp-patch-form :file-path path :form-type "progn" :form-name "nil"
                         :old-text "42" :new-text "43")
        (ok (equal '(43 1) (%fresh-patch-values path)))))))

(deftest lisp-patch-form-basic
  (testing "patch replaces a sub-expression within a defun"
    (with-temp-file "tests/tmp/patch-basic.lisp"
        (format nil "(defun compute (x)~%  (+ x 1))~%")
      (lambda (path)
        (lisp-patch-form :file-path path
                         :form-type "defun"
                         :form-name "compute"
                         :old-text "(+ x 1)"
                         :new-text "(* x 2)")
        (let ((updated (fs-read-file path)))
          (ok (search "(* x 2)" updated))
          (ok (null (search "(+ x 1)" updated))))))))

(deftest lisp-patch-form-matches-literal-numeric-brackets
  (with-temp-file "tests/tmp/patch-bracket-name.lisp"
      (format nil "(defun foo () 1)~%~%(defun foo[1] () 1)~%")
    (lambda (path)
      (lisp-patch-form :file-path path :form-type "defun" :form-name "foo[1]"
                       :old-text "() 1" :new-text "() 2")
      (ok (equal (format nil "(defun foo () 1)~%~%(defun foo[1] () 2)~%")
                 (fs-read-file path))))))

(deftest lisp-patch-form-refuses-bracket-collisions-across-scopes
  (dolist (other '("(progn (defun foo () 1))" "#+(or) (defun foo () 1)"))
    (let ((source (format nil "(defun foo[0] () 1)~%~A~%" other)))
      (with-temp-file "tests/tmp/patch-bracket-collision.lisp" source
        (lambda (path)
          (flet ((patch (name)
                   (lisp-patch-form :file-path path :form-type "defun" :form-name name
                                    :old-text "() 1" :new-text "() 2")))
            (ok (handler-case (progn (patch "foo[0]") nil)
                  (error (e) (search "ambiguous" (princ-to-string e)))))
            (ok (equal source (fs-read-file path)))
            (patch "foo[00]")
            (ok (search "(defun foo[0] () 1)" (fs-read-file path)))
            (ok (search "(defun foo () 2)" (fs-read-file path)))))))))

(deftest lisp-patch-form-preserves-surrounding
  (testing "patch only modifies target form, rest of file unchanged"
    (with-temp-file "tests/tmp/patch-preserve.lisp"
        (format nil "(defun before () :keep)~%~%(defun target (x)~%  (+ x 1))~%~%(defun after () :keep)~%")
      (lambda (path)
        (lisp-patch-form :file-path path
                         :form-type "defun"
                         :form-name "target"
                         :old-text "(+ x 1)"
                         :new-text "(- x 1)")
        (let ((updated (fs-read-file path)))
          (ok (search "(- x 1)" updated))
          (ok (search "(defun before () :keep)" updated))
          (ok (search "(defun after () :keep)" updated)))))))

(deftest lisp-patch-form-multiline
  (testing "patch replaces a multi-line block within a form"
    (with-temp-file "tests/tmp/patch-multiline.lisp"
        (format nil "(defun process (data)~%  (when data~%    (print data)~%    (+ 1 2)))~%")
      (lambda (path)
        (let ((old-block (format nil "(when data~%    (print data)~%    (+ 1 2))"))
              (new-block (format nil "(when data~%    (log-info data)~%    (+ 1 2))")))
          (lisp-patch-form :file-path path
                           :form-type "defun"
                           :form-name "process"
                           :old-text old-block
                           :new-text new-block)
          (let ((updated (fs-read-file path)))
            (ok (search "(log-info data)" updated))
            (ok (null (search "(print data)" updated)))))))))

(deftest lisp-patch-form-matches-copied-lines-and-formats-only-the-replacement
  (let* ((crlf (coerce '(#\Return #\Newline) 'string))
         (before (format nil ";; retained~A(defvar *literal* \"x~%y\")~A" crlf crlf))
         (after (format nil "~A~A(defun last-one () :keep)~A" crlf crlf crlf))
         (source (format nil "~A(defun target ()~A  1)~A" before crlf after))
         (wanted (format nil "(defun target ()~A  \"x~%y\"~A  2)" crlf crlf)))
    (with-temp-file "tests/tmp/patch-line-endings.lisp" source
      (lambda (path)
        (flet ((patch (dry)
                 (lisp-patch-form :file-path path :form-type "defun" :form-name "target"
                                  :old-text (format nil "()~%  1")
                                  :new-text (format nil "()~%  \"x~%y\"~%  2")
                                  :dry-run dry)))
          (ok (string= wanted (gethash "preview" (patch t))))
          (ok (string= source (fs-read-file path)))
          (patch nil)
          (ok (string= (concatenate 'string before wanted after) (fs-read-file path))))))))

(deftest lisp-patch-form-keeps-explicit-returns-in-copied-lines
  (let* ((crlf (coerce '(#\Return #\Newline) 'string))
         (literal (format nil "\"a~Cb\"" #\Return))
         (source (format nil "(defun target ()~A  (list ~A~A        1))~A"
                         crlf literal crlf crlf)))
    (with-temp-file "tests/tmp/patch-explicit-returns.lisp" source
      (lambda (path)
        (lisp-patch-form :file-path path :form-type "defun" :form-name "target"
                         :old-text (format nil "~A~%        1" literal)
                         :new-text (format nil "~A~%        2" literal))
        (ok (string= (substitute #\2 #\1 source) (fs-read-file path)))))))

(deftest lisp-patch-form-keeps-a-character-literal-before-a-copied-line
  (let* ((prefix (format nil "(defun target () (list #\\~C" #\Return))
         (source (format nil "~A~%  :old))~%" prefix)))
    (with-temp-file "tests/tmp/patch-return-literal.lisp" source
      (lambda (path)
        (lisp-patch-form :file-path path :form-type "defun" :form-name "target"
                         :old-text (format nil "~%  :old") :new-text " :new")
        (ok (string= (format nil "~A :new))~%" prefix) (fs-read-file path)))))))

(deftest lisp-patch-form-matches-custom-reader-data-verbatim
  (let* ((name :cl-mcp-patch-test-line-ending-escape)
         (table (copy-readtable nil))
         (prefix (format nil "(defun target () (list 'pre!~C" #\Return))
         (source (format nil "~A~%  :old))~%" prefix)))
    (set-syntax-from-char #\! #\\ table)
    (named-readtables:register-readtable name table)
    (unwind-protect
         (with-temp-file "tests/tmp/patch-custom-line-ending.lisp" source
           (lambda (path)
             (lisp-patch-form :file-path path :form-type "defun" :form-name "target"
                              :readtable name :old-text (format nil "~%  :old")
                              :new-text "  :new")
             (let ((updated (fs-read-file path))
                   (*readtable* table))
               (ok (string= (format nil "~A  :new))~%" prefix) updated))
               (ok (equal (second (fourth (read-from-string source)))
                          (second (fourth (read-from-string updated))))))))
      (named-readtables:unregister-readtable name))))

(deftest lisp-patch-form-keeps-literal-returns-in-strings-and-escaped-symbols
  (dolist (template '("(defun target () \"a~C~%  old\")~%"
                      "(defun target () 'pre#|a~C~%  old|)~%"))
    (let* ((source (format nil template #\Return))
           (start (position #\Newline source))
           (expected (concatenate 'string (subseq source 0 start) "new"
                                  (subseq source (+ start (length (format nil "~%  old")))))))
      (with-temp-file "tests/tmp/patch-literal-line-endings.lisp" source
        (lambda (path)
          (lisp-patch-form :file-path path :form-type "defun" :form-name "target"
                           :old-text (format nil "~%  old") :new-text "new")
          (ok (string= expected (fs-read-file path))))))))

(deftest lisp-patch-form-reports-the-size-of-the-applied-replacement
  (let* ((crlf (coerce '(#\Return #\Newline) 'string))
         (source (format nil "(defun target ()~A  1)~A" crlf crlf)))
    (with-temp-file "tests/tmp/patch-line-ending-delta.lisp" source
      (lambda (path)
        (let* ((args (cl-mcp/src/tools/helpers:make-ht
                      "file_path" path "form_type" "defun" "form_name" "target"
                      "old_text" "1" "new_text" (format nil "1~%  2")))
               (response (cl-mcp/src/lisp-patch-form::lisp-patch-form-handler
                          (cl-mcp/src/state:make-state) 1 args))
               (payload (gethash "result" response))
               (written (fs-read-file path)))
          (ok (= (gethash "bytes" payload) (length written)))
          (ok (= (gethash "delta" payload) (- (length written) (length source)))))))))

(deftest lisp-patch-form-refuses-an-ambiguous-copied-line-ending
  (let* ((crlf (coerce '(#\Return #\Newline) 'string))
         (source (format nil "(defun target ()~A  (x~A y)~A  (x~% y))~A"
                         crlf crlf crlf crlf)))
    (with-temp-file "tests/tmp/patch-ambiguous-lines.lisp" source
      (lambda (path)
        (let ((message (handler-case
                           (progn
                             (lisp-patch-form :file-path path :form-type "defun"
                                              :form-name "target" :old-text (format nil "x~% y")
                                              :new-text "z")
                             nil)
                         (error (e) (princ-to-string e)))))
          (ok (and message (search "matches 2 times" message)))
          (ok (string= source (fs-read-file path))))))))

;;; ============================================================
;;; Error handling
;;; ============================================================

(deftest lisp-patch-form-not-found-error
  (testing "patch signals error when old_text is not in the form"
    (with-temp-file "tests/tmp/patch-not-found.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (ok (handler-case
                  (progn
                    (lisp-patch-form :file-path path
                                     :form-type "defun"
                                     :form-name "target"
                                     :old-text "nonexistent text"
                                     :new-text "replacement")
                    nil)
                (error (e)
                  (setf err-msg (princ-to-string e))
                  t)))
          (ok (search "old_text not found" err-msg))
          (ok (search "whitespace-sensitive" err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-multiple-matches-error
  (testing "patch signals error when old_text matches multiple times"
    (with-temp-file "tests/tmp/patch-multi-match.lisp"
        (format nil "(defun target (x)~%  (+ (abs x) (abs x) (abs x)))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (ok (handler-case
                  (progn
                    (lisp-patch-form :file-path path
                                     :form-type "defun"
                                     :form-name "target"
                                     :old-text "(abs x)"
                                     :new-text "(abs y)")
                    nil)
                (error (e)
                  (setf err-msg (princ-to-string e))
                  t)))
          (ok (search "3 times" err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-breaks-structure
  (testing "patch that breaks form structure signals error, no changes written"
    (with-temp-file "tests/tmp/patch-breaks-structure.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (ok (handler-case
                  (progn
                    ;; Remove a closing paren, breaking the form
                    (lisp-patch-form :file-path path
                                     :form-type "defun"
                                     :form-name "target"
                                     :old-text "(+ x 1))"
                                     :new-text "(+ x 1)")
                    nil)
                (error (e)
                  (setf err-msg (princ-to-string e))
                  t)))
          (ok (or (search "invalid Lisp" err-msg)
                  (search "fewer \")\"" err-msg)))
          (ok (search "No changes were written" err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-unrepairable-structure
  (testing "patch that completely destroys form structure gives clear error"
    (with-temp-file "tests/tmp/patch-unrepairable.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (ok (handler-case
                  (progn
                    (lisp-patch-form :file-path path
                                     :form-type "defun"
                                     :form-name "target"
                                     :old-text "(defun target (x)"
                                     :new-text "completely broken ((( stuff")
                    nil)
                (error (e)
                  (setf err-msg (princ-to-string e))
                  t)))
          (ok (or (search "invalid Lisp" err-msg)
                  (search "trailing content" err-msg)
                  (search "malformed form text" err-msg)
                  (search "fewer \")\"" err-msg))
              "error message should describe the structural problem")
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-empty-old-text-error
  (testing "patch with empty old_text signals error immediately"
    (with-temp-file "tests/tmp/patch-empty-old-text.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (ok (handler-case
                  (progn
                    (lisp-patch-form :file-path path
                                     :form-type "defun"
                                     :form-name "target"
                                     :old-text ""
                                     :new-text "replacement")
                    nil)
                (error (e)
                  (setf err-msg (princ-to-string e))
                  t)))
          (ok (search "old_text must not be empty" err-msg))
          (ok (string= before (fs-read-file path))))))))

;;; ============================================================
;;; Dry-run
;;; ============================================================

(deftest lisp-patch-form-dry-run
  (testing "patch dry-run returns preview without modifying file"
    (with-temp-file "tests/tmp/patch-dry-run.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (result (lisp-patch-form :file-path path
                                       :form-type "defun"
                                       :form-name "target"
                                       :old-text "(+ x 1)"
                                       :new-text "(* x 2)"
                                       :dry-run t)))
          (ok (hash-table-p result))
          (ok (gethash "would_change" result))
          (ok (search "(+ x 1)" (gethash "original" result)))
          (ok (search "(* x 2)" (gethash "preview" result)))
          (ok (string= "patch" (gethash "operation" result)))
          (ok (string= before (fs-read-file path))))))))

;;; ============================================================
;;; Defmethod matching
;;; ============================================================

(deftest lisp-patch-form-defmethod
  (testing "patch works with defmethod form matching"
    (let ((initial (concatenate 'string
                    "(defmethod render ((w widget) stream)" (string #\Newline)
                    "  (format stream \"<~A>\" (name w)))" (string #\Newline))))
      (with-temp-file "tests/tmp/patch-defmethod.lisp"
          initial
        (lambda (path)
          (lisp-patch-form :file-path path
                           :form-type "defmethod"
                           :form-name "render ((w widget) stream)"
                           :old-text "(name w)"
                           :new-text "(widget-name w)")
          (let ((updated (fs-read-file path)))
            (ok (search "(widget-name w)" updated))
            (ok (null (search "(name w)" updated)))))))))

(deftest lisp-patch-form-discovers-separate-package-definition-for-local-nicknames
  (testing "patch works when package local nicknames are defined in a separate file"
    (let* ((pkg-name "CL-MCP-TMP-LN-PATCH-USER")
           (target-name "CL-MCP-TMP-LN-PATCH-TARGET")
           (defs-relative "tests/tmp/patch-form-local-nicknames-package.lisp")
           (source-relative "tests/tmp/patch-form-local-nicknames-source.lisp")
           (defs-path (project-path defs-relative))
           (source-path (project-path source-relative))
           (defs-content
             (format nil
                     "(defpackage #:~A~%  (:use #:cl)~%  (:local-nicknames (#:ad #:~A)))~%"
                     pkg-name target-name))
           (source-content
             (format nil
                     "(in-package #:~A)~%~%~
(defun make-thing ()~%  (ad:make-dual 1.0 0.0))~%~%~
(defun other-thing ()~%  (ad:make-dual 2.0 1.0))~%"
                     pkg-name)))
      (when (find-package pkg-name)
        (delete-package pkg-name))
      (when (find-package target-name)
        (delete-package target-name))
      (ensure-directories-exist defs-path)
      (fs-write-file defs-relative defs-content)
      (fs-write-file source-relative source-content)
      (unwind-protect
           (progn
             (ok (null (find-package pkg-name))
                 "user package is not preloaded in parent")
             (ok (null (find-package target-name))
                 "nickname target package is not preloaded in parent")
             (lisp-patch-form :file-path source-path
                              :form-type "defun"
                              :form-name "make-thing"
                              :old-text "(ad:make-dual 1.0 0.0)"
                              :new-text "(ad:make-dual 88.0 0.0)")
             (let ((updated (fs-read-file source-path)))
               (ok (search "88.0" updated))
               (ok (search "other-thing" updated)))
             (ok (null (find-package pkg-name))
                 "synthesized user package is cleaned up")
             (ok (null (find-package target-name))
                 "synthesized target package is cleaned up"))
        (ignore-errors (delete-file defs-path))
        (ignore-errors (delete-file source-path))))))

;;; ============================================================
;;; Edge cases
;;; ============================================================

(deftest lisp-patch-form-changes-form-name
  (testing "patch can rename the function (matching happens before patch)"
    (with-temp-file "tests/tmp/patch-rename.lisp"
        (format nil "(defun my-func (x)~%  (+ x 1))~%")
      (lambda (path)
        (lisp-patch-form :file-path path
                         :form-type "defun"
                         :form-name "my-func"
                         :old-text "my-func"
                         :new-text "my-func-v2")
        (let ((updated (fs-read-file path)))
          (ok (search "my-func-v2" updated))
          ;; The original name should only appear as part of the new name
          (ok (null (search "(defun my-func " updated))))))))

(deftest lisp-patch-form-no-op
  (testing "patch with old_text == new_text reports would_change as false"
    (with-temp-file "tests/tmp/patch-no-op.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (result (lisp-patch-form :file-path path
                                       :form-type "defun"
                                       :form-name "target"
                                       :old-text "(+ x 1)"
                                       :new-text "(+ x 1)"
                                       :dry-run t)))
          (ok (hash-table-p result))
          (ok (null (gethash "would_change" result))
              "would_change should be nil for no-op")
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-no-op-non-dry-run
  (testing "patch with old_text == new_text does not write file"
    (with-temp-file "tests/tmp/patch-no-op-nodry.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let ((before (fs-read-file path)))
          (multiple-value-bind (updated changed-p)
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "(+ x 1)"
                               :new-text "(+ x 1)")
            (ok (stringp updated))
            (ok (null changed-p) "changed-p should be nil for no-op")
            (ok (string= before (fs-read-file path))
                "file should not have been rewritten")))))))

(deftest lisp-patch-form-old-text-in-string-literal
  (testing "patch matches old_text in code when it also appears in a string"
    (with-temp-file "tests/tmp/patch-string-literal.lisp"
        (format nil "(defun target ()~%  (error \"call (+ x 1) here\")~%  (+ x 1))~%")
      (lambda (path)
        ;; "(+ x 1)" appears twice: in the string and in code
        ;; Provide enough context to uniquely match the code occurrence
        (lisp-patch-form :file-path path
                         :form-type "defun"
                         :form-name "target"
                         :old-text (format nil "  (+ x 1))")
                         :new-text (format nil "  (* x 2))"))
        (let ((updated (fs-read-file path)))
          (ok (search "(* x 2)" updated))
          ;; String literal should be preserved
          (ok (search "\"call (+ x 1) here\"" updated)))))))

;;; ============================================================
;;; Readtable support
;;; ============================================================

(deftest lisp-patch-form-auto-detected-readtable
  (testing "patch validates modified form using auto-detected readtable from in-readtable"
    (handler-case
        (progn
          (unless (%try-load :cl-interpol) (error "not available"))
          (with-temp-file "tests/tmp/patch-auto-readtable.lisp"
              (format nil
                      "(in-package :cl-user)~%(named-readtables:in-readtable :interpol-syntax)~%~%(defun greet (name)~%  #?\"Hello, ${name}!\")~%")
            (lambda (path)
              ;; Patch without explicit readtable parameter - should auto-detect
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "greet"
                               :old-text "Hello"
                               :new-text "Hi")
              (let ((updated (fs-read-file path)))
                (ok (search "#?\"Hi, ${name}!\"" updated))
                (ok (null (search "Hello" updated)))))))
      (error ()
        (skip "cl-interpol not available")))))

;;; ============================================================
;;; Schema validation
;;; ============================================================

(deftest lisp-patch-form-schema-validates
  (testing "inputSchema has correct required fields and no structural/edit params"
    (let* ((descriptor (cl-mcp/src/lisp-patch-form::lisp-patch-form-descriptor))
           (schema (gethash "inputSchema" descriptor)))
      (ok (string= "object" (gethash "type" schema))
          "inputSchema should be a top-level object schema")
      ;; Required fields
      (let ((required (gethash "required" schema)))
        (ok (find "file_path" required :test #'string=)
            "file_path should be required")
        ;; Issue #326: either these four or patches, so the handler checks
        ;; them rather than the schema.
        (dolist (name '("form_type" "form_name" "old_text" "new_text"))
          (ok (null (find name required :test #'string=))
              (format nil "~A is not schema-required (patches may replace it)" name)))
        (let ((patches (gethash "patches" (gethash "properties" schema))))
          (ok (equal "array" (gethash "type" patches)))
          (ok (equal "object" (gethash "type" (gethash "items" patches))))))
      ;; Should NOT have structural operation params
      (let ((properties (gethash "properties" schema)))
        (ok (null (gethash "content" properties))
            "content property should not exist")
        (ok (null (gethash "operation" properties))
            "operation property should not exist")
        (ok (null (gethash "normalize_blank_lines" properties))
            "normalize_blank_lines property should not exist")
        ;; Should have patch-specific params
        (ok (gethash "old_text" properties)
            "old_text property should exist")
        (ok (gethash "new_text" properties)
            "new_text property should exist")
        (ok (gethash "dry_run" properties)
            "dry_run property should exist")
        (ok (gethash "readtable" properties)
            "readtable property should exist")))))

;;; ============================================================
;;; Handler integration
;;; ============================================================

(deftest lisp-patch-form-handler-returns-tool-error
  (testing "handler returns isError for patch operational errors, not -32603"
    (with-temp-file "tests/tmp/patch-handler-tool-error.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let* ((state (cl-mcp/src/state:make-state))
               (_ (setf (cl-mcp/src/state:protocol-version state) "2025-11-25"))
               (handler #'cl-mcp/src/lisp-patch-form::lisp-patch-form-handler)
               (args (cl-mcp/src/tools/helpers:make-ht
                      "file_path" path
                      "form_type" "defun"
                      "form_name" "target"
                      "old_text" "nonexistent text"
                      "new_text" "replacement")))
          (declare (ignore _))
          ;; old_text not found → should be tool-error, not -32603
          (let* ((response (funcall handler state "test-patch-1" args))
                 (result-obj (gethash "result" response))
                 (is-error (and result-obj (gethash "isError" result-obj)))
                 (content (and result-obj (gethash "content" result-obj)))
                 (text (and content (> (length content) 0)
                            (gethash "text" (aref content 0)))))
            ;; Should NOT be an rpc error (-32603)
            (ng (gethash "error" response)
                "patch old_text-not-found should not produce rpc error -32603")
            ;; Should have result with isError
            (ok result-obj "response should have result field")
            (ok is-error "result should have isError = true")
            (ok (and text (search "old_text not found" text))
                "error message should mention old_text not found")))))))

(deftest lisp-patch-form-old-protocol-returns-32602
  (testing "old protocol: old_text not found returns -32602 not -32603"
    (with-temp-file "tests/tmp/patch-old-proto-notfound.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let ((state (cl-mcp/src/state:make-state))
               (handler #'cl-mcp/src/lisp-patch-form::lisp-patch-form-handler)
               (args (cl-mcp/src/tools/helpers:make-ht
                      "file_path" path
                      "form_type" "defun"
                      "form_name" "target"
                      "old_text" "nonexistent text"
                      "new_text" "replacement")))
          (let* ((response (funcall handler state "test-old-1" args))
                 (err (gethash "error" response)))
            (ok err "old protocol should produce rpc error")
            (ok (eql -32602 (gethash "code" err))
                "error code should be -32602 not -32603")
            (ok (search "old_text not found" (gethash "message" err))
                "error message should mention old_text not found"))))))
  (testing "old protocol: empty old_text returns -32602 not -32603"
    (with-temp-file "tests/tmp/patch-old-proto-empty.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let ((state (cl-mcp/src/state:make-state))
               (handler #'cl-mcp/src/lisp-patch-form::lisp-patch-form-handler)
               (args (cl-mcp/src/tools/helpers:make-ht
                      "file_path" path
                      "form_type" "defun"
                      "form_name" "target"
                      "old_text" ""
                      "new_text" "replacement")))
          (let* ((response (funcall handler state "test-old-2" args))
                 (err (gethash "error" response)))
            (ok err "old protocol should produce rpc error for empty old_text")
            (ok (eql -32602 (gethash "code" err))
                "error code should be -32602 not -32603")))))))

(deftest lisp-patch-form-handler-form-not-found-tool-error
  (testing "form not found at 2025-11-25 returns isError, not an internal error"
    (with-temp-file "tests/tmp/patch-handler-form-not-found.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let ((state (cl-mcp/src/state:make-state))
              (handler #'cl-mcp/src/lisp-patch-form::lisp-patch-form-handler)
              (args (cl-mcp/src/tools/helpers:make-ht
                     "file_path" path
                     "form_type" "defun"
                     "form_name" "no-such-form-xyzzy"
                     "old_text" "(+ x 1)"
                     "new_text" "(* x 2)")))
          (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
          (let* ((response (funcall handler state "test-nf-1" args))
                 (result-obj (gethash "result" response))
                 (content (and result-obj (gethash "content" result-obj)))
                 (text (and content (> (length content) 0)
                            (gethash "text" (aref content 0)))))
            (ng (gethash "error" response)
                "form-not-found at 2025-11-25 should not produce an rpc error")
            (ok result-obj "response should have result field")
            (ok (and result-obj (gethash "isError" result-obj))
                "result should have isError = true")
            (ok (and text (search "not found" text))
                "message should say the form was not found")
            (ok (and text (null (search "Internal error during" text)))
                "message must not carry an internal-error prefix")))))))

(deftest lisp-patch-form-handler-form-not-found-legacy-protocol
  (testing "form not found on a legacy protocol returns -32603, as lisp-edit-form does"
    (with-temp-file "tests/tmp/patch-handler-form-not-found-legacy.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let ((state (cl-mcp/src/state:make-state))
              (handler #'cl-mcp/src/lisp-patch-form::lisp-patch-form-handler)
              (args (cl-mcp/src/tools/helpers:make-ht
                     "file_path" path
                     "form_type" "defun"
                     "form_name" "no-such-form-xyzzy"
                     "old_text" "(+ x 1)"
                     "new_text" "(* x 2)")))
          (setf (cl-mcp/src/state:protocol-version state) "2025-06-18")
          (let* ((response (funcall handler state "test-nf-2" args))
                 (err (gethash "error" response))
                 (message (and err (gethash "message" err))))
            (ok err "legacy protocol should produce an rpc error")
            (ok (eql -32603 (gethash "code" err))
                "form-not-found is an internal error, not invalid params")
            (ok (and message (search "not found" message))
                "message should say the form was not found")
            (ok (and message (null (search "Internal error during" message)))
                "message must not carry an internal-error prefix")))))))

(deftest lisp-patch-form-handler-post-prologue-failure-tool-error
  (testing "unwritable target at 2025-11-25 returns isError without an internal-error prefix"
    (with-readonly-temp-file "tests/tmp/patch-readonly/target.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let ((state (cl-mcp/src/state:make-state))
              (handler #'cl-mcp/src/lisp-patch-form::lisp-patch-form-handler)
              (args (cl-mcp/src/tools/helpers:make-ht
                     "file_path" path
                     "form_type" "defun"
                     "form_name" "target"
                     "old_text" "(+ x 1)"
                     "new_text" "(* x 2)")))
          (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
          (let* ((response (funcall handler state "test-pp-1" args))
                 (result-obj (gethash "result" response))
                 (content (and result-obj (gethash "content" result-obj)))
                 (text (and content (> (length content) 0)
                            (gethash "text" (aref content 0)))))
            (ng (gethash "error" response)
                "post-prologue failure at 2025-11-25 should not produce an rpc error")
            (ok result-obj "response should have result field")
            (ok (and result-obj (gethash "isError" result-obj))
                "result should have isError = true")
            (ok (and text (null (search "Internal error during" text)))
                "message must not carry an internal-error prefix")
            ;; Deliberately not asserting on the errno text: that comes from
            ;; glibc strerror and is localized by LC_MESSAGES. Assert on the
            ;; fixture path instead, which is ours and locale-stable.
            (ok (and text (search "patch-readonly" text))
                "message should name the file that could not be written")))))))

(deftest lisp-patch-form-handler-post-prologue-failure-legacy-protocol
  (testing "unwritable target on a legacy protocol returns a bare -32603"
    (with-readonly-temp-file "tests/tmp/patch-readonly-legacy/target.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let ((state (cl-mcp/src/state:make-state))
              (handler #'cl-mcp/src/lisp-patch-form::lisp-patch-form-handler)
              (args (cl-mcp/src/tools/helpers:make-ht
                     "file_path" path
                     "form_type" "defun"
                     "form_name" "target"
                     "old_text" "(+ x 1)"
                     "new_text" "(* x 2)")))
          (setf (cl-mcp/src/state:protocol-version state) "2025-06-18")
          (let* ((response (funcall handler state "test-pp-2" args))
                 (err (gethash "error" response))
                 (message (and err (gethash "message" err))))
            (ok err "legacy protocol should produce an rpc error")
            (ok (eql -32603 (gethash "code" err))
                "post-prologue failure is an internal error")
            (ok (and message (null (search "Internal error during" message)))
                "message must not carry an internal-error prefix")
            (ok (and message (search "patch-readonly-legacy" message))
                "message should name the file that could not be written")))))))

(deftest lisp-patch-form-depth-mismatch-fewer-closes
  (testing "new_text missing a ) breaks the form, so the depth message is reported"
    (with-temp-file "tests/tmp/patch-depth-fewer.lisp"
        (format nil "(defun target (x)~%  (if (> x 0)~%      (print x)~%      nil))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "(print x)"
                               :new-text "(print x")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg)
          (ok (search "new_text closes 1 fewer \")\" than old_text" err-msg))
          (ok (search "(old_text: 1 open / 1 close, new_text: 1 open / 0 close)" err-msg))
          (ok (search "The patch would leave the form unclosed." err-msg))
          (ok (search "Add 1 \")\" to new_text, or remove 1 \"(\"." err-msg))
          (ok (search "No changes were written to disk." err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-depth-mismatch-more-closes
  (testing "new_text with an extra ) fails to parse and gets the opposite advice"
    (with-temp-file "tests/tmp/patch-depth-more.lisp"
        (format nil "(defun target (x)~%  (if (> x 0)~%      (print x)~%      nil))~%")
      (lambda (path)
        (let ((err-msg nil))
          (handler-case
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "(print x)"
                               :new-text "(print x))")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok (search "new_text closes 1 more \")\" than old_text" err-msg))
          (ok (search "The patch would add an extra closing parenthesis." err-msg))
          (ok (search "Remove 1 \")\" from new_text, or add 1 \"(\"." err-msg)))))))

(deftest lisp-patch-form-depth-reason-respects-string-context
  (testing "a ) inside a string is not code, so an unrelated reader error is not blamed on depth"
    (with-temp-file "tests/tmp/patch-string-context.lisp"
        (format nil "(defun target ()~%  \"a)\")~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "a)"
                               :new-text "b\" #?")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg "the #? dispatch is invalid, so the patch must fail")
          (ok (null (search "fewer \")\"" err-msg))
              "no false net-parenthesis message")
          (ok (search "No changes were written to disk." err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-depth-reason-requires-matching-boundary-state
  (testing "new_text that opens a string past the replacement does not get a depth message"
    (with-temp-file "tests/tmp/patch-boundary-state.lisp"
        (format nil "(defun target ()~%  (foo))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              ;; (foo -> "( leaves an unterminated string that swallows the
              ;; unchanged suffix; the failure is the string, not the parens.
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "(foo"
                               :new-text "\"(")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg "the patch must fail")
          (ok (null (search "more \")\"" err-msg))
              "no manufactured net-parenthesis message")
          (ok (null (search "fewer \")\"" err-msg)))
          (ok (search "No changes were written to disk." err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-depth-reason-sees-pending-string-escape
  (testing "a trailing backslash inside the new string swallows the suffix quote"
    (with-temp-file "tests/tmp/patch-boundary-escape.lisp"
        (format nil "(defun target ()~%  (foo \"x\"))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              ;; (foo "x -> "(\ : both ends are inside a string, but the new
              ;; one has an escape pending that eats the following quote.
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "(foo \"x"
                               :new-text "\"(\\")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg "the patch must fail")
          (ok (null (search "more \")\"" err-msg))
              "no manufactured net-parenthesis message")
          (ok (search "No changes were written to disk." err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-depth-reason-sees-pending-code-escape
  (testing "new_text ending in a code escape that eats the suffix ) gets no depth message"
    (with-temp-file "tests/tmp/patch-boundary-code-escape.lisp"
        (format nil "(defun target ()~%  foo)~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              ;; foo -> (\ : the backslash escapes the original ), so adding
              ;; one ) to new_text would be escaped too and not repair it.
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "foo"
                               :new-text "(\\")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg "the patch must fail")
          (ok (null (search "fewer \")\"" err-msg))
              "no manufactured net-parenthesis message")
          (ok (search "No changes were written to disk." err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-depth-reason-sees-cut-off-character-literal
  (testing "new_text ending in #\\ turns the suffix ) into a character literal"
    (with-temp-file "tests/tmp/patch-boundary-char-literal.lisp"
        (format nil "(defun target ()~%  foo)~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "foo"
                               :new-text "(#\\")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg "the patch must fail")
          (ok (null (search "fewer \")\"" err-msg))
              "no manufactured net-parenthesis message")
          (ok (search "No changes were written to disk." err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-depth-reason-suppressed-under-custom-readtable
  (testing "with an in-readtable declaration that changes the syntax, no net-parenthesis message"
    (if (%try-load "named-readtables")
        (let ((rt (funcall (find-symbol "MAKE-READTABLE" "NAMED-READTABLES")
                           :cl-mcp-test-patch-depth-syntax :merge '(:standard))))
          (set-dispatch-macro-character
           #\# #\?
           (lambda (s c n) (declare (ignore c n)) (read-line s nil ""))
           rt)
          (unwind-protect
               (with-temp-file "tests/tmp/patch-custom-readtable-depth.lisp"
                   (format nil "(named-readtables:in-readtable ~
                                :cl-mcp-test-patch-depth-syntax)~%~
                                (defun target (x)~%  (print x))~%")
                 (lambda (path)
                   (let ((before (fs-read-file path))
                         (err-msg nil))
                     (handler-case
                         (lisp-patch-form :file-path path
                                          :form-type "defun"
                                          :form-name "target"
                                          :old-text "(print x)"
                                          :new-text "(print x")
                       (error (e) (setf err-msg (princ-to-string e))))
                     (ok err-msg "the patch must still fail")
                     (ok (null (search "fewer \")\"" err-msg))
                         "standard lexical rules are not trusted under a custom readtable")
                     (ok (search "No changes were written to disk." err-msg))
                     (ok (string= before (fs-read-file path))))))
            (funcall (find-symbol "UNREGISTER-READTABLE" "NAMED-READTABLES")
                     :cl-mcp-test-patch-depth-syntax)))
        (rove:skip "named-readtables not available")))
  (testing "an in-readtable :standard declaration keeps the net-parenthesis message"
    (with-temp-file "tests/tmp/patch-standard-readtable-depth.lisp"
        (format nil "(in-readtable :standard)~%(defun target (x)~%  (print x))~%")
      (lambda (path)
        (let ((err-msg nil))
          (handler-case
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "(print x)"
                               :new-text "(print x")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok (and err-msg (search "fewer \")\"" err-msg))
              ":standard reads standard syntax, so the depth message applies"))))))

(deftest lisp-patch-form-diagnosis-suppressed-under-custom-readtable
  (testing "with an in-readtable that changes the syntax, a parse failure keeps the reader's message"
    (if (%try-load "named-readtables")
        (let ((rt (funcall (find-symbol "MAKE-READTABLE" "NAMED-READTABLES")
                           :cl-mcp-test-patch-diag-syntax :merge '(:standard))))
          (set-dispatch-macro-character
           #\# #\?
           (lambda (s c n) (declare (ignore c n)) (read-line s nil ""))
           rt)
          (unwind-protect
               (with-temp-file "tests/tmp/patch-custom-readtable-diagnosis.lisp"
                   (format nil "(named-readtables:in-readtable ~
                                :cl-mcp-test-patch-diag-syntax)~%~
                                (defun target ()~%  1)~%")
                 (lambda (path)
                   (let ((before (fs-read-file path))
                         (err-msg nil))
                     (handler-case
                         ;; #. is disabled, so the reader fails; the standard
                         ;; delimiter scan must not replace that with a
                         ;; bracket diagnosis.
                         (lisp-patch-form :file-path path
                                          :form-type "defun"
                                          :form-name "target"
                                          :old-text "1"
                                          :new-text "#.(+ 1 1) [(]")
                       (error (e) (setf err-msg (princ-to-string e))))
                     (ok err-msg "the patch must fail")
                     (ok (search "invalid Lisp" err-msg))
                     (ok (null (search "Unbalanced parentheses" err-msg))
                         "no standard-syntax diagnosis under a custom readtable")
                     (ok (search "No changes were written to disk." err-msg))
                     (ok (string= before (fs-read-file path))))))
            (funcall (find-symbol "UNREGISTER-READTABLE" "NAMED-READTABLES")
                     :cl-mcp-test-patch-diag-syntax)))
        (rove:skip "named-readtables not available"))))

(deftest lisp-patch-form-ambiguous-bracket-keeps-reader-error
  (testing "a [ in a symbol plus a real reader error reports both, not only the hedge"
    (with-temp-file "tests/tmp/patch-ambiguous-bracket.lisp"
        (format nil "(defun target ()~%  1)~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "1"
                               :new-text "foo[ #?")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg "the patch must fail")
          (ok (search "false positive" err-msg) "the bracket diagnosis is hedged")
          (ok (search "The reader itself reported" err-msg) "the reader error is kept")
          (ok (search "No changes were written to disk." err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-ambiguous-closing-bracket-keeps-reader-error
  (testing "a symbol ending in ] plus a real reader error keeps the reader error too"
    (with-temp-file "tests/tmp/patch-ambiguous-closing-bracket.lisp"
        (format nil "(defun target ()~%  1)~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "1"
                               :new-text "foo] #?")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg "the patch must fail")
          (ok (search "The reader itself reported" err-msg) "the reader error is kept")
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-depth-reason-ignores-parens-in-multiple-escape
  (testing "a ( inside a |...| symbol does not manufacture a net-parenthesis message"
    (with-temp-file "tests/tmp/patch-multiple-escape.lisp"
        (format nil "(defun target ()~%  (list 1))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "(list 1)"
                               :new-text "(list '|a(b| #?)")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg "the #? dispatch is invalid, so the patch must fail")
          (ok (null (search "fewer \")\"" err-msg))
              "new_text is balanced; the ( is symbol text")
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-bracket-typo-beats-depth-message
  (testing "a ] typed for ) is reported as the typo, not as a missing )"
    (with-temp-file "tests/tmp/patch-bracket-typo.lisp"
        (format nil "(defun target ()~%  (list 1 2))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "(list 1 2)"
                               :new-text "(list 1 2]")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg "the patch must fail")
          (ok (null (search "fewer \")\"" err-msg))
              "no net-count instruction that would write (list 1 2])")
          (ok (search "found \"]\"" err-msg) "the ] is named")
          (ok (search "replace it with \")\"" err-msg))
          (ok (search (concatenate 'string "The reader itself reported: While reading list, "
                                   "expected the character ) when input ended")
                      err-msg)
              "the reader's own words are kept for the ambiguous bracket")
          (ok (null (search "invalid Lisp" err-msg
                            :start2 (1+ (search "invalid Lisp" err-msg))))
              "the framing sentence appears once, not inside the reader text too")
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-trailing-content-with-bracket-attributes-nothing-to-the-reader
  (testing "a trailing-content failure on an ambiguous bracket keeps cl-mcp's words as its own"
    (with-temp-file "tests/tmp/patch-bracket-trailing.lisp"
        (format nil "(defun t1 (x)~%  (list x))~%")
      (lambda (path)
        (let ((err-msg nil))
          (handler-case
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "t1"
                               :old-text "(list x)"
                               :new-text "(list x]))")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg "the patch must fail")
          (ok (null (search "The reader itself reported" err-msg))
              "no sentence of cl-mcp's own is attributed to the reader")
          (ok (null (search "disk.." err-msg)) "the closing sentence appears once")
          (ok (search "No changes were written to disk." err-msg)))))))

(deftest lisp-patch-form-warns-about-a-bracket-that-still-reads
  (testing "a ] typed for ) that leaves the form readable is written but flagged"
    (with-temp-file "tests/tmp/patch-bracket-reads.lisp"
        (format nil "(defun t1 (x)~%  (list x))~%")
      (lambda (path)
        (multiple-value-bind (updated changed-p warning)
            (lisp-patch-form :file-path path
                             :form-type "defun"
                             :form-name "t1"
                             :old-text "(list x)"
                             :new-text "(list x])")
          (declare (ignore updated))
          (ok changed-p "the form reads, so the patch is applied")
          (ok (search "(list x])" (fs-read-file path)))
          (ok (and warning (search "\"]\"" warning))
              "the warning names the bracket the scan tripped over")))))
  (testing "an unmatched [ opener is a symbol character and carries no warning"
    (with-temp-file "tests/tmp/patch-bracket-opener.lisp"
        (format nil "(defun t1 (x)~%  (list x))~%")
      (lambda (path)
        (multiple-value-bind (updated changed-p warning)
            (lisp-patch-form :file-path path
                             :form-type "defun"
                             :form-name "t1"
                             :old-text "(list x)"
                             :new-text "(list a[b x)")
          (declare (ignore updated))
          (ok changed-p)
          (ng warning "nothing on the found side, so nothing to flag")))))
  (testing "a clean patch carries no warning"
    (with-temp-file "tests/tmp/patch-bracket-clean.lisp"
        (format nil "(defun t1 (x)~%  (list x))~%")
      (lambda (path)
        (multiple-value-bind (updated changed-p warning)
            (lisp-patch-form :file-path path
                             :form-type "defun"
                             :form-name "t1"
                             :old-text "(list x)"
                             :new-text "(list x x)")
          (declare (ignore updated))
          (ok changed-p)
          (ng warning))))))

(deftest lisp-patch-form-depth-reason-compares-block-comment-depth
  (testing "boundaries inside block comments at different nesting depths do not match"
    (with-temp-file "tests/tmp/patch-boundary-block-depth.lisp"
        (format nil "(defun target ()~%  (foo #| c |#))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              ;; (foo #| -> ((#| #| : the suffix's |# now closes only the
              ;; inner comment, so the outer one swallows the closing parens.
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "(foo #|"
                               :new-text "((#| #|")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg "the patch must fail")
          (ok (null (search "fewer \")\"" err-msg))
              "no manufactured net-parenthesis message")
          (ok (search "No changes were written to disk." err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-depth-reason-pending-constructs-at-boundary
  (flet ((patch-error (relative initial old new)
           (with-temp-file relative initial
             (lambda (path)
               (let ((before (fs-read-file path))
                     (err-msg nil))
                 (handler-case
                     (lisp-patch-form :file-path path
                                      :form-type "defun"
                                      :form-name "target"
                                      :old-text old
                                      :new-text new)
                   (error (e) (setf err-msg (princ-to-string e))))
                 (ok err-msg "the patch must fail")
                 (ok (null (search "fewer \")\"" err-msg))
                     "no manufactured net-parenthesis message")
                 (ok (search "No changes were written to disk." err-msg))
                 (ok (string= before (fs-read-file path))))))))
    (testing "new_text ending with | inside a block comment whose |# needs the suffix"
      (patch-error "tests/tmp/patch-boundary-block-close.lisp"
                   (format nil "(defun target ()~%  foo #\\))~%")
                   "foo " "(#|x|"))
    (testing "new_text ending with a quote prefix that needs a following form"
      (patch-error "tests/tmp/patch-boundary-quote.lisp"
                   (format nil "(defun target ()~%  foo)~%")
                   "foo" "('"))))

(deftest lisp-patch-form-depth-reason-never-trusts-pending-boundaries
  (testing "two pending boundaries of different kinds do not count as matching"
    (with-temp-file "tests/tmp/patch-boundary-pending-kinds.lisp"
        (format nil "(defun target ()~%  foo #|x|#)~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              ;; old ends with | (closes the comment with the suffix #),
              ;; new ends with # (does not): both :pending, not equivalent.
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "foo #|x|"
                               :new-text "(foo #|x#")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg "the patch must fail")
          (ok (null (search "fewer \")\"" err-msg))
              "no manufactured net-parenthesis message")
          (ok (search "No changes were written to disk." err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-depth-check-ignores-strings-and-char-literals
  (testing "parens inside strings and #\\( do not trip the depth check"
    (with-temp-file "tests/tmp/patch-depth-strings.lisp"
        (format nil "(defun target ()~%  (list 1))~%")
      (lambda (path)
        (lisp-patch-form :file-path path
                         :form-type "defun"
                         :form-name "target"
                         :old-text "(list 1)"
                         :new-text "(list \")\" #\\( 1)")
        (ok (search "(list \")\" #\\( 1)" (fs-read-file path)))))))

(deftest lisp-patch-form-depth-mismatch-inside-docstring-is-allowed
  (testing "an unbalanced paren added inside a docstring still parses, so it is applied"
    (with-temp-file "tests/tmp/patch-depth-docstring.lisp"
        (format nil "(defun target (x)~%  \"Return (1-based index.\"~%  x)~%")
      (lambda (path)
        (lisp-patch-form :file-path path
                         :form-type "defun"
                         :form-name "target"
                         :old-text "(1-based index."
                         :new-text "(1-based index.)")
        (ok (search "(1-based index.)\"" (fs-read-file path)))))))

(deftest lisp-patch-form-empty-old-text-is-an-argument-error
  (testing "an empty old_text reports the argument problem, not a depth message"
    (with-temp-file "tests/tmp/patch-empty-old-text.lisp"
        (format nil "(defun target (x)~%  x)~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text ""
                               :new-text "(x")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg)
          (ok (search "old_text must not be empty" err-msg))
          (ng (search "new_text closes" err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-nesting-breakage-gets-diagnosis
  (testing "equal depth but an early ) yields trailing content and a diagnosis"
    (with-temp-file "tests/tmp/patch-nesting.lisp"
        (format nil "(defun target (x)~%  (let ((y 1))~%    (print y)~%    y))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (handler-case
              (lisp-patch-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :old-text "(let ((y 1))"
                               :new-text ")) (let ((y 1)) ((")
            (error (e) (setf err-msg (princ-to-string e))))
          (ok err-msg)
          (ok (search "invalid Lisp" err-msg))
          (ok (search "Unbalanced parentheses in the patched form" err-msg))
          (ok (search "line 2" err-msg)
              "the inferred line of the early ) is named")
          (ok (search "No changes were written to disk." err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-patch-form-broken-file-gives-guidance
  (testing "patching a file that does not parse returns the shared guidance"
    (with-temp-file "tests/tmp/patch-broken-file.lisp"
        (format nil "(defun a ()~%  (list 1)~%~%(defun b ()~%  2)~%")
      (lambda (path)
        (let ((state (cl-mcp/src/state:make-state))
              (handler #'cl-mcp/src/lisp-patch-form::lisp-patch-form-handler)
              (args (cl-mcp/src/tools/helpers:make-ht
                     "file_path" path
                     "form_type" "defun"
                     "form_name" "b"
                     "old_text" "2"
                     "new_text" "3")))
          (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
          (let* ((response (funcall handler state "patch-broken-1" args))
                 (result-obj (gethash "result" response))
                 (text (gethash "text" (aref (gethash "content" result-obj) 0))))
            (ng (gethash "error" response))
            (ok (gethash "isError" result-obj))
            (ok (search "unclosed (form starting at line 1: \"(defun a ()\")" text))
            (ok (search "Next top-level form probably begins at line 4" text))
            (ok (search "Run lisp-check-parens with path=" text))))))))

(defparameter *parallel-wait-seconds* 30
  "Seconds RUN-IN-PARALLEL waits at the barrier and for each thread to finish.
Long enough that a loaded machine never trips it, short enough that a deadlock
regression fails the suite instead of hanging it.")

(defun run-in-parallel (thunk-a thunk-b)
  "Run THUNK-A and THUNK-B in two threads released together and return their
two primary values as a list.

The release is a two-party semaphore barrier -- each thread signals its own
semaphore and then waits for the other's -- so neither thunk starts until both
threads are running. No SLEEP and no timing assumption: the barrier is the
synchronisation.

A thunk that fails contributes the SERIOUS-CONDITION it signalled, not only an
ERROR, so a non-ERROR failure in one thread cannot leave the other unjoined.
Each thread signals a shared completion semaphore from an UNWIND-PROTECT and
this function waits on that instead of blocking in JOIN-THREAD, so a thread
still running after *PARALLEL-WAIT-SECONDS* leaves :DID-NOT-FINISH in its slot
and is then destroyed and joined, so a deadlock regression fails the calling
test rather than hanging the suite, and no thread outlives this call. Callers
must treat :DID-NOT-FINISH as a failure."
  (let ((a-ready (make-semaphore))
        (b-ready (make-semaphore))
        (finished (make-semaphore))
        (results (make-array 2 :initial-element :did-not-finish))
        ;; A new thread sees only global values, and the root the test set
        ;; may be a binding: run-tests runs a suite on a deadline thread that
        ;; binds *PROJECT-ROOT*, so a SETF of it stays there.
        (root cl-mcp/src/project-root:*project-root*)
        (defaults *default-pathname-defaults*))
    (flet ((runner (index mine theirs thunk)
             (lambda ()
               (let ((cl-mcp/src/project-root:*project-root* root)
                     (*default-pathname-defaults* defaults))
                 (unwind-protect
                      (progn
                        (signal-semaphore mine)
                        (wait-on-semaphore theirs :timeout *parallel-wait-seconds*)
                        (setf (aref results index)
                              (handler-case (funcall thunk)
                                (serious-condition (c) c))))
                   (signal-semaphore finished))))))
      (let ((threads (list (make-thread (runner 0 a-ready b-ready thunk-a)
                                        :name "cl-mcp-patch-lock-test-a")
                           (make-thread (runner 1 b-ready a-ready thunk-b)
                                        :name "cl-mcp-patch-lock-test-b"))))
        (let ((finished-p
                (and (wait-on-semaphore finished :timeout *parallel-wait-seconds*)
                     (wait-on-semaphore finished :timeout *parallel-wait-seconds*))))
          ;; Reap every thread before returning, whichever way the wait ended:
          ;; a thread still running would keep writing files into the rest of
          ;; the suite.  One that timed out is destroyed first, which unwinds
          ;; it and releases any lock it holds, and JOIN-THREAD on a destroyed
          ;; thread signals, so the join is guarded.
          (dolist (thread threads)
            (unless finished-p
              (when (thread-alive-p thread)
                (ignore-errors (destroy-thread thread))))
            (ignore-errors (join-thread thread))))))
    (coerce results 'list)))

(defun %concurrent-patch-verdict (path-for-alpha path-for-beta rounds)
  "Patch two different top-level forms of one file from two threads, ROUNDS
times, and return NIL when every round kept both changes.

PATH-FOR-ALPHA and PATH-FOR-BETA are two designators for the SAME file (the
caller varies the spelling to show the lock keys on the file, not on the
string). Each round rewrites the fixture, releases the two threads together
(RUN-IN-PARALLEL) and then checks the file. A non-NIL return is a list
describing the first round that failed, and the loop stops there, so a round
that deadlocks costs one RUN-IN-PARALLEL timeout rather than ROUNDS of them.

Without the per-file lock in lisp-patch-form both threads read the same
original text and the later write silently drops the earlier one: this is the
direct lost-update regression."
  (let ((verdict nil))
    (dotimes (round rounds verdict)
      (when verdict (return verdict))
      (with-temp-file "tests/tmp/patch-lock-concurrent.lisp"
          (format nil "(defun alpha () :alpha-old)~%~%(defun beta () :beta-old)~%")
        (lambda (abs)
          (declare (ignore abs))
          (let* ((outcomes
                  (run-in-parallel
                   (lambda ()
                     (lisp-patch-form :file-path path-for-alpha
                                      :form-type "defun" :form-name "alpha"
                                      :old-text ":alpha-old"
                                      :new-text ":alpha-new"))
                   (lambda ()
                     (lisp-patch-form :file-path path-for-beta
                                      :form-type "defun" :form-name "beta"
                                      :old-text ":beta-old"
                                      :new-text ":beta-new"))))
                 (failures (remove-if-not (lambda (r) (typep r 'serious-condition))
                                          outcomes))
                 (after (fs-read-file (project-path
                                       "tests/tmp/patch-lock-concurrent.lisp"))))
            (cond ((member :did-not-finish outcomes)
                   (setf verdict (list round :did-not-finish)))
                  (failures
                   (setf verdict (list round :error
                                       (princ-to-string (first failures)))))
                  ((not (and (search ":alpha-new" after)
                             (search ":beta-new" after)))
                   (setf verdict (list round :lost-update after)))
                  ((not (eql 2 (ignore-errors
                                (length (parse-top-level-forms after)))))
                   (setf verdict (list round :does-not-parse after))))))))))

(deftest lisp-patch-form-concurrent-patches-keep-both-changes
  (testing "two threads patching two forms of one file both land"
    (let ((verdict (%concurrent-patch-verdict
                    (project-path "tests/tmp/patch-lock-concurrent.lisp")
                    (project-path "tests/tmp/patch-lock-concurrent.lisp")
                    20)))
      (ok (null verdict)
          (if verdict
              (format nil "round ~S: ~A" (first verdict) (rest verdict))
              "both patches survive every round and the file still parses"))))
  (testing "the same holds when the two threads spell the path differently"
    ;; One thread passes the path relative to the project root, the other an
    ;; absolute namestring: the lock is keyed on the resolved file, so the two
    ;; spellings must still exclude each other.
    (let ((verdict (%concurrent-patch-verdict
                    "tests/tmp/patch-lock-concurrent.lisp"
                    (project-path "tests/tmp/patch-lock-concurrent.lisp")
                    20)))
      (ok (null verdict)
          (if verdict
              (format nil "round ~S: ~A" (first verdict) (rest verdict))
              "a relative and an absolute spelling take the same lock")))))

(deftest lisp-patch-form-stays-inside-the-form-under-the-reader-pass
  (let ((file (format nil "(defun a () 1)~%(defun b () 2)~%")))
    (dolist (readtable '(nil :standard))
      (testing (format nil "old_text past the form is refused, readtable ~S" readtable)
        (with-temp-file "tests/tmp/patch-reader-pass-outside.lisp" file
          (lambda (path)
            (ok (handler-case
                    (progn (lisp-patch-form :file-path path :form-type "defun" :form-name "a"
                                            :old-text (format nil "1)~%") :new-text "1) "
                                            :readtable readtable)
                           nil)
                  (error () t)))
            (ok (string= file (fs-read-file path))))))
      (testing (format nil "a patch inside the form still works, readtable ~S" readtable)
        (with-temp-file "tests/tmp/patch-reader-pass-inside.lisp" file
          (lambda (path)
            (lisp-patch-form :file-path path :form-type "defun" :form-name "a"
                             :old-text "1)" :new-text "10)" :readtable readtable)
            (ok (string= (format nil "(defun a () 10)~%(defun b () 2)~%")
                         (fs-read-file path)))))))))

(defun %patch-within (seconds &rest arguments)
  "Return what LISP-PATCH-FORM gives for ARGUMENTS -- its result, or the
condition it signalled -- or :TIMEOUT when it has not answered within SECONDS.
The patch runs on a thread of its own, destroyed on the way out whenever it is
still running, so a hang fails the test and leaves no thread behind."
  (let* ((result nil)
         (thread (make-thread
                  (lambda ()
                    (setf result (handler-case (apply #'lisp-patch-form arguments)
                                   (serious-condition (c) c))))
                  :name "lisp-patch-form-test-patch-within")))
    (unwind-protect
         (progn
           (loop repeat (round (* seconds 100))
                 while (thread-alive-p thread)
                 do (sleep 0.01d0))
           (if (thread-alive-p thread) :timeout result))
      (when (thread-alive-p thread)
        (ignore-errors (destroy-thread thread))))))

(deftest lisp-patch-form-reports-a-missing-old-text-in-a-circular-form
  (testing "old_text not found in a form named by a circular list answers promptly"
    ;; Issue #285: the message printed the form's name without circle notation.
    (with-temp-file "tests/tmp/patch-circular-name.lisp"
        (format nil "(defthing #1=(a . #1#))~%")
      (lambda (path)
        (let ((answer (%patch-within 2 :file-path path :form-type "defthing"
                                       :form-name "#1=(a . #1#)"
                                       :old-text "zzz" :new-text "yyy")))
          (ok (typep answer 'error) (format nil "refused: ~A" answer))
          (when (typep answer 'error)
            (ok (search "old_text not found" (princ-to-string answer)))))))))

(defparameter *rename-source*
  (format nil "(in-package :cl-user)~%~%(defun old-name (x)~%  (* x 2))~%~%~
               (defun caller-a ()~%  (old-name 1))~%~%(defun caller-b ()~%  (old-name 2))~%")
  "A function and its two callers, for a rename across them.")

(defun %rename-patches (&optional (last-old "(old-name 2)"))
  "The patches renaming OLD-NAME to NEW-NAME in *RENAME-SOURCE*; LAST-OLD is the
old_text of the last one."
  (list (list :form-type "defun" :form-name "old-name"
              :old-text "(defun old-name" :new-text "(defun new-name")
        (list :form-type "defun" :form-name "caller-a"
              :old-text "(old-name 1)" :new-text "(new-name 1)")
        (list :form-type "defun" :form-name "caller-b"
              :old-text last-old :new-text "(new-name 2)")))

(deftest lisp-patch-form-applies-several-patches-together
  ;; Issue #326: a rename took several patches, and one failing midway left the
  ;; function renamed and its callers not.
  (testing "all patches are applied and the file is written once"
    (with-temp-file "tests/tmp/patch-many.lisp" *rename-source*
      (lambda (path)
        (multiple-value-bind (text changed)
            (cl-mcp/src/lisp-patch-form::lisp-patch-form-many
             :file-path path :patches (%rename-patches))
          (ok changed)
          (ok (equal text (fs-read-file path)))
          (ok (null (search "old-name" text)) "every occurrence renamed")
          (ok (= 3 (%count-matches "new-name" text)))))))
  (testing "one patch that cannot be applied leaves the file as it was"
    (with-temp-file "tests/tmp/patch-many.lisp" *rename-source*
      (lambda (path)
        (let ((message (handler-case
                           (progn (cl-mcp/src/lisp-patch-form::lisp-patch-form-many
                                   :file-path path :patches (%rename-patches "(old-name 3)"))
                                  nil)
                         (error (e) (princ-to-string e)))))
          (ok (and message (search "Patch 3 of 3 (defun caller-b)" message)) (or message "no error"))
          (ok (and message (search "Nothing was written" message)))
          (ok (equal *rename-source* (fs-read-file path)) "the first two were not written")))))
  (testing "a later patch sees what an earlier one wrote"
    (with-temp-file "tests/tmp/patch-many.lisp" *rename-source*
      (lambda (path)
        (let ((text (cl-mcp/src/lisp-patch-form::lisp-patch-form-many
                     :file-path path
                     :patches (list (list :form-type "defun" :form-name "old-name"
                                          :old-text "(defun old-name" :new-text "(defun mid-name")
                                    (list :form-type "defun" :form-name "mid-name"
                                          :old-text "(* x 2)" :new-text "(* x 3)")))))
          (ok (search (format nil "(defun mid-name (x)~%  (* x 3))") text))))))
  (testing "a patch that breaks its form refuses the whole set"
    (with-temp-file "tests/tmp/patch-many.lisp" *rename-source*
      (lambda (path)
        (let ((message (handler-case
                           (progn (cl-mcp/src/lisp-patch-form::lisp-patch-form-many
                                   :file-path path
                                   :patches (list (first (%rename-patches))
                                                  (list :form-type "defun" :form-name "caller-a"
                                                        :old-text "(old-name 1))"
                                                        :new-text "(new-name 1)")))
                                  nil)
                         (error (e) (princ-to-string e)))))
          (ok (and message (search "Patch 2 of 2" message)) (or message "no error"))
          (ok (equal *rename-source* (fs-read-file path)))))))
  (testing "a dry run previews the whole file and writes nothing"
    (with-temp-file "tests/tmp/patch-many.lisp" *rename-source*
      (lambda (path)
        (let ((preview (cl-mcp/src/lisp-patch-form::lisp-patch-form-many
                        :file-path path :patches (%rename-patches) :dry-run t)))
          (ok (eq t (gethash "would_change" preview)))
          (ok (= 3 (gethash "patches" preview)))
          (ok (null (search "old-name" (gethash "preview" preview))))
          (ok (equal *rename-source* (fs-read-file path))))))))

(defun %count-matches (needle haystack)
  "Return how many times NEEDLE occurs in HAYSTACK."
  (loop with start = 0
        for position = (search needle haystack :start2 start)
        while position
        count t
        do (setf start (1+ position))))

(defun %handler-text (args)
  "Call the lisp-patch-form tool handler with ARGS and return the text it
answers with: the content text of a result, or the message of an error."
  (let* ((response (cl-mcp/src/lisp-patch-form::lisp-patch-form-handler
                    (cl-mcp/src/state:make-state) 1 args))
         (result (gethash "result" response)))
    (if result
        (gethash "text" (aref (gethash "content" result) 0))
        (gethash "message" (gethash "error" response)))))

(deftest lisp-patch-form-tool-takes-patches-or-a-single-patch
  (testing "the tool refuses patches beside the single-patch arguments"
    (let* ((args (cl-mcp/src/tools/helpers:make-ht
                  "file_path" "tests/tmp/patch-many.lisp"
                  "form_type" "defun" "form_name" "x" "old_text" "a" "new_text" "b"
                  "patches" (vector (cl-mcp/src/tools/helpers:make-ht
                                     "form_type" "defun" "form_name" "x"
                                     "old_text" "a" "new_text" "b"))))
           (text (%handler-text args)))
      (ok (search "not both" text) (or text "no text"))))
  (testing "patches through the tool apply together"
    (with-temp-file "tests/tmp/patch-many.lisp" *rename-source*
      (lambda (path)
        (let* ((args (cl-mcp/src/tools/helpers:make-ht
                      "file_path" path
                      "patches" (map 'vector
                                     (lambda (patch)
                                       (destructuring-bind (&key form-type form-name
                                                              old-text new-text)
                                           patch
                                         (cl-mcp/src/tools/helpers:make-ht
                                          "form_type" form-type "form_name" form-name
                                          "old_text" old-text "new_text" new-text)))
                                     (%rename-patches))))
               (text (%handler-text args)))
          (ok (search "Applied 3 patches" text) (or text "no text"))
          (ok (null (search "old-name" (fs-read-file path)))))))))

(deftest lisp-patch-form-patches-report-the-file-and-the-forms
  ;; Review of PR #339.
  (testing "a file that cannot be read is no patch's failure"
    (let ((message (handler-case
                       (progn (cl-mcp/src/lisp-patch-form::lisp-patch-form-many
                               :file-path "tests/tmp/no-such-file-339.lisp"
                               :patches (%rename-patches))
                              nil)
                     (error (e) (princ-to-string e)))))
      (ok message "refused")
      (ok (and message (null (search "Patch 1 of" message)))
          (or message "no error"))))
  (testing "a dry run shows each patched form in the text"
    (with-temp-file "tests/tmp/patch-many.lisp" *rename-source*
      (lambda (path)
        (let ((text (%handler-text
                     (cl-mcp/src/tools/helpers:make-ht
                      "file_path" path
                      "dry_run" t
                      "patches" (vector (cl-mcp/src/tools/helpers:make-ht
                                         "form_type" "defun" "form_name" "old-name"
                                         "old_text" "(* x 2)" "new_text" "(* x 5)"))))))
          (ok (search "--- patch 1 (defun old-name) ---" text) (or text "no text"))
          (ok (search "(* x 5)" text))
          (ok (equal *rename-source* (fs-read-file path))))))))
