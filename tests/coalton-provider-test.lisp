(defpackage #:cl-mcp/tests/coalton-provider-test
  (:use #:cl #:rove)
  (:import-from #:cl-mcp/extensions #:parent-system-for-group)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/state #:make-state)
  (:import-from #:cl-mcp/src/proxy #:*use-worker-pool*)
  (:import-from #:cl-mcp/src/fs-read #:*fs-read-max-bytes*)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht))

(in-package #:cl-mcp/tests/coalton-provider-test)

(deftest coalton-provider-is-declared-separately
  (ok (equal "cl-mcp/ext/coalton/parent" (parent-system-for-group :coalton))))

(defmacro with-project ((root) &body body)
  (let ((parent (gensym "PARENT")))
    `(let* ((,parent (uiop:ensure-directory-pathname
                      (sb-posix:mkdtemp
                       (uiop:native-namestring
                        (merge-pathnames "cl-mcp-coalton-profile-XXXXXX"
                                         (uiop:temporary-directory))))))
            (,root ,parent)
            (*project-root* ,root))
       (unwind-protect
            (progn ,@body)
         (uiop:delete-directory-tree ,parent :validate t)))))

(defun %put-file (root path text)
  (let ((file (merge-pathnames path root)))
    (ensure-directories-exist file)
    (with-open-file (stream file :direction :output :external-format :utf-8
                                 :if-exists :supersede)
      (write-string text stream))
    file))

(deftest coalton-profile-membership-is-explicit
  (asdf:load-system "cl-mcp/ext/coalton/profile")
  (flet ((profile () (uiop:symbol-call :cl-mcp/ext/coalton/profile :read-profile))
         (target (profile path)
           (uiop:symbol-call :cl-mcp/ext/coalton/profile :source-target
                             (make-state) profile path)))
    (with-project (root)
      (let ((approved (%put-file root "src/approved.ct" ""))
            (ordinary (%put-file root "src/ordinary.lisp" "")))
        (%put-file root "src/unknown.ct" "")
        (%put-file root "system.asd" "")
        (ok (null (profile)))
        (%put-file root ".cl-mcp/coalton.json"
                   "{\"version\":1,\"systems\":[\"demo\"],\"additional_sources\":[\"src/approved.ct\"]}")
        (let ((profile (profile)))
          (ok (equal approved (target profile "src/approved.ct")))
          (ok (null (target profile (uiop:native-namestring ordinary))))
          (ok (null (target profile "system.asd")))
          (ok (stringp (nth-value 1 (target profile "src/unknown.ct")))))
        (%put-file root ".cl-mcp/coalton.json"
                   "{\"version\":1,\"additional_sources\":[\"../outside.ct\"]}")
        (let ((profile (profile)))
          (ok (null (nth-value 1 (target profile "src/ordinary.lisp"))))
          (ok (stringp (nth-value 1 (target profile "src/approved.ct")))))))))

(deftest coalton-provider-keeps-ordinary-tool-reply
  (asdf:load-system "cl-mcp/ext/coalton/parent")
  (with-project (root)
    (%put-file root "normal.lisp" "(defun square (x) (* x x))")
    (let ((state (make-state)) (reply (list :ordinary)))
      (flet ((dispatch (tool args)
               (uiop:symbol-call :cl-mcp/ext/coalton/parent :dispatch-tool
                                 (lambda (state id args)
                                   (declare (ignore state id args))
                                   reply)
                                 state 101 tool args)))
        (ok (eq reply (dispatch "lisp-read-file" (make-ht "path" "normal.lisp"))))
        (%put-file root ".cl-mcp/coalton.json" "{broken json")
        (ok (eq reply (dispatch "lisp-read-file" (make-ht "path" "normal.lisp"))))
        (ok (eq reply (dispatch "lisp-edit-form" (make-ht "file_path" "normal.lisp"))))))))

(deftest coalton-publication-obeys-case-sensitive-profile-paths
  (asdf:load-system "cl-mcp/ext/coalton/profile")
  (with-project (root)
    (let* ((state (make-state))
           (former (%put-file root "src/Demo.ct" ""))
           (current (%put-file root "src/demo.ct" ""))
           (settings ".cl-mcp/coalton.json"))
      (if (equal (truename former) (truename current))
          (skip "The filesystem folds path case.")
          (let ((*use-worker-pool* nil))
            (%put-file root settings "{\"version\":1,\"additional_sources\":[\"src/Demo.ct\"]}")
            (let* ((profile (uiop:symbol-call :cl-mcp/ext/coalton/profile :read-profile))
                   (request (uiop:symbol-call :cl-mcp/ext/coalton/profile :profile-request profile))
                   (sources (vector (make-ht "path" (uiop:native-namestring former)))))
              (uiop:symbol-call :cl-mcp/ext/coalton/profile :publish-metadata state profile request
                                (make-ht "sources" sources)))
            (%put-file root settings "{\"version\":1,\"additional_sources\":[\"src/demo.ct\"]}")
            (let ((profile (uiop:symbol-call :cl-mcp/ext/coalton/profile :read-profile)))
              (ok (null (uiop:symbol-call :cl-mcp/ext/coalton/profile :source-target
                                          state profile "src/Demo.ct")))
              (ok (equal current (uiop:symbol-call :cl-mcp/ext/coalton/profile :source-target
                                                   state profile "src/demo.ct")))))))))

(deftest coalton-unreadable-source-keeps-common-lisp-navigation
  (asdf:load-system "cl-mcp/ext/coalton/parent")
  (with-project (root)
    (%put-file root ".cl-mcp/coalton.json"
               "{\"version\":1,\"additional_sources\":[\"oversized.ct\"]}")
    (%put-file root "oversized.ct" (make-string 2048 :initial-element #\Space))
    (let ((*fs-read-max-bytes* 1024)
          (state (make-state))
          (reply (list :ordinary)))
      (ok (eq reply
              (uiop:symbol-call :cl-mcp/ext/coalton/parent :dispatch-tool
                                (lambda (state id args)
                                  (declare (ignore state id args))
                                  reply)
                                state 102 "code-find" (make-ht "symbol" "some-lisp:hello")))))))
