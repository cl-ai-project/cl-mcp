;;;; Scoped, project-local sources for tests that inspect files more than once.

(defpackage #:cl-mcp/tests/fixture-directory
  (:use #:cl)
  (:export #:with-fixture-directory))

(in-package #:cl-mcp/tests/fixture-directory)

(declaim (optimize (safety 3) (debug 3)))

(defun call-with-fixture-directory (function)
  "Call FUNCTION with a private directory inside the project, then remove its contents."
  ;; The scanner and edit guard need paths under the checkout. Even separate
  ;; workers with independent TMPDIRs can share that checkout.
  (let ((template (asdf:system-relative-pathname :cl-mcp "tests/tmp/fixture-XXXXXX")))
    (ensure-directories-exist template)
    (let ((directory (uiop:parse-native-namestring
                      (sb-posix:mkdtemp (uiop:native-namestring template))
                      :ensure-directory t)))
      (unwind-protect (funcall function directory)
        (uiop:delete-directory-tree directory :validate t)))))

(defmacro with-fixture-directory ((directory) &body body)
  "Bind DIRECTORY to a fresh project-local directory for the dynamic extent of BODY."
  `(call-with-fixture-directory (lambda (,directory) ,@body)))
