;;;; tests/worker-client-test.lisp

(defpackage #:cl-mcp/tests/worker-client-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/worker-client)
  (:import-from #:bordeaux-threads))

(in-package #:cl-mcp/tests/worker-client-test)

(defun %count-find-system-calls (thunk)
  "Call THUNK and return how many times ASDF:FIND-SYSTEM was called meanwhile,
from any thread."
  (let ((original (fdefinition 'asdf:find-system))
        (lock (bt:make-lock "find-system-count"))
        (calls 0))
    (unwind-protect
         (progn
           (setf (fdefinition 'asdf:find-system)
                 (lambda (&rest arguments)
                   (bt:with-lock-held (lock) (incf calls))
                   (apply original arguments)))
           (funcall thunk))
      (setf (fdefinition 'asdf:find-system) original))
    calls))

(defun %source-directory-uncached ()
  "Forget the cached source directory, then look it up as a spawn does."
  (setf cl-mcp/src/worker-client::*cached-source-directory* nil)
  (cl-mcp/src/worker-client::%cl-mcp-source-directory))

(defun %source-directories-from-threads (count)
  "Forget the cached source directory, then look it up from COUNT threads at
once; return what each found."
  (setf cl-mcp/src/worker-client::*cached-source-directory* nil)
  (mapcar #'bt:join-thread
          (loop repeat count
                collect (bt:make-thread
                         #'cl-mcp/src/worker-client::%cl-mcp-source-directory))))

(deftest spawn-arguments-ask-asdf-only-once
  (testing "once the source directory is known, a worker's command line needs no ASDF"
    (cl-mcp/src/worker-client::%build-sbcl-args)
    (ok (zerop (%count-find-system-calls
                (lambda ()
                  (cl-mcp/src/worker-client::%build-sbcl-args)
                  (cl-mcp/src/worker-client::%bootstrap-script))))))
  (testing "threads spawning at once look the directory up once between them"
    (let ((saved cl-mcp/src/worker-client::*cached-source-directory*)
          (expected (asdf:system-source-directory :cl-mcp))
          (results '()))
      (unwind-protect
           (let ((single (%count-find-system-calls #'%source-directory-uncached))
                 (concurrent (%count-find-system-calls
                              (lambda ()
                                (setf results (%source-directories-from-threads 8))))))
             (ok (= single concurrent))
             (ok (= 8 (length results)))
             (ok (every (lambda (directory) (equal directory expected)) results)))
        (setf cl-mcp/src/worker-client::*cached-source-directory* saved)))))
