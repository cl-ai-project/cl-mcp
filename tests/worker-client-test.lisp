;;;; tests/worker-client-test.lisp

(defpackage #:cl-mcp/tests/worker-client-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/worker-client)
  (:import-from #:bordeaux-threads))

(in-package #:cl-mcp/tests/worker-client-test)

(defun %spawn-arguments ()
  "Build the shared bootstrap pathname and SBCL arguments with ASDF search disabled locally."
  (let ((asdf:*system-definition-search-functions*
          (list (lambda (name) (error "Worker launch searched for system ~A" name)))))
    (handler-case
        (list (cl-mcp/src/worker-client::%bootstrap-script)
              (cl-mcp/src/worker-client::%build-sbcl-args))
      (error (c) c))))

(defun %concurrent-spawn-arguments (count)
  "Wait until all COUNT threads are ready before releasing them together."
  (let ((ready (sb-thread:make-semaphore))
        (start (sb-thread:make-semaphore))
        (threads '())
        (results '()))
    (unwind-protect
         (progn
           (dotimes (i count)
             (push (bt:make-thread
                    (lambda ()
                      (sb-thread:signal-semaphore ready)
                      (sb-thread:wait-on-semaphore start)
                      (%spawn-arguments)))
                   threads))
           (unless (sb-thread:wait-on-semaphore ready :n count :timeout 10)
             (error "Timed out waiting for launch threads")))
      (sb-thread:signal-semaphore start count)
      (setf results (mapcar #'bt:join-thread threads)))
    results))

(deftest spawn-arguments-use-the-loaded-source-directory
  (testing "concurrent launches use the loaded system without searching ASDF"
    (let* ((source (asdf:system-source-directory :cl-mcp))
           (script (merge-pathnames "scripts/worker-bootstrap.lisp" source))
           (tree (format nil "(:tree ~S)" (namestring source)))
           (results (%concurrent-spawn-arguments 8)))
      (ok (= 8 (length results)))
      (dolist (result results)
        (if (typep result 'error)
            (ok nil (princ-to-string result))
            (destructuring-bind (bootstrap args) result
              (ok (equal script bootstrap))
              (ok (member (uiop:native-namestring script) args :test #'equal))
              (ok (some (lambda (arg) (search tree arg)) args))))))))
