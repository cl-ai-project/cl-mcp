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

(deftest only-matching-successful-loads-record-a-worker-source
  (let ((dir (asdf:system-relative-pathname "cl-mcp" "tests/"))
        (worker (cl-mcp/src/worker-client:make-worker))
        (args (make-hash-table :test 'equal))
        (reply (make-hash-table :test 'equal)))
    (uiop:with-temporary-file (:directory dir :type "asd" :pathname file)
      (setf (gethash "system" args) "example"
            (gethash "system" reply) "example"
            (gethash "status" reply) "loaded"
            (gethash "asd_location" reply) "external"
            (gethash "resolved_asd" reply) (uiop:native-namestring (truename file)))
      (flet ((record (&optional (registered (uiop:native-namestring (truename dir))))
               (when registered (setf (gethash "_registered_source_directory" reply) registered))
               (cl-mcp/src/worker-client::%record-load-source worker args reply)
               (cl-mcp/src/worker-client:worker-source-directories worker)))
        (ok (equal (list (truename dir)) (record)))
        (ok (null (gethash "_registered_source_directory" reply)))
        (ok (null (record nil)))
        (ok (null (record "/tmp/")))
        (ok (record))
        (setf (gethash "system" args) "ExAMpLe")
        (ok (null (record "/tmp/")))
        (ok (equal (list (truename dir)) (record)))
        (ok (null (cl-mcp/src/worker-client:worker-source-directories
                   (cl-mcp/src/worker-client:make-worker))))
        (dolist (bad '(("status" "error") ("system" "another") ("isError" t)
                       ("asd_location" "project") ("resolved_asd" 1)
                       ("resolved_asd" "relative.asd")))
          (let* ((key (first bad)) (old (gethash key reply)))
            (setf (gethash key reply) (second bad))
            (ok (null (record)))
            (setf (gethash key reply) old)
            (ok (record))))
        (setf (gethash "isError" reply) 'yason:false)
        (ok (record))))))
