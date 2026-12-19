(defpackage #:cl-mcp/tests/test-runner/rove-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok)
  (:import-from #:cl-mcp/src/test-runner #:run-tests))

(in-package #:cl-mcp/tests/test-runner/rove-test)

(deftest reloading-rove-preserves-the-active-reporter
  (let ((outer rove/core/stats:*stats*))
    ;; Bind locally so a regression cannot break reporting of the failure itself.
    (ok (let ((rove/core/stats:*stats* outer)
              (asdf/session:*asdf-session* nil))
          (asdf:load-system "rove/main" :force t)
          (eq outer rove/core/stats:*stats*)))))

(defvar *ran* nil)

(defun %write-cases (directory file package name success)
  (with-open-file (out (merge-pathnames file directory)
                       :direction :output :if-exists :supersede)
    (format out "(defpackage #:~A (:use #:cl #:rove))~%(in-package #:~A)~%" package package)
    (when name
      (format out "(deftest ~A
  (push '~A cl-mcp/tests/test-runner/rove-test::*ran*)
  (ok ~S))~%" name name success))))

(deftest whole-run-follows-moved-and-removed-components
  (let* ((directory (merge-pathnames
                     (format nil "cl-mcp-move-~D-~D/" (get-universal-time) (random 1000000))
                     (uiop:temporary-directory)))
         (system "clmcp-move")
         (asd (merge-pathnames "clmcp-move.asd" directory))
         (asdf:*central-registry* (cons directory asdf:*central-registry*))
         (asdf/session:*asdf-session* nil)
         (*ran* nil))
    (labels ((components (&rest names)
               (with-open-file (out asd :direction :output :if-exists :supersede)
                 (format out "(asdf:defsystem ~S :depends-on (~S) :serial t
  :components (~{(:file ~S)~^ ~}))~%" system "rove" names)))
             (check-run (expected passed failed)
               (setf *ran* nil)
               (let ((report (run-tests system)))
                 (ok (= passed (gethash "passed" report)))
                 (ok (= failed (gethash "failed" report)))
                 (ok (equal expected
                            (sort (loop for test in *ran*
                                        collect (format nil "~A::~A"
                                                        (package-name (symbol-package test))
                                                        (symbol-name test)))
                                  #'string<))))))
      (unwind-protect
           (progn
             (ensure-directories-exist asd)
             (components "base" "old" "before")
             (%write-cases directory "base.lisp" "move-a" "always" t)
             (%write-cases directory "old.lisp" "move-a" "obsolete" t)
             (%write-cases directory "before.lisp" "move-b" "edge" t)
             (check-run '("MOVE-A::ALWAYS" "MOVE-A::OBSOLETE" "MOVE-B::EDGE") 3 0)
             (components "base" "helper" "after")
             (%write-cases directory "helper.lisp" "move-a" nil nil)
             (%write-cases directory "after.lisp" "move-b" "edge" nil)
             (check-run '("MOVE-A::ALWAYS" "MOVE-B::EDGE") 1 1)
             (ok (equal "unresolved"
                        (gethash "framework" (run-tests system :test "move-a::obsolete"))))
             (ok (= 1 (gethash "failed" (run-tests system :test "move-b::edge"))))
             (%write-cases directory "after.lisp" "move-b" "edge" t)
             (check-run '("MOVE-A::ALWAYS" "MOVE-B::EDGE") 2 0)
             ;; Rove's index has only one entry per file. Two suites in that
             ;; file must never let one hide the other and report a pass.
             (with-open-file (out (merge-pathnames "after.lisp" directory)
                                  :direction :output :if-exists :append)
               (write-line "(defpackage #:move-c (:use #:cl #:rove))" out)
               (write-line "(in-package #:move-c)" out)
               (write-line "(deftest also-red (ok nil))" out))
             (let ((result (run-tests system)))
               (ok (equal "unresolved" (gethash "framework" result)))
               (ok (search "after.lisp" (gethash "reason"
                                                 (aref (gethash "failed_tests" result) 0))))))
        (asdf:clear-system system)
        (dolist (name '("MOVE-A" "MOVE-B" "MOVE-C"))
          (let ((package (find-package name)))
            (when package
              (remhash package rove/core/suite/package::*package-suites*)
              (delete-package package))))
        (uiop:delete-directory-tree directory :validate t)))))
