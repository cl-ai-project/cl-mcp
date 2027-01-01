;;;; tests/test-runner/batch-test.lisp

(defpackage #:cl-mcp/tests/test-runner/batch-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok)
  (:import-from #:cl-mcp/src/test-runner)
  (:import-from #:cl-mcp/src/test-runner/batch #:run-test-batch)
  (:import-from #:cl-mcp/src/test-runner/reload #:load-test-systems)
  (:import-from #:cl-mcp/src/object-registry #:lookup-object)
  (:import-from #:cl-mcp/src/utils/sanitize #:encode-json-line)
  (:import-from #:cl-mcp/src/wire/framing #:+max-json-line-bytes+)
  (:import-from #:cl-mcp/src/worker/handlers)
  (:import-from #:cl-mcp/src/proxy #:*use-worker-pool*)
  (:import-from #:cl-mcp/src/state #:make-state #:protocol-version)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:import-from #:cl-mcp/src/project-root #:*project-root*))

(in-package #:cl-mcp/tests/test-runner/batch-test)

(declaim (optimize (debug 3) (safety 3)))

(defun %inline (&rest arguments)
  (let ((*use-worker-pool* nil)
        (state (make-state)))
    (setf (protocol-version state) "2025-11-25")
    (cl-mcp/src/test-runner::run-tests-handler state "batch" (apply #'make-ht arguments))))

(defun %summary (report)
  (gethash "text" (aref (gethash "content" report) 0)))

(deftest run-tests-needs-one-target
  (dolist (args '(()
                  ("systems" #())
                  ("systems" #("a" ""))
                  ("systems" #("a" "a"))
                  ("systems" #("a" 23))
                  ("systems" #("a") "system" "b")
                  ("systems" #("a") "test" "a::one")
                  ("systems" #("a") "tests" #("a::one"))
                  ("systems" #("a") "tests" #())
                  ("systems" #("a") "clean" t)
                  ("systems" #("a") "discover_only" t)))
    (let* ((reply (apply #'%inline args))
           (result (gethash "result" reply)))
      (ok (and result (eq t (gethash "isError" result))))
      (ok (and result (search "system" (%summary result))))))
  (let ((*use-worker-pool* nil))
    (let ((reply (cl-mcp/src/test-runner::run-tests-handler (make-state) "legacy"
                                                             (make-ht "systems" #()))))
      (ok (eql -32602 (gethash "code" (gethash "error" reply)))))))

(defun %write-file (path contents)
  (ensure-directories-exist path)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (write-line contents out))
  (let ((past (- (get-universal-time) (encode-universal-time 0 0 0 1 1 1970 0) 60)))
    (uiop:symbol-call :sb-posix :utimes (namestring path) past past)))

(defun %with-project (thunk)
  "Exercise the tool in a real project with independent suites and a shared dependency."
  (let* ((dir (merge-pathnames (format nil "clmcp-batch-~D-~D/" (get-universal-time)
                                       (random 1000000))
                               (uiop:temporary-directory)))
         ;; TEST-OP can keep an ASDF session over all of Rove's tests.
         ;; Register the fixture for the worker thread's independent load.
         (asdf/session:*asdf-session* nil)
         (*project-root* dir)
         (asd (merge-pathnames "clmcp-batch.asd" dir))
         (files '(("common" "(defvar *loads* 0)
(incf *loads*)")
                  ("first" "(deftest a
  (ok (find-package :clmcp-batch/second))
  (ok (null asdf/session:*asdf-session*)))")
                  ("second" "(deftest b (ok t))")
                  ("bad" "(deftest broken (ok nil))")
                  ("none" "")
                  ("dependent" "(deftest needs-load (ok t))")
                  ("slow" "(deftest slow (sleep 60) (ok t))")
                  ("unloadable" "(error \"cannot load this suite\")"))))
    (unwind-protect
         (progn
           (dolist (file files)
             (%write-file
              (merge-pathnames (format nil "~A.lisp" (first file)) dir)
              (format nil "(defpackage #:clmcp-batch/~A (:use #:cl #:rove))~%
(in-package #:clmcp-batch/~A)~%~A" (first file) (first file) (second file))))
           (%write-file asd
                        (with-output-to-string (stream)
                          (format stream "(asdf:defsystem \"clmcp-batch\")~%")
                          (loop for (name) in files
                                do (format stream "(asdf:defsystem \"clmcp-batch/~A\"
  :depends-on (\"rove\"~@[ \"clmcp-batch/~A\"~]) :components ((:file \"~A\")))~%"
                                           name
                                           (cond ((equal name "common") nil)
                                                 ((equal name "dependent") "unloadable")
                                                 (t "common"))
                                           name))))
           (asdf:load-asd asd)
           (funcall thunk))
      (dolist (file files)
        (let* ((system (format nil "clmcp-batch/~A" (first file)))
               (package (find-package (string-upcase system)))
               (source (merge-pathnames (format nil "~A.lisp" (first file)) dir)))
          (asdf:clear-system system)
          (when package
            (remhash package
                     (symbol-value (uiop:find-symbol* :*package-suites* :rove/core/suite/package)))
            (delete-package package))
          (ignore-errors
            (delete-file (asdf:apply-output-translations (compile-file-pathname source))))))
      (asdf:clear-system "clmcp-batch")
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(defun %verdicts (report)
  (map 'list (lambda (item) (gethash "verdict" item)) (gethash "results" report)))

(deftest one-reload-before-the-first-test
  (%with-project
   (lambda ()
     (loop for i from 1 to 2
           for systems = #("clmcp-batch/first" "clmcp-batch/second")
           for report = (gethash "result" (%inline "systems" systems))
           for structured = (gethash "structuredContent" report)
           do (ok (equal "pass" (gethash "verdict" report)))
              (ok (equal '("pass" "pass") (%verdicts structured)))
              (ok (= 2 (gethash "passed" structured)))
              (ok (equalp systems (map 'vector (lambda (r) (gethash "system" r))
                                       (gethash "results" report))))
              (ok (search "clmcp-batch/second" (%summary report)))
              (ok (= i (symbol-value (uiop:find-symbol* :*loads* :clmcp-batch/common))))))))

(deftest a-failed-load-does-not-complete-a-dependency
  (%with-project
   (lambda ()
     (let ((done nil)
           (failed nil))
       (load-test-systems
        '("clmcp-batch/second" "clmcp-batch/unloadable"
          "clmcp-batch/dependent" "clmcp-batch/first")
        #'identity (lambda (name session) (declare (ignore session)) (push name done))
        (lambda (name error) (declare (ignore error)) (push name failed)))
       (ok (equal '("clmcp-batch/second" "clmcp-batch/first") (nreverse done)))
       (ok (equal '("clmcp-batch/unloadable" "clmcp-batch/dependent") (nreverse failed)))
       (ok (= 1 (symbol-value (uiop:find-symbol* :*loads* :clmcp-batch/common))))))))

(deftest a-batch-reports-every-outcome
  (%with-project
   (lambda ()
     (let* ((systems #("clmcp-batch/absent" "clmcp-batch/second" "clmcp-batch/bad"
                       "clmcp-batch/none" "clmcp-batch/unloadable" "clmcp-batch/first"))
            (report (cl-mcp/src/worker/handlers::%handle-run-tests (make-ht "systems" systems)))
            (results (gethash "results" report)))
       (ok (equal "fail" (gethash "verdict" report)))
       (ok (equal '("load-failed" "pass" "fail" "no-tests-ran" "load-failed" "pass")
                  (%verdicts report)))
       (ok (= 1 (gethash "passed" (aref results 1))))
       (ok (= 1 (gethash "failed" (aref results 2))))
       (ok (equal "BROKEN"
                  (gethash "test_name" (aref (gethash "failed_tests" (aref results 2)) 0))))
       (ok (search "cannot load this suite" (gethash "summary" (aref results 4))))
       (ok (= 0 (gethash "passed" (aref results 3))))))))

(deftest no-tests-cannot-pass-a-batch
  (%with-project
   (lambda ()
     (let ((report (gethash "result"
                            (%inline "systems" #("clmcp-batch/none" "clmcp-batch/second")))))
       (ok (equal '("no-tests-ran" "pass") (%verdicts report)))
       (ok (equal "fail" (gethash "verdict" report)))))))

(deftest a-deadline-preserves-completed-systems
  (%with-project
   (lambda ()
     (let* ((systems #("clmcp-batch/second" "clmcp-batch/bad" "clmcp-batch/slow"
                       "clmcp-batch/first"))
            (report (gethash "result" (%inline "systems" systems "timeout_seconds" 3)))
            (published (gethash "structuredContent" report))
            (rows (gethash "results" published)))
       (ok (equal "timeout" (gethash "verdict" published)))
       (ok (equal '("pass" "fail" "timeout" "not-run") (%verdicts published)))
       (ok (= 1 (gethash "passed" (aref rows 0))))
       (ok (= 1 (length (gethash "failed_tests" (aref rows 1)))))
       (ok (search "clmcp-batch/slow" (%summary report)))))))

(deftest the-deadline-includes-the-load-phase
  (let ((report (run-test-batch #("first" "second") nil 0.2
                                :load-wrapper (lambda (thunk)
                                                (declare (ignore thunk))
                                                (sleep 60)))))
    (ok (equal "timeout" (gethash "verdict" report)))
    (ok (equal '("timeout" "not-run") (%verdicts report)))
    (ok (= 1 (gethash "failed" report)))))

(deftest an-edited-suite-runs-its-new-tests
  (%with-project
   (lambda ()
     (let ((names #("clmcp-batch/first" "clmcp-batch/second")))
       (ok (equal '("pass" "pass") (%verdicts (gethash "result" (%inline "systems" names)))))
       ;; Match the old FASL's timestamp so a plain ASDF load would miss the edit.
       (let* ((path (merge-pathnames "second.lisp" *project-root*))
              (fasl (asdf:apply-output-translations (compile-file-pathname path)))
              (stamp (- (file-write-date fasl) (encode-universal-time 0 0 0 1 1 1970 0))))
         (%write-file path "(defpackage #:clmcp-batch/second (:use #:cl #:rove))
(in-package #:clmcp-batch/second)
(deftest replacement (ok nil))")
         (uiop:symbol-call :sb-posix :utimes (namestring path) stamp stamp))
       (let* ((report (gethash "result" (%inline "systems" names)))
              (second (aref (gethash "results" report) 1)))
         (ok (equal '("pass" "fail") (%verdicts report)))
         (ok (= 0 (gethash "passed" second)))
         (ok (= 1 (gethash "failed" second)))
         (ok (search "REPLACEMENT" (gethash "summary" second))))))))

(deftest large-rows-keep-their-verdict-and-an-inspectable-report
  (let* ((count 128)
         (output (make-string 50000 :initial-element (code-char 1)))
         (raw (make-ht "framework" "rove" "stdout" output "passed" 4
                       "failed" 2 "pending" 1 "test_bodies_entered" 7))
         (rows (map-into (make-array count)
                         (lambda ()
                           (cl-mcp/src/test-runner/batch::%batch-row "large" raw count))))
         (first (aref rows 0))
         (id (gethash "report_object_id" first))
         (report (cl-mcp/src/test-runner/batch::%batch-report
                  rows (get-internal-real-time) nil))
         (reply (cl-mcp/src/test-runner::%publish-test-report
                 (make-ht "result" report) "2025-06-18"))
         (wire (encode-json-line reply)))
    (ok (< (length (sb-ext:string-to-octets wire :external-format :utf-8))
           +max-json-line-bytes+))
    (ok (equal "fail" (gethash "verdict" first)))
    (ok (= 2 (gethash "failed" first)))
    (ok (= 7 (gethash "test_bodies_entered" first)))
    (ok (and id (equal output (gethash "stdout" (lookup-object id)))))
    (ok (= (* 2 count) (gethash "failed" report)))))
