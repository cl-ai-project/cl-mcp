;;;; tests/test-runner/batch-test.lisp

(defpackage #:cl-mcp/tests/test-runner/batch-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok)
  (:import-from #:cl-mcp/src/test-runner)
  (:import-from #:cl-mcp/src/test-runner-core)
  (:import-from #:cl-mcp/src/test-runner/result)
  (:import-from #:cl-mcp/src/worker/init-hook)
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

(defun %with-project (thunk &key local)
  "Exercise the tool in a real project with independent suites and a shared dependency."
  (let* ((dir (merge-pathnames (format nil "clmcp-batch-~D-~D/" (get-universal-time)
                                       (random 1000000))
                               (uiop:temporary-directory)))
         ;; TEST-OP can keep an ASDF session over all of Rove's tests.
         ;; Register the fixture for the worker thread's independent load.
         (asdf/session:*asdf-session* nil)
         (*project-root* dir)
         (asd (merge-pathnames "clmcp-batch.asd" dir))
         (dep (merge-pathnames "dep/clmcp-other.asd" dir))
         (src (merge-pathnames "dep/other.lisp" dir))
         (files '(("common" "(defvar *loads* 0)
(incf *loads*)")
                  ("first" "(deftest a
  (ok (find-package :clmcp-batch/second))
  (ok (null asdf/session:*asdf-session*)))")
                  ("second" "(deftest b (ok t))")
                  ("bad" "(deftest broken (ok nil))")
                  ("none" "")
                  ("nested" "(deftest nested
  (ok (= 1 (gethash \"passed\"
                    (cl-mcp/src/test-runner-core:run-tests \"clmcp-batch/second\")))))")
                  ("abort" "(deftest vanished (sb-thread:abort-thread))")
                  ("abort-load" "(sb-thread:abort-thread)")
                  ("dependent" "(deftest needs-load (ok t))")
                  ("slow" "(deftest slow (sleep 60) (ok t))")
                  ("unloadable" "(error \"cannot load this suite\")"))))
    (unwind-protect
         (progn
           (when local
             (%write-file dep "(asdf:defsystem \"clmcp-other\" :components ((:file \"other\")))")
             (%write-file src "(defpackage #:clmcp-other (:use #:cl))
(in-package #:clmcp-other)
(defun value () 1)")
             (asdf:load-asd dep))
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
  :depends-on (\"rove\"~@[ ~S~]) :components ((:file \"~A\")))~%"
                                           name
                                           (cond ((equal name "common")
                                                  (and local "clmcp-other"))
                                                 ((equal name "dependent")
                                                  "clmcp-batch/unloadable")
                                                 (t "clmcp-batch/common"))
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
      (when local
        (asdf:clear-system "clmcp-other")
        (when (find-package :clmcp-other) (delete-package :clmcp-other))
        (ignore-errors (delete-file (asdf:apply-output-translations (compile-file-pathname src)))))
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

(deftest a-failed-replan-invalidates-the-session-for-later-roots
  (%with-project
   (lambda ()
     (let* ((source (merge-pathnames "dep/other.lisp" *project-root*))
            (fasl (asdf:apply-output-translations (compile-file-pathname source)))
            (names #("clmcp-batch/first" "clmcp-batch/second")))
       (flet ((run () (%verdicts (gethash "result" (%inline "systems" names))))
              (edit (text)
                (let ((stamp (- (file-write-date fasl)
                                (encode-universal-time 0 0 0 1 1 1970 0))))
                  (%write-file source text)
                  (uiop:symbol-call :sb-posix :utimes (namestring source) stamp stamp))))
         (ok (equal '("pass" "pass") (run)))
         (edit "(in-package #:clmcp-other) (defun value () 2)")
         (ok (equal '("pass" "pass") (run)))
         (ok (= 2 (uiop:symbol-call :clmcp-other :value)))
         (edit "(eval-when (:compile-toplevel) (error \"bad shared source\"))")
         (ok (equal '("load-failed" "load-failed") (run))))))
   :local t))

(deftest a-vanished-thread-keeps-the-previous-reports
  (%with-project
   (lambda ()
     (let* ((names #("clmcp-batch/second" "clmcp-batch/abort" "clmcp-batch/bad"))
            (report (gethash "result" (%inline "systems" names))))
       (ok (equal "fail" (gethash "verdict" report)))
       (ok (equal '("pass" "fail" "not-run") (%verdicts report)))
       (ok (= 1 (gethash "passed" report)))
       (ok (search "without a result" (%summary report))))
     (let* ((names #("clmcp-batch/unloadable" "clmcp-batch/abort-load" "clmcp-batch/bad"))
            (report (gethash "result" (%inline "systems" names))))
       (ok (equal '("load-failed" "load-failed" "not-run") (%verdicts report)))))))

(deftest the-last-published-result-wins-the-deadline-race
  (let ((complete (list (cons "first" (make-ht "framework" "rove" "passed" 1))))
        (start (get-internal-real-time)))
    (flet ((finish (names)
             (cl-mcp/src/test-runner/batch::%finish-batch
              names complete "first" :testing :timeout 3 nil start)))
      (ok (equal "pass" (gethash "verdict" (finish '("first")))))
      (let ((report (finish '("first" "second" "third"))))
        (ok (equal "timeout" (gethash "verdict" report)))
        (ok (equal '("pass" "timeout" "not-run") (%verdicts report)))))))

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

(deftest a-nested-run-still-locks-its-reload
  (%with-project
   (lambda ()
     (let* ((locks 0)
            (report (run-test-batch #("clmcp-batch/nested") "rove" 15
                                    :load-wrapper (lambda (thunk)
                                                    (incf locks)
                                                    (funcall thunk)))))
       (ok (equal "pass" (gethash "verdict" report)))
       (ok (= 2 locks))))))

(deftest a-load-lock-timeout-reports-every-target
  (let ((report
          (cl-mcp/src/worker/init-hook:with-asdf-load-lock
            (cl-mcp/src/worker/handlers::%handle-run-tests
             (make-ht "systems" #("alpha" "beta") "timeout_seconds" 2)))))
    (ok (equal '("load-failed" "load-failed") (%verdicts report)))
    (ok (every (lambda (row) (search "ASDF load lock" (gethash "summary" row)))
               (gethash "results" report)))))

(deftest batch-text-keeps-the-failure-tail-and-the-handle
  (let* ((id "o-fixture-1")
         (summary (concatenate 'string "load failed" (make-string 1800 :initial-element #\x)
                               "compiler hint"))
         (row (make-ht "system" "one" "verdict" "load-failed" "report_object_id" id
                       "summary" summary "passed" 0 "failed" 1 "pending" 0))
         (text (%summary (cl-mcp/src/test-runner/batch::%batch-report
                          (vector row) (get-internal-real-time) nil))))
    (ok (search "load failed" text))
    (ok (search "compiler hint" text))
    (ok (search id text))))

(deftest clipped-batch-text-points-to-every-failure
  (let* ((failures
           (coerce (loop for n from 1 to 5
                         collect (cl-mcp/src/test-runner/result:make-failure-detail
                                  :test-name (format nil "BROKEN-~D" n)
                                  :reason (make-string 300 :initial-element #\x)))
                   'vector))
         (raw (make-ht "framework" "rove" "failed" 5 "failed_tests" failures))
         (row (cl-mcp/src/test-runner/batch::%batch-row "broken" raw 2))
         (id (gethash "report_object_id" row))
         (text (%summary (cl-mcp/src/test-runner/batch::%batch-report
                          (vector row) (get-internal-real-time) nil))))
    (ok (search "BROKEN-3" (gethash "summary" row)))
    (ok (not (search "BROKEN-3" text)))
    (ok (and id (search id text)))
    (ok (and id (equalp failures (gethash "failed_tests" (lookup-object id)))))))

(deftest batch-structured-rows-limit-output-without-changing-the-wire-report
  (let* ((capture (concatenate 'string (make-string 5000 :initial-element #\x) "tail"))
         (row (make-ht "system" "one" "stdout" capture "stderr" capture
                       "failed_tests" #("failed") "passed_tests" #("passed")))
         (report (make-ht "passed" 1 "results" (vector row)))
         (reply (cl-mcp/src/test-runner::%publish-test-report
                 (make-ht "result" report) "2025-06-18"))
         (data (gethash "structuredContent" (gethash "result" reply)))
         (visible (aref (gethash "results" data) 0)))
    (dolist (key '("stdout" "stderr"))
      (ok (search "tail" (gethash key visible)))
      (ok (< (length (gethash key visible)) (length capture)))
      (ok (equal capture (gethash key row))))
    (ok (gethash "passed_tests" row))
    (ok (not (gethash "passed_tests" visible)))
    (ok (equalp #("failed") (gethash "failed_tests" visible)))))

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
         (cl-mcp/src/object-registry:*object-registry*
           (cl-mcp/src/object-registry::%make-object-registry))
         (failures (loop for i below 40
                         collect (cl-mcp/src/test-runner/result:make-failure-detail
                                  :test-name (format nil "FAIL-~D" i) :reason "bad")))
         (raw (make-ht "framework" "rove" "stdout" output "passed" 4
                       "failed" 40 "failed_tests" (coerce failures 'vector)
                       "pending" 1 "test_bodies_entered" 44))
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
    (ok (= 40 (gethash "failed" first)))
    (ok (= 44 (gethash "test_bodies_entered" first)))
    (ok (and id (equal output (gethash "stdout" (lookup-object id)))))
    (ok (= (* 40 count) (gethash "failed" report)))))
