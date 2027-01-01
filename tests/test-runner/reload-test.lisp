;;;; tests/test-runner/reload-test.lisp

(defpackage #:cl-mcp/tests/test-runner/reload-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/utils/fasls #:prepare-local-dependencies)
  (:import-from #:cl-mcp/src/test-runner #:run-tests))

(in-package #:cl-mcp/tests/test-runner/reload-test)

(defun %write-source (path text date)
  (with-open-file (out path :direction :output :if-exists :supersede)
    (write-line text out))
  (let ((unix (- date (encode-universal-time 0 0 0 1 1 1970 0))))
    (uiop:symbol-call :sb-posix :utimes (namestring path) unix unix)))

(defun %implementation (value)
  (format nil "(defpackage #:clmcp-519 (:use #:cl) (:export #:actual))
(in-package #:clmcp-519)
(defun actual () ~D)" value))

(defvar *dependency-visits* nil)

(defclass observed-source (asdf:cl-source-file) ())

(defvar *load-plans* 0)

(defclass observed-system (asdf:system) ())

(defmethod asdf:make-plan :before (plan-class (op asdf:load-op) (system observed-system)
                                   &key &allow-other-keys)
  (declare (ignore plan-class))
  (incf *load-plans*))

(defmethod asdf:component-depends-on :before ((op asdf:load-op) (file observed-source))
  ;; ASDF can ask for an edge several times within a single walk.
  (when *dependency-visits*
    (setf (gethash asdf/session:*asdf-session* *dependency-visits*) t)))

(defun %call-with-app (thunk &optional (location "project/"))
  "Run THUNK with the source and compiled paths of a separate dependency."
  (let* ((base (merge-pathnames (format nil "cl-mcp-519-~A-~A/" (get-universal-time)
                                        (random 1000000))
                                (uiop:temporary-directory)))
         (dir (merge-pathnames "project/" base))
         (app (merge-pathnames location base))
         (source (merge-pathnames "app.lisp" app))
         (tests (merge-pathnames "checks.lisp" dir))
         (past (- (get-universal-time) 60))
         (asdf:*central-registry* (list* dir app asdf:*central-registry*))
         (*project-root* dir))
    (flet ((output (path)
             (asdf:apply-output-translations (compile-file-pathname path))))
      (unwind-protect
           (progn
             (ensure-directories-exist source)
             (ensure-directories-exist tests)
             (%write-source (merge-pathnames ".gitignore" dir) "vendor/" past)
             (%write-source (merge-pathnames "clmcp-519.asd" app)
                            "(asdf:defsystem \"clmcp-519\"
  :components ((cl-mcp/tests/test-runner/reload-test::observed-source \"app\")))" past)
             (%write-source (merge-pathnames "clmcp-519-tests.asd" dir)
                            "(asdf:defsystem \"clmcp-519-tests\"
  :class cl-mcp/tests/test-runner/reload-test::observed-system
  :depends-on (\"rove\" \"clmcp-519\") :components ((:file \"checks\")))" past)
             (%write-source source (%implementation 1) past)
             (%write-source tests
                            "(defpackage #:clmcp-519-tests (:use #:cl #:rove))
(in-package #:clmcp-519-tests)
(deftest actual-is-one (ok (= 1 (clmcp-519:actual))))" past)
             (funcall thunk source (output source)))
        (dolist (name '("clmcp-519-tests" "clmcp-519"))
          (asdf:clear-system name)
          (let ((package (find-package (string-upcase name))))
            (when package
              (remhash package
                       (symbol-value
                        (uiop:find-symbol* :*package-suites* :rove/core/suite/package)))
              (delete-package package))))
        (dolist (path (list source tests))
          (ignore-errors (delete-file (output path))))
        (uiop:delete-directory-tree base :validate t)))))

(deftest run-tests-reloads-a-separate-local-dependency
  ;; A surrounding TEST-OP may have marked the dependency's load complete.
  (asdf/session:with-asdf-session ()
    (%call-with-app
     (lambda (source fasl)
       (ok (= 1 (gethash "passed" (run-tests "clmcp-519-tests"))))
       (let* ((actual (uiop:find-symbol* :actual :clmcp-519))
              (original (symbol-function actual)))
         (ok (< (file-write-date source) (file-write-date fasl)))
         (ok (= 1 (gethash "passed" (run-tests "clmcp-519-tests"))))
         (ok (eq original (symbol-function actual)) "the unchanged dependency was not reloaded")
         (%write-source source (%implementation 2) (file-write-date fasl))
         (ok (= (file-write-date source) (file-write-date fasl)))
         (ok (= 1 (gethash "failed" (run-tests "clmcp-519-tests")))
             "the unchanged test observes the same-second edit")
         (ok (= 2 (funcall actual)))
         ;; The recompile itself may have fallen in the edited source's second.
         (let ((updated (symbol-function actual)))
           (ok (= 1 (gethash "failed" (run-tests "clmcp-519-tests"))))
           (ok (eq updated (symbol-function actual)) "a further run keeps the new code")))))))

(deftest unchanged-rove-reload-walks-the-dependency-once
  ;; The ordinary worker is outside TEST-OP, even when the suite itself is not.
  (let ((asdf/session:*asdf-session* nil))
    (%call-with-app
     (lambda (source fasl)
       (ok (= 1 (gethash "passed" (run-tests "clmcp-519-tests"))))
       (let ((*dependency-visits* (make-hash-table :test 'eq))
             (*load-plans* 0))
         (cl-mcp/src/test-runner/reload:%ensure-system-loaded "clmcp-519-tests")
         (ok (= 1 *load-plans*) "the purge must not build a separate plan")
         (ok (= 1 (hash-table-count *dependency-visits*))
             "checking outputs, removing old tests and loading share a traversal"))
       ;; Even a file absent from the pending load actions needs a timestamp check.
       (%write-source source (%implementation 2) (file-write-date fasl))
       (ok (= 1 (gethash "failed" (run-tests "clmcp-519-tests"))))
       (ok (= 2 (uiop:symbol-call :clmcp-519 :actual)))))))

(defvar *dependency-walks* 0)

;; REQUIRED-COMPONENTS can walk the graph inside the existing ASDF session.
;; Count the generic it delegates to, restricted to the fixture system.
(defmethod asdf/plan::collect-dependencies :before ((op asdf:load-op) (system observed-system)
                                                   &key &allow-other-keys)
  (incf *dependency-walks*))

(defun %previsit-dependency ()
  (%write-source (merge-pathnames "clmcp-519-tests.asd" *project-root*)
                 "(asdf:defsystem \"clmcp-519-tests\"
  :class cl-mcp/tests/test-runner/reload-test::observed-system
  :defsystem-depends-on (\"clmcp-519\")
  :depends-on (\"rove\" \"clmcp-519\") :components ((:file \"checks\")))"
                 (- (get-universal-time) 60)))

(deftest external-definition-dependency-does-not-require-another-walk
  (let ((asdf/session:*asdf-session* nil))
    (%call-with-app
     (lambda (source fasl)
       (declare (ignore source fasl))
       (%previsit-dependency)
       (ok (= 1 (gethash "passed" (run-tests "clmcp-519-tests"))))
       (let ((*load-plans* 0)
             (*dependency-walks* 0))
         (cl-mcp/src/test-runner/reload:%ensure-system-loaded "clmcp-519-tests")
         (ok (= 1 *load-plans*))
         (ok (zerop *dependency-walks*))
         ;; Verify that this ASDF version reports a separately requested walk.
         (asdf:required-components (asdf:find-system "clmcp-519-tests") :other-systems t)
         (ok (plusp *dependency-walks*))))
     "external/")))

(deftest reload-includes-files-visited-by-defsystem-depends-on
  (let ((asdf/session:*asdf-session* nil))
    (%call-with-app
     (lambda (source fasl)
       ;; During system lookup ASDF can already have marked the application
       ;; current before the test plan starts recording dependencies.
       (%previsit-dependency)
       (ok (= 1 (gethash "passed" (run-tests "clmcp-519-tests"))))
       (%write-source source (%implementation 2) (file-write-date fasl))
       (ok (= 1 (gethash "failed" (run-tests "clmcp-519-tests"))))
       (ok (= 2 (uiop:symbol-call :clmcp-519 :actual)))))))

(deftest nested-definition-load-keeps-its-rove-tests
  ;; A later dependency's definition loads the first one during planning.
  ;; A load action marked done by that point will not reinstall its tests.
  (let ((asdf/session:*asdf-session* nil))
    (%call-with-app
     (lambda (source fasl)
       (let ((past (- (get-universal-time) 60)))
         (unwind-protect
              (progn
                (%write-source (merge-pathnames "clmcp-519-tests.asd" *project-root*)
                               "(asdf:defsystem \"clmcp-519-tests\"
  :depends-on (\"rove\" \"clmcp-519\" \"clmcp-519-build\")
  :components ((:file \"checks\")))" past)
                (%write-source (merge-pathnames "clmcp-519-build.asd" *project-root*)
                               "(asdf:defsystem \"clmcp-519-build\"
  :defsystem-depends-on (\"clmcp-519\"))" past)
                (dolist (value '(1 2 3))
                  (%write-source source
                                 (format nil "~A~%~@[~A~]" (%implementation value)
                                         (when (< value 3) "(rove:deftest at-app (rove:ok t))"))
                                 (+ past value))
                  (when (probe-file fasl) (delete-file fasl))
                  (asdf:clear-system "clmcp-519-build")
                  (let ((run (run-tests "clmcp-519-tests" :test "clmcp-519::at-app")))
                    (if (< value 3)
                        (ok (= 1 (gethash "passed" run)))
                        (ok (equal "unresolved" (gethash "framework" run))))
                    (ok (= value (uiop:symbol-call :clmcp-519 :actual))))))
           (asdf:clear-system "clmcp-519-build")))))))

(deftest replanning-removes-tests-deleted-in-the-same-edit
  (let ((asdf/session:*asdf-session* nil))
    (%call-with-app
     (lambda (source fasl)
       (let ((checks (merge-pathnames "checks.lisp" *project-root*)))
         (%write-source checks
                        "(defpackage #:clmcp-519-tests (:use #:cl #:rove))
(in-package #:clmcp-519-tests)
(deftest removed (ok t))
(deftest kept (ok (= 1 (clmcp-519:actual))))" (- (get-universal-time) 60))
         (ok (= 2 (gethash "passed" (run-tests "clmcp-519-tests"))))
         (%write-source source (%implementation 2) (file-write-date fasl))
         (%write-source checks
                        "(defpackage #:clmcp-519-tests (:use #:cl #:rove))
(in-package #:clmcp-519-tests)
(deftest kept (ok (= 2 (clmcp-519:actual))))" (get-universal-time))
         (let ((result (run-tests "clmcp-519-tests")))
           (ok (= 1 (gethash "test_bodies_entered" result)))
           (ok (= 1 (gethash "passed" result)))
           (ok (zerop (gethash "failed" result)))))))))

(defun %compile-failure-count-line (invalidate)
  "Report SBCL's fatal error count with or without a stale file to invalidate."
  (let ((asdf/session:*asdf-session* nil))
    (%call-with-app
     (lambda (source fasl)
       (ok (= 1 (gethash "passed" (run-tests "clmcp-519-tests"))))
       (%write-source source "(defun broken () (if))" (file-write-date fasl))
       (unless invalidate (delete-file fasl))
       (let* ((result (run-tests "clmcp-519-tests"))
              (failure (elt (gethash "failed_tests" result) 0))
              (lines (uiop:split-string (gethash "reason" failure) :separator '(#\Newline))))
         (ok (equal "load-error" (gethash "framework" result)))
         (find-if (lambda (line) (search "fatal ERROR" line)) lines))))))

(deftest replanning-does-not-add-an-aborted-compilation
  ;; Evaluations inside a compilation unit count each nested abort.
  (with-compilation-unit (:override t)
    (let ((without (%compile-failure-count-line nil))
          (with (%compile-failure-count-line t)))
      (ok without)
      (ok (equal without with)))))

(defvar *custom-plan-ran* nil)

(defclass custom-plan (asdf/plan:sequential-plan) ())

(defmethod asdf/plan:perform-plan :before ((plan custom-plan) &key)
  (setf *custom-plan-ran* t))

(deftest reload-respects-a-custom-plan
  (%call-with-app
   (lambda (source fasl)
     (ok (= 1 (gethash "passed" (run-tests "clmcp-519-tests"))))
     (%write-source source (%implementation 2) (file-write-date fasl))
     (let ((asdf/plan:*plan-class* 'custom-plan)
           (*custom-plan-ran* nil))
       (ok (= 1 (gethash "failed" (run-tests "clmcp-519-tests"))))
       (ok *custom-plan-ran*)
       (ok (= 2 (uiop:symbol-call :clmcp-519 :actual)))))))

(deftest replanning-forgets-deleted-definition-tests
  (dolist (custom '(nil t))
    (let ((asdf/session:*asdf-session* nil))
      (%call-with-app
       (lambda (source fasl)
         (%previsit-dependency)
         (%write-source source
                        (format nil "~A~%(rove:deftest at-app (rove:ok t))" (%implementation 1))
                        (- (get-universal-time) 60))
         (flet ((select-test () (run-tests "clmcp-519-tests" :test "clmcp-519::at-app")))
           (ok (= 1 (gethash "passed" (select-test))))
           (%write-source source (%implementation 2) (file-write-date fasl))
           (let ((result (if custom
                             (let ((asdf/plan:*plan-class* 'custom-plan)) (select-test))
                             (asdf/session:with-asdf-session () (select-test)))))
             (ok (equal "unresolved" (gethash "framework" result)))
             (ok (= 2 (uiop:symbol-call :clmcp-519 :actual))))))))))

(deftest dependency-reload-keeps-external-and-vendored-fasls
  (dolist (location '("external/" "project/.qlot/" "project/vendor/"))
    (%call-with-app
     (lambda (source fasl)
       (ok (= 1 (gethash "passed" (run-tests "clmcp-519-tests"))))
       (%write-source source (%implementation 2) (file-write-date fasl))
       (prepare-local-dependencies "clmcp-519-tests")
       (ok (probe-file fasl) (format nil "keep the cache for ~A" location)))
     location)))
