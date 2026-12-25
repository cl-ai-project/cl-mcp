(defpackage #:cl-mcp/tests/test-runner/fiveam-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok)
  (:import-from #:cl-mcp/src/test-runner-core
                #:run-tests))

(in-package #:cl-mcp/tests/test-runner/fiveam-test)

(defvar *started* nil)

(defun %implicit-tests (test-name)
  (format nil "(defpackage #:fa-scope/implicit (:use #:cl #:fiveam))~%~
               (in-package #:fa-scope/implicit)~%~
               (in-suite* :fa-scope/implicit)~%~
               (test ~A (push :~A cl-mcp/tests/test-runner/fiveam-test::*started*) ~
                 (is (= 1 1)))~%" test-name test-name))

(defun %call-with-fixture (thunk)
  "Run THUNK with independent FiveAM systems and an aggregate on ASDF's registry."
  (unless (asdf:find-system "fiveam" nil)
    (return-from %call-with-fixture (rove:skip "FiveAM is not installed")))
  (asdf:load-system "fiveam")
  (let* ((dir (merge-pathnames (format nil "cl-mcp-fa-~D-~D/" (get-universal-time)
                                       (random 1000000))
                               (uiop:temporary-directory)))
         ;; The enclosing TEST-OP caches the previous fixture's temporary .asd.
         ;; Start with the same ASDF context as an independent worker call.
         (asdf/session:*asdf-session* nil)
         (asdf:*central-registry* (cons dir asdf:*central-registry*))
         (suites (uiop:find-symbol* '#:*toplevel-suites* :fiveam))
         (original (symbol-value suites))
         (*started* nil))
    (flet ((write-file (name text)
             (with-open-file (out (merge-pathnames name dir) :direction :output)
               (write-string text out))))
      (unwind-protect
           (progn
             (ensure-directories-exist dir)
             (write-file "fa-scope.asd"
                         "(asdf:defsystem \"fa-scope\")
(asdf:defsystem \"fa-scope/tests\" :depends-on (\"fiveam\") :components ((:file \"unit\")))
(asdf:defsystem \"fa-scope/integration\" :depends-on (\"fiveam\") :components ((:file \"red\")))
(asdf:defsystem \"fa-scope/exact/sub\" :depends-on (\"fiveam\") :components ((:file \"red\")))
(asdf:defsystem \"fa-scope/linked\" :depends-on (\"fiveam\") :components ((:file \"linked\")))
(asdf:defsystem \"fa-scope/implicit\" :depends-on (\"fiveam\") :components ((:file \"implicit\")))
(asdf:defsystem \"fa-scope/local\" :depends-on (\"fiveam\") :components ((:file \"local\")))
(asdf:defsystem \"fa-scope/extra\"
  :depends-on (\"fa-scope/implicit\") :components ((:file \"extra\")))
(asdf:defsystem \"fa-scope/all\" :depends-on (\"fa-scope/tests\"))")
             (write-file "unit.lisp"
                         "(defpackage #:fa-scope/tests (:use #:cl #:fiveam))
(in-package #:fa-scope/tests)
(def-suite :fa-scope)
(def-suite child :in :fa-scope)
(in-suite child)
(test green (push :unit cl-mcp/tests/test-runner/fiveam-test::*started*) (is (= 1 1)))
(def-suite :fa-scope/exact/sub)
(in-suite :fa-scope/exact/sub)
(test foreign (push :foreign cl-mcp/tests/test-runner/fiveam-test::*started*) (is (= 1 1)))")
             (write-file "red.lisp"
                         "(defpackage #:fa-scope.integration (:use #:cl #:fiveam))
(in-package #:fa-scope.integration)
(def-suite :other-fa-suite)
(in-suite :other-fa-suite)
(test red (push :integration cl-mcp/tests/test-runner/fiveam-test::*started*) (is (= 1 2)))")
             (write-file "implicit.lisp" (%implicit-tests "initial"))
             (write-file "extra.lisp"
                         "(in-package #:fa-scope/implicit)
(in-suite :fa-scope/implicit)
(test injected (push :foreign cl-mcp/tests/test-runner/fiveam-test::*started*) (is (= 1 1)))")
             (write-file "local.lisp"
                         "(defpackage #:fa-scope.local (:use #:cl #:fiveam))
(in-package #:fa-scope.local)
(def-suite :fa-scope/local)
(in-suite :fa-scope/local)
(test local (push :local cl-mcp/tests/test-runner/fiveam-test::*started*) (is (= 1 2)))")
             (write-file "linked.lisp"
                         "(defpackage #:fa-scope/linked (:use #:cl #:fiveam))
(in-package #:fa-scope/linked)
(def-suite :fa-scope/linked)
(in-suite :fa-scope/linked)
(test (linked :depends-on (and fa-scope/tests::green))
  (push :linked cl-mcp/tests/test-runner/fiveam-test::*started*)
  (is (= 1 1)))")
             (asdf:load-asd (merge-pathnames "fa-scope.asd" dir))
             (funcall thunk))
        (setf (symbol-value suites) original)
        (let ((packages (remove nil (mapcar #'find-package
                                            '(:fa-scope/tests :fa-scope.integration
                                              :fa-scope/linked :fa-scope/implicit
                                              :fa-scope.local)))))
          (dolist (name (uiop:symbol-call :fiveam :test-names))
            (when (or (member name '(:fa-scope :fa-scope/exact/sub :other-fa-suite
                                     :fa-scope/linked :fa-scope/implicit :fa-scope/local))
                      (member (symbol-package name) packages))
              (uiop:symbol-call :fiveam :rem-test name)))
          (mapc #'delete-package packages))
        (mapc #'asdf:clear-system '("fa-scope/all" "fa-scope/exact/sub" "fa-scope/integration"
                                    "fa-scope/extra" "fa-scope/implicit" "fa-scope/local"
                                    "fa-scope/linked" "fa-scope/tests" "fa-scope"))
        (uiop:delete-directory-tree dir :validate t)))))

(defun %check-unresolved (system &rest selection)
  (let ((result (apply #'run-tests system selection)))
    (ok (equal "unresolved" (gethash "framework" result)))
    (ok (zerop (gethash "passed" result)))
    (let ((failed (gethash "failed_tests" result)))
      (ok (and (plusp (length failed))
               (search "Hint:" (gethash "reason" (aref failed 0))))))
    (ok (null *started*) "no test started")))

(deftest fiveam-preloaded-sibling-never-runs
  (%call-with-fixture
   (lambda ()
     (%check-unresolved "fa-scope/integration")
     (asdf:load-system "fa-scope/tests")
     (%check-unresolved "fa-scope/integration")
     ;; A suite named exactly like the requested system still needs provenance.
     (%check-unresolved "fa-scope/exact/sub")
     (let ((result (run-tests "fa-scope/integration" :test "fa-scope.integration::red")))
       (ok (equal "fiveam" (gethash "framework" result)))
       (ok (eql 1 (gethash "failed" result)))
       (ok (equal '(:integration) *started*))))))

(deftest fiveam-checks-all-selected-tests-and-suites-before-running
  (%call-with-fixture
   (lambda ()
     (asdf:load-system "fa-scope/tests")
     (%check-unresolved "fa-scope/linked" :test "fa-scope/linked::linked")
     (%check-unresolved "fa-scope/integration" :test "fa-scope/tests::green")
     (%check-unresolved "fa-scope/integration" :test "fa-scope/tests::child")
     (%check-unresolved "fa-scope/integration"
                        :tests #("fa-scope.integration::red" "fa-scope/tests::green")))))

(deftest fiveam-accepts-child-suites-and-asdf-dependencies
  (%call-with-fixture
   (lambda ()
     (ok (= 1 (gethash "passed" (run-tests "fa-scope/tests"))))
     (ok (= 1 (gethash "passed" (run-tests "fa-scope/all"))))
     (dolist (name '("fa-scope/tests::child" "fa-scope/tests::green"))
       (ok (= 1 (gethash "passed" (run-tests "fa-scope/all" :test name)))))
     (ok (equal '(:unit :unit :unit :unit) *started*)))))

(deftest fiveam-discovers-only-selectable-tests
  (%call-with-fixture
   (lambda ()
     (asdf:load-system "fa-scope/integration")
     (let* ((system "fa-scope/all")
            (report (run-tests system :discover-only t))
            (names (gethash "tests" report)))
       (ok (equal "fiveam" (gethash "framework" report)))
       (ok (equal '("FA-SCOPE/TESTS::FOREIGN" "FA-SCOPE/TESTS::GREEN")
                  (coerce names 'list)))
       (ok (null *started*))
       ;; The test belongs to this file, but one dependency has no local source.
       (let ((linked (run-tests "fa-scope/linked" :discover-only t)))
         (ok (zerop (length (gethash "tests" linked))))
         (ok (null *started*)))
       (ok (= 1 (gethash "passed" (run-tests system :test (aref names 1)))))
       (ok (equal '(:unit) *started*))
       (setf *started* nil)
       (ok (= 2 (gethash "passed" (run-tests system :tests names))))
       (ok (equal '(:foreign :unit) (sort *started* #'string<)))))))

(deftest fiveam-recognizes-implicit-suites-across-reloads
  (%call-with-fixture
   (lambda ()
     (ok (= 1 (gethash "passed" (run-tests "fa-scope/implicit"))))
     (ok (= 1 (gethash "passed" (run-tests "fa-scope/implicit"))))
     (ok (= 1 (gethash "passed" (run-tests "fa-scope/implicit"
                                           :test "keyword::fa-scope/implicit"))))
     (ok (equal '(:initial :initial :initial) *started*)))))

(deftest fiveam-rejects-foreign-children-of-an-implicit-suite
  (%call-with-fixture
   (lambda ()
     ;; The foreign file adds a test to the same suite in the same package.
     (asdf:load-system "fa-scope/extra")
     (%check-unresolved "fa-scope/implicit")
     (%check-unresolved "fa-scope/implicit" :test "keyword::fa-scope/implicit"))))

(deftest fiveam-ignores-deleted-children-of-a-retained-suite
  (%call-with-fixture
   (lambda ()
     (asdf:load-system "fa-scope/implicit")
     (with-open-file (out (asdf:system-relative-pathname "fa-scope" "implicit.lisp")
                          :direction :output :if-exists :supersede)
       (write-string (%implicit-tests "renamed") out))
     (ok (= 1 (gethash "passed" (run-tests "fa-scope/implicit"))))
     (ok (equal '(:renamed) *started*))
     (let ((*started* nil))
       (%check-unresolved "fa-scope/implicit" :test "fa-scope/implicit::initial")))))

(deftest fiveam-runs-a-local-suite-despite-foreign-name-matches
  (%call-with-fixture
   (lambda ()
     (asdf:load-system "fa-scope/tests")
     (let ((result (run-tests "fa-scope/local")))
       (ok (equal "fiveam" (gethash "framework" result)))
       (ok (= 1 (gethash "failed" result)))
       (ok (null (gethash "unreached_tests" result)))
       (ok (null (gethash "suites_outside_root" result)))
       (ok (equal '(:local) *started*))))))
