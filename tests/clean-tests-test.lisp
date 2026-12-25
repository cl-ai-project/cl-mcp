;;;; tests/clean-tests-test.lisp
;;;; Process tier. Keep a real session alive across a saved-source check.

(defpackage #:cl-mcp/tests/clean-tests-test
  ;; Registered in tests.lisp via *process-tier-suites* because this starts workers.
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok #:skip)
  (:import-from #:cl-mcp/src/http)
  (:import-from #:cl-mcp/src/pool #:find-session-worker #:shutdown-pool #:*max-pool-size*)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/protocol #:make-state #:process-json-line)
  (:import-from #:cl-mcp/src/proxy #:*use-worker-pool* #:proxy-to-worker #:cancel-request)
  (:import-from #:cl-mcp/src/request-lifecycle #:find-request)
  (:import-from #:cl-mcp/src/state #:*current-session-id* #:*transport-session-id*
                #:protocol-version)
  (:import-from #:cl-mcp/src/test-runner/clean)
  (:import-from #:cl-mcp/src/test-runner/image #:compare-test-image)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:import-from #:cl-mcp/src/utils/sanitize #:encode-json-line)
  (:import-from #:cl-mcp/tests/test-helpers #:with-pool #:spawn-available-p)
  (:shadowing-import-from #:cl-mcp/tests/client-json #:parse))

(in-package #:cl-mcp/tests/clean-tests-test)

(declaim (optimize (safety 3) (debug 3)))

(defun %write-file (name text)
  (let ((path (merge-pathnames name *project-root*)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede
                              :if-does-not-exist :create)
      (write-line text out))))

(defun %fixture (name)
  (%write-file "clmcp-drift.asd"
               "(defsystem \"clmcp-drift\" :depends-on (\"rove\")
                  :components ((:file \"checks\")))")
  (%write-file "clmcp-drift-extra.asd" "(defsystem \"clmcp-drift-extra\")")
  (%write-file "checks.lisp"
               (format nil "(defpackage #:clmcp-drift (:use #:cl #:rove))
(in-package #:clmcp-drift)
(eval-when (:compile-toplevel) (dotimes (i 24) (warn 'style-warning)))
(defun ~A () 42)
(defclass sample () ())
(defgeneric read-value (x))
(defmethod read-value ((x integer)) x)
(deftest from-disk (ok (= 42 (old-name))))
(deftest other (ok (= 1 (read-value 1))))" name)))

(defun %reply (state &rest options)
  (let* ((args (apply #'make-ht "system" "clmcp-drift" options))
         (request (make-ht "jsonrpc" "2.0" "id" 318 "method" "tools/call"
                           "params" (make-ht "name" "run-tests" "arguments" args)))
         (reply (parse (process-json-line (encode-json-line request) state)))
         (result (gethash "result" reply)))
    (unless result
      (error "No run-tests response in ~A" (encode-json-line reply)))
    result))

(defun %run (state &rest options)
  (let ((reply (apply #'%reply state options)))
    (unless (gethash "structuredContent" reply)
      (error "No test report in ~A" (encode-json-line reply)))
    (gethash "structuredContent" reply)))

(defun %in-session (code)
  (let ((reply (proxy-to-worker 7 "worker/eval" (make-ht "code" code))))
    (when (or (gethash "isError" reply) (gethash "error_context" reply))
      (error "Fixture evaluation failed: ~A" (encode-json-line reply)))
    reply))

(defun %verify-mismatch (report)
  (let ((summary (gethash "summary" report))
        (drift (gethash "image_drift" report)))
    (ok (gethash "clean" report))
    (ok (equal "fail" (gethash "verdict" report)) summary)
    (ok (eql 1 (gethash "failed" report)))
    (ok (eql 0 (gethash "passed" report)) "the selected test ran alone")
    (ok (search "OLD-NAME" (string-upcase (encode-json-line (gethash "load_warnings" report)))))
    (ok (> (gethash "load_warning_count" report) 20))
    (ok (= 20 (length (gethash "load_warnings" report))))
    (ok (search "OLD-NAME" (string-upcase summary)))
    (ok (search "Saved source" summary))
    (ok (not (search "object_id" (encode-json-line report))))
    (ok (not (search "object-id:" summary)))
    (ok (and drift (equal "compared" (gethash "status" drift))))
    (loop for (field needle) in '(("functions" "OLD-NAME") ("macros" "LIVE-MACRO")
                                  ("methods" "STRING") ("methods" "PRINT-OBJECT")
                                  ("methods" "WITH-QUALIFIER 3")
                                  ("exports" "ONLY-EXPORTED") ("exports" "LIVE-ONLY")
                                  ("uses" "CLMCP-LIVE-USE") ("systems" "clmcp-drift-extra"))
          do (ok (and drift (some (lambda (s) (search needle s)) (gethash field drift)))
                 field))
    (ok (eql 1 (gethash "packages_checked" drift)) "exclude unrelated REPL packages")
    (ok (equalp #("clmcp-drift-extra") (gethash "systems" drift))
        (encode-json-line drift))
    (ok (not (search "INTEGER" (encode-json-line drift)))
        "an unchanged method must not be reported")
    (ok (not (search "NEW-NAME" (encode-json-line drift)))
        "a definition only on disk is not an image-only definition")))

(defun %cancel-verification (state &key shutdown delete)
  ;; Only the disposable worker should receive the cancellation.
  (let* ((root *project-root*)
         (started (merge-pathnames "entered" root))
         (session *current-session-id*)
         (live (find-session-worker session))
         (result nil))
    (%write-file "checks.lisp"
                 (format nil "(defpackage #:clmcp-drift (:use #:cl #:rove))
(in-package #:clmcp-drift)
(deftest waiting
  (with-open-file (out ~S :direction :output) (write-line \"entered\" out))
  (sleep 15))" started))
    (when (probe-file started) (delete-file started))
    (let ((thread
            (sb-thread:make-thread
             (lambda ()
               (let ((*project-root* root)
                     (*use-worker-pool* t)
                     (*current-session-id* session)
                     (*transport-session-id* session))
                 (setf result (%reply state "clean" t))))
             :name "verify-saved-source")))
      (unwind-protect
           (progn
             (loop repeat 600
                   until (or (probe-file started) (not (sb-thread:thread-alive-p thread)))
                   do (sleep 0.05))
             (ok (probe-file started))
             (let* ((*current-session-id* "another-session")
                    (*transport-session-id* *current-session-id*)
                    (denied (%reply state "clean" t)))
               (ok (gethash "isError" denied))
               (ok (equal "not-executed" (gethash "execution_status" denied)))
               (ok (search "Another saved-source check" (encode-json-line denied))))
             (cond (shutdown (shutdown-pool))
                   (delete (ok (cl-mcp/src/http::delete-session session)))
                   (t (ok (eq :stopping (cancel-request 318 session)))))
             (sb-thread:join-thread thread :timeout 5 :default nil)
             (ok (not (sb-thread:thread-alive-p thread)))
             (ok (and result (gethash "isError" result)))
             (ok (and result (equal "execution-unknown" (gethash "execution_status" result))))
             (ok (null (find-request session 318)))
             (unless (or shutdown delete)
               (ok (eq live (find-session-worker session)))
               (ok (search "42" (encode-json-line (%in-session "(clmcp-drift::old-name)"))))))
        (when (sb-thread:thread-alive-p thread)
          (cancel-request 318 session)
          (sb-thread:join-thread thread :timeout 30 :default nil))))))

(defun %without-session (state)
  ;; A first call must not acquire a session worker. Outputs outside
  ;; the project must also retain their directory tree in the private cache.
  (%write-file "checks.lisp"
               "(defpackage #:clmcp-drift (:use #:cl #:rove))
(in-package #:clmcp-drift)
(eval-when (:compile-toplevel)
  (let* ((cache cl-mcp/src/worker/fasl-cache:*worker-fasl-cache*)
         (a (asdf:apply-output-translations #P\"/tmp/one/checks.fasl\"))
         (b (asdf:apply-output-translations #P\"/tmp/two/checks.fasl\")))
    (assert (and (uiop:subpathp a cache) (uiop:subpathp b cache) (not (equal a b))))))
(deftest only (error \"discovery must not run this\"))")
  (let ((discovery (%run state "clean" t "discover_only" t)))
    (ok (equal "discovered" (gethash "verdict" discovery)) (gethash "summary" discovery))
    (ok (eql 1 (gethash "discovered" discovery)))
    (ok (equal "unavailable" (gethash "status" (gethash "image_drift" discovery))))
    (ok (not (find-session-worker *current-session-id*))))
  (%write-file "checks.lisp" "(eval-when (:compile-toplevel) (error \"cold failure\"))")
  (let ((failed (%run state "clean" t)))
    (ok (equal "load-failed" (gethash "verdict" failed)))
    (ok (search "cold failure" (gethash "summary" failed)))
    (ok (equal "unavailable" (gethash "status" (gethash "image_drift" failed))))
    (ok (not (find-session-worker *current-session-id*)))))

(deftest inline-snapshot-excludes-the-server
  (let* ((*use-worker-pool* nil)
         (image (cl-mcp/src/test-runner/clean::%snapshot nil "absent-project"))
         (systems (gethash "systems" image)))
    (ok (find "cl-mcp/tests/test-helpers" systems :test #'equal))
    (ok (not (find "cl-mcp/server" systems :test #'equal)))
    (ok (not (find "cl-mcp/src/lisp-edit-form" systems :test #'equal)))))

(defun %nested-run (state)
  (%write-file "checks.lisp"
               "(defpackage #:clmcp-drift (:use #:cl #:rove))
(in-package #:clmcp-drift)
(eval-when (:compile-toplevel) (warn 'style-warning))
(deftest nested
  (ok (hash-table-p
       (cl-mcp/src/test-runner-core:run-tests \"clmcp-drift-extra\" :discover-only t))))")
  (let ((report (%run state "clean" t)))
    (ok (equal "pass" (gethash "verdict" report)) (gethash "summary" report))
    (ok (search "undeclared" (gethash "summary" report)))
    (ok (plusp (gethash "load_warning_count" report 0)))
    (ok (equal "compared" (gethash "status" (gethash "image_drift" report))))))

(defun %delete-verification-session ()
  (let* ((session (cl-mcp/src/http::create-session))
         (*current-session-id* (cl-mcp/src/http::http-session-id session))
         (state (cl-mcp/src/http::http-session-state session)))
    (setf (protocol-version state) "2025-11-25")
    (unwind-protect
         (%cancel-verification state :delete t)
      (cl-mcp/src/http::delete-session *current-session-id*))))

(defun %timeout-in-test (state)
  ;; An uninterruptible test may outlive the deadline, but the load
  ;; finished and we can still report its warnings.
  (%write-file "checks.lisp"
               "(defpackage #:clmcp-drift (:use #:cl #:rove))
(in-package #:clmcp-drift)
(eval-when (:compile-toplevel) (warn 'style-warning))
(deftest stuck (sb-sys:without-interrupts (sleep 45)) (ok t))")
  (let ((report (%run state "clean" t "timeout_seconds" 15)))
    (ok (equal "timeout" (gethash "verdict" report)) (gethash "summary" report))
    (ok (plusp (gethash "load_warning_count" report 0)))
    (ok (equal "compared" (gethash "status" (gethash "image_drift" report))))))

(deftest same-primary-name-does-not-imply-dependency
  (let* ((image (make-ht "systems" #("ghost" "ghost/tests" "bootstrap")))
         (comparison (compare-test-image "ghost/tests" image '("bootstrap"))))
    (ok (equalp #("ghost") (gethash "systems" comparison)))))

(deftest saved-source-check-preserves-the-repl
  (if (not (spawn-available-p))
      (skip "Worker spawning is unavailable")
      (let* ((*use-worker-pool* t)
             (*current-session-id* "saved-source")
             (*max-pool-size* 2)
             (*project-root*
               (merge-pathnames (format nil "clmcp-check-~36R/"
                                        (random most-positive-fixnum (make-random-state t)))
                                (uiop:temporary-directory)))
             (state (make-state)))
        (setf (protocol-version state) "2025-11-25")
        (unwind-protect
             (with-pool ()
               (%fixture "old-name")
               (%without-session state)
               (%fixture "old-name")
               (ok (equal "pass" (gethash "verdict" (%run state))))
               (%fixture "new-name")
               (let ((warm (%run state)))
                 (ok (equal "pass" (gethash "verdict" warm)) (gethash "summary" warm))
                 (ok (not (gethash "image_drift" warm))))
               (let* ((worker (find-session-worker *current-session-id*))
                      (saved
                        (%in-session
                         "(progn
                            (defpackage #:clmcp-drift (:use #:cl #:rove) (:export #:live-only))
                            (defpackage #:unrelated (:use #:cl) (:export #:unrelated))
                            (define-method-combination clmcp-drift::comb () ((ms *))
                              `(call-method ,(first ms)))
                            (defgeneric clmcp-drift::with-qualifier (x)
                              (:method-combination clmcp-drift::comb))
                            (defmethod clmcp-drift::with-qualifier 3 ((x string)) x)
                            (defmacro clmcp-drift::live-macro () 42)
                            (defmethod clmcp-drift::read-value ((x string)) x)
                            (defmethod print-object ((x clmcp-drift::sample) stream)
                              (call-next-method))
                            (export 'clmcp-drift::only-exported :clmcp-drift)
                            (use-package (make-package :clmcp-live-use) :clmcp-drift)
                            (asdf:load-system \"clmcp-drift-extra\")
                            (list :keep-me))"))
                      (id (gethash "result_object_id" saved)))
                 (ok (stringp id))
                 (%verify-mismatch
                  (%run state "clean" t "test" "clmcp-drift::from-disk"))
                 (ok (eq worker (find-session-worker *current-session-id*)))
                 (ok (search "KEEP-ME"
                             (string-upcase
                              (encode-json-line
                               (proxy-to-worker 8 "worker/inspect-object" (make-ht "id" id))))))
                 (ok (search "42" (encode-json-line (%in-session "(clmcp-drift::old-name)"))))
                 (ok (search "LIVE-MACRO"
                             (string-upcase
                              (encode-json-line
                               (%in-session "(macro-function 'clmcp-drift::live-macro)")))))
                 (let* ((*max-pool-size* 1)
                        (reply (%reply state "clean" t)))
                   (ok (gethash "isError" reply))
                   (ok (equal "not-executed" (gethash "execution_status" reply)))
                   (ok (eq worker (find-session-worker *current-session-id*)))))
               (%nested-run state)
               (%timeout-in-test state)
               (%delete-verification-session)
               (%cancel-verification state)
               (%cancel-verification state :shutdown t))
          (uiop:delete-directory-tree *project-root* :validate t :if-does-not-exist :ignore)))))
