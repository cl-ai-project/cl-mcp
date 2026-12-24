;;;; tests/system-loader-test.lisp

(defpackage #:cl-mcp/tests/system-loader-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/tests/test-helpers
                #:call-with-late-warning-project)
  (:import-from #:cl-mcp/src/system-loader
                #:load-system)
  (:import-from #:cl-mcp/src/system-loader-core
                #:%load-with-timeout)
  (:import-from #:cl-mcp/src/tools/helpers
                #:transient-error)
  (:import-from #:cl-mcp/src/tools/response-builders
                #:build-load-system-response)
  (:import-from #:cl-mcp/src/utils/request-debugger-boundary
                #:*request-debugger-boundary-active*
                #:request-debugger-escape-error-p
                #:request-debugger-escape-error-display-text))

(in-package #:cl-mcp/tests/system-loader-test)

(define-condition loader-boundary-condition (condition)
  ()
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (write-string "loader debugger snapshot" stream))))

(deftest load-debugger-escape-keeps-error-result
  (let ((*request-debugger-boundary-active* t))
    (multiple-value-bind (result timed-out-p errored-p leaked-p)
        (%load-with-timeout
         (lambda () (invoke-debugger (make-condition 'loader-boundary-condition)))
         2)
      (ok errored-p)
      (ok (not timed-out-p))
      (ok (not leaked-p))
      (ok (request-debugger-escape-error-p (first result)))
      (let ((text (request-debugger-escape-error-display-text (first result))))
        (ok (search "LOADER-BOUNDARY-CONDITION" text))
        (ok (search "loader debugger snapshot" text))))))

(deftest load-debugger-escape-uses-existing-error-response
  (let ((*request-debugger-boundary-active* t)
        (cl-mcp/src/system-loader-core:*system-load-lock-wrapper*
          (lambda (thunk)
            (declare (ignore thunk))
            (invoke-debugger (make-condition 'loader-boundary-condition)))))
    (let ((response (load-system "cl-mcp" :force nil :timeout-seconds 2)))
      (ok (equal "error" (gethash "status" response)))
      (ok (search "LOADER-BOUNDARY-CONDITION" (gethash "message" response)))
      (ok (search "loader debugger snapshot" (gethash "message" response)))
      (ok (null (gethash "load_not_started" response))))))

(deftest load-system-basic
  (testing "loads an already-available system and returns structured result"
    (let ((ht (load-system "cl-mcp" :force nil)))
      (ok (hash-table-p ht))
      (ok (string= (gethash "status" ht) "loaded"))
      (ok (string= (gethash "system" ht) "cl-mcp"))
      (ok (integerp (gethash "duration_ms" ht)))
      (ok (integerp (gethash "warnings" ht))))))

(deftest load-system-force-reload
  (testing "force=true clears and reloads the system"
    (let ((ht (load-system "cl-mcp" :force t)))
      (ok (hash-table-p ht))
      (ok (string= (gethash "status" ht) "loaded"))
      (ok (eq t (gethash "forced" ht))))))

(deftest load-system-nonexistent
  (testing "returns error status for nonexistent system"
    (let ((ht (load-system "nonexistent-system-that-does-not-exist-12345"
                           :force nil)))
      (ok (hash-table-p ht))
      (ok (string= (gethash "status" ht) "error"))
      (ok (stringp (gethash "message" ht))))))

(deftest load-system-timeout
  (testing "returns timeout status when worker is still running at deadline"
    ;; Use %load-with-timeout directly with a thunk that sleeps well beyond
    ;; the polling window to guarantee the worker is still alive at deadline.
    (multiple-value-bind (result-list timed-out-p errored-p)
        (%load-with-timeout
         (lambda () (sleep 10) :never-reached)
         0.05)
      (ok timed-out-p "should report timeout")
      (ok (not errored-p))
      (ok (null result-list)))))

(deftest load-system-clear-fasls-flag
  (testing "clear_fasls flag is reflected in response"
    (let ((ht (load-system "cl-mcp" :force t :clear-fasls nil)))
      (ok (hash-table-p ht))
      (ok (string= (gethash "status" ht) "loaded"))
      (ok (null (gethash "clear_fasls" ht))))))

(deftest load-system-warning-fields
  (testing "warning fields are properly typed in response"
    ;; Verify the warning-related fields exist and have correct types.
    ;; An already-loaded system should produce zero warnings.
    (let ((ht (load-system "cl-mcp" :force nil)))
      (ok (hash-table-p ht))
      (ok (string= (gethash "status" ht) "loaded"))
      (ok (integerp (gethash "warnings" ht)))
      (ok (zerop (gethash "warnings" ht)))
      ;; No warning_details key when warnings are zero
      (ok (null (gethash "warning_details" ht))))))

(deftest load-system-timeout-is-an-error
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "status" ht) "timeout"
          (gethash "message" ht) "Load timed out after 1.00 seconds")
    (let ((result (build-load-system-response "demo" ht)))
      (ok (eq t (gethash "isError" result)))
      (ok (equal "timeout" (gethash "status" result)))
      (ok (equal (gethash "message" result)
                 (gethash "text" (aref (gethash "content" result) 0))))
      (ok (not (nth-value 1 (gethash "forced" result))))
      (ok (not (nth-value 1 (gethash "clear_fasls" result)))))))

(deftest load-system-response-includes-warning-text
  (testing "build-load-system-response inlines warning_details in content text"
    ;; Build a fake load-system core result with warnings captured.
    ;; build-load-system-response should render them into content[].text
    ;; (the only field MCP clients display), not just the structured
    ;; warning_details field.
    (let ((ht (make-hash-table :test #'equal)))
      (setf (gethash "status" ht) "loaded"
            (gethash "system" ht) "fake-system"
            (gethash "duration_ms" ht) 42
            (gethash "warnings" ht) 1
            (gethash "warning_details" ht)
            "redefining FOO in DEFUN")
      (let* ((built (cl-mcp/src/tools/response-builders:build-load-system-response
                     "fake-system" ht))
             (content (gethash "content" built))
             (text (and (vectorp content)
                        (plusp (length content))
                        (gethash "text" (aref content 0)))))
        (ok (stringp text))
        (ok (search "System fake-system loaded successfully" text))
        (ok (search "(1 warning)" text))
        ;; The actual warning message must now be visible in content text.
        (ok (search "redefining FOO" text))))))

(deftest load-system-response-truncates-long-warnings
  (testing "warning text longer than the cap is truncated with a marker"
    (let ((ht (make-hash-table :test #'equal))
          (long-text (make-string 3000 :initial-element #\W)))
      (setf (gethash "status" ht) "loaded"
            (gethash "system" ht) "fake-system"
            (gethash "duration_ms" ht) 1
            (gethash "warnings" ht) 1
            (gethash "warning_details" ht) long-text)
      (let* ((built (cl-mcp/src/tools/response-builders:build-load-system-response
                     "fake-system" ht))
             (content (gethash "content" built))
             (text (gethash "text" (aref content 0))))
        (ok (stringp text))
        (ok (search "more characters truncated" text))))))

(deftest load-system-force-false-no-clear
  (testing "force=false skips clearing and uses quickload"
    (let ((ht (load-system "cl-mcp" :force nil)))
      (ok (hash-table-p ht))
      (ok (string= (gethash "status" ht) "loaded"))
      (ok (null (gethash "forced" ht))))))

(deftest timeout-returns-completed-work
  (testing "worker completing within polling granularity returns success, not timeout"
    ;; timeout=0.001s → ceiling(0.001/0.05)=1 → effective deadline ≈ 50ms.
    ;; Worker sleeps 10ms, exceeding the nominal 1ms timeout but finishing
    ;; well before the 50ms polling deadline, leaving about 40ms of slack.
    (multiple-value-bind (result-list timed-out-p errored-p)
        (%load-with-timeout
         (lambda () (sleep 0.01) :done)
         0.001)
      (ok (not timed-out-p) "completed work should not be reported as timeout")
      (ok (not errored-p))
      (ok (equal result-list '(:done))))))

(deftest load-system-force-preserves-local-asd-registration
  (testing "force=true re-registers locally-loaded systems after clear-system"
    ;; The system is registered through ASDF:LOAD-ASD alone. Its .asd file
    ;; lives outside the ASDF source registry's search path.
    (let* ((tmp-dir (uiop:ensure-directory-pathname
                     (uiop:merge-pathnames*
                      (format nil "cl-mcp-test-local-~A/" (get-universal-time))
                      (uiop:temporary-directory))))
           (asd-path (uiop:merge-pathnames* "cl-mcp-test-local.asd" tmp-dir))
           (system-name "cl-mcp-test-local"))
      (unwind-protect
           (progn
             ;; Create a minimal .asd file in a fresh temp directory.
             (ensure-directories-exist tmp-dir)
             (with-open-file (s asd-path :direction :output
                                         :if-exists :supersede)
               (format s "(asdf:defsystem ~S :description \"test\" :components ())~%"
                       system-name))
             ;; Register it locally (not on ASDF search path).
             (asdf:load-asd asd-path)
             (ok (asdf:find-system system-name nil)
                 "system should be registered after load-asd")
             (let ((ht (load-system system-name :force t)))
               (ok (hash-table-p ht))
               (ok (string= "loaded" (gethash "status" ht))
                   "force=true should not lose local .asd registration")))
        ;; Cleanup: remove from registry and delete temp files.
        (ignore-errors (asdf:clear-system system-name))
        (ignore-errors (uiop:delete-directory-tree tmp-dir :validate t))))))

(deftest suppress-redefinition-warning-predicate
  (testing "%redefinition-warning-p recognizes the printed SBCL shape"
    (ok (cl-mcp/src/warning-records::%redefinition-warning-p
         (make-condition 'simple-warning
                         :format-control "redefining FOO in DEFUN")))
    (ok (not (cl-mcp/src/warning-records::%redefinition-warning-p
              (make-condition 'simple-warning
                              :format-control "variable X unused")))))
  (testing "textual fallback requires ' in ' to avoid false positives"
    (ok (not (cl-mcp/src/warning-records::%redefinition-warning-p
              (make-condition 'simple-warning
                              :format-control "redefining makes no sense"))))
    (ok (not (cl-mcp/src/warning-records::%redefinition-warning-p
              (make-condition 'simple-warning
                              :format-control "not a redefining at all")))))
  #+sbcl
  (testing "primary typep path recognizes a real SBCL redefinition warning"
    (let ((cls (find-class 'sb-kernel:redefinition-warning nil)))
      (ok cls "sb-kernel:redefinition-warning class is present on SBCL")
      (let ((captured nil))
        (handler-bind ((warning
                         (lambda (w)
                           (push w captured)
                           (muffle-warning w))))
          (eval '(defun %rfp-typep-probe () 1))
          (eval '(defun %rfp-typep-probe () 2)))
        (let ((hit (find-if (lambda (w) (typep w cls)) captured)))
          (ok hit "handler-bind captured a sb-kernel:redefinition-warning")
          (when hit
            (ok (cl-mcp/src/warning-records::%redefinition-warning-p hit)
                "primary typep branch of %redefinition-warning-p matches")))))))

(deftest suppress-redefinition-warning-filter-behavior
  (testing "%call-with-suppressed-output drops redefining-warnings and keeps the rest"
    (multiple-value-bind (result warning-count details)
        (cl-mcp/src/system-loader-core::%call-with-suppressed-output
         (lambda ()
           (warn "redefining FOO in DEFUN")
           (warn "redefining BAR in DEFMACRO")
           (warn "something real and bad")
           :done))
      (ok (eq result :done))
      (ok (= warning-count 1))
      (ok (null (search "redefining FOO" details)))
      (ok (search "something real" details)))))

(deftest redefinition-notices-are-dropped-and-other-warnings-kept
  ;; Redefining is ordinary Common Lisp development, and a reload exists to
  ;; do it: every redefinition notice is dropped -- a first load's, a
  ;; reload's, another file's -- and no other warning is touched.  Each case
  ;; is first run bare, to show SBCL does signal the notices it drops.
  (let ((root (uiop:ensure-directory-pathname
               (uiop:merge-pathnames*
                (format nil "clmcp-redef-~36R/"
                        (random most-positive-fixnum (make-random-state t)))
                (uiop:temporary-directory))))
        (package-name "CLMCP-REDEF-PROBE"))
    (labels ((write-file* (name text)
               (let ((path (uiop:merge-pathnames* name root)))
                 (ensure-directories-exist path)
                 (with-open-file (out path :direction :output :if-exists :supersede)
                   (write-string text out))
                 path))
             (source (text)
               (format nil "(in-package #:clmcp-redef-probe)~%~A~%" text))
             (fresh-package ()
               (ignore-errors (delete-package package-name))
               (make-package package-name :use '(#:cl)))
             (bare (thunk)
               ;; The redefinition notices THUNK signals, counted and muffled.
               (let ((count 0)
                     (*error-output* (make-broadcast-stream)))
                 (handler-bind ((warning (lambda (w)
                                           (when (typep w 'sb-kernel:redefinition-warning)
                                             (incf count))
                                           (muffle-warning w))))
                   (funcall thunk))
                 count))
             (suppressed (thunk)
               (multiple-value-bind (result count details)
                   (cl-mcp/src/system-loader-core::%call-with-suppressed-output
                    (lambda ()
                      (let ((*error-output* (make-broadcast-stream)))
                        (funcall thunk))))
                 (declare (ignore result))
                 (values count details))))
      (unwind-protect
           (let* ((a (write-file* "a.lisp" (source "(defun probe () 1)
(defmacro probe-macro () 1)
(defgeneric probe-gf (x))
(defmethod probe-gf ((x integer)) x)")))
                  (b (write-file* "b.lisp" (source "(defun probe () 2)")))
                  (other (write-file* "other.lisp" (source "(defun dup () 1)
(defun dup () 2)
(defun calls-missing () (clmcp-redef-missing-function))")))
                  (load-a (lambda () (load (compile-file a))))
                  (reload-a (lambda () (load (compile-file-pathname a))))
                  (load-b (lambda () (load (compile-file b)))))
             (testing "a first load: compile-file defines the macro, the fasl again"
               (fresh-package)
               (ok (plusp (bare load-a)) "SBCL signals it")
               (fresh-package)
               (multiple-value-bind (count details) (suppressed load-a)
                 (ok (zerop count) (format nil "dropped (~A)" details))))
             (testing "a reload"
               (ok (<= 4 (bare reload-a)) "SBCL signals one per definition")
               (multiple-value-bind (count details) (suppressed reload-a)
                 (ok (zerop count) (format nil "dropped (~A)" details))))
             (testing "another file's redefinition"
               (ok (= 1 (bare load-b)) "SBCL signals it")
               (bare reload-a)
               (multiple-value-bind (count details) (suppressed load-b)
                 (ok (zerop count) (format nil "dropped (~A)" details))))
             (testing "warnings of other kinds are kept"
               (multiple-value-bind (count details)
                   (suppressed (lambda () (load (compile-file other))))
                 (ok (not (search "redefining" details))
                     (format nil "the second DUP's notice is dropped (~A)" details))
                 (ok (search "Duplicate definition" details) "Duplicate definition is kept")
                 (ok (search "CLMCP-REDEF-MISSING-FUNCTION" details)
                     "an undefined function is kept")
                 (ok (<= 2 count) (format nil "and counted (~A)" details)))))
        (ignore-errors (delete-package package-name))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))

(define-condition loader-probe-warning (warning)
  ()
  (:report "loader probe: a full warning"))

(define-condition loader-probe-style-warning (style-warning)
  ()
  (:report "loader probe: a style warning"))

(defun %call-with-probe-files (files thunk)
  "Write FILES, an alist of (name . text), into a fresh temporary directory, call
THUNK with a function from a name to its path, and remove the directory.  The
package CLMCP-WARN-PROBE exists, empty, for the files to be in."
  (let ((root (uiop:ensure-directory-pathname
               (uiop:merge-pathnames*
                (format nil "clmcp-warn-~36R/"
                        (random most-positive-fixnum (make-random-state t)))
                (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (ignore-errors (delete-package "CLMCP-WARN-PROBE"))
           (make-package "CLMCP-WARN-PROBE" :use '(#:cl))
           (loop for (name . text) in files
                 for path = (uiop:merge-pathnames* name root)
                 do (ensure-directories-exist path)
                    (with-open-file (out path :direction :output :if-exists :supersede
                                              :external-format :utf-8)
                      (write-string text out)))
           (funcall thunk (lambda (name) (uiop:merge-pathnames* name root))))
      (ignore-errors (delete-package "CLMCP-WARN-PROBE"))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(defun %suppressed (thunk)
  "Call THUNK under %CALL-WITH-SUPPRESSED-OUTPUT.  Return THUNK's values as a
list, and the warning records."
  (multiple-value-bind (result count details stderr records)
      (cl-mcp/src/system-loader-core::%call-with-suppressed-output
       (lambda () (multiple-value-list (funcall thunk))))
    (declare (ignore count details stderr))
    (values result records)))

(deftest a-full-warning-is-left-to-the-compiler
  ;; compile-file's failure flag is what ASDF fails a build on.  A handler that
  ;; muffles a full WARNING clears it, and load-system then loads what ASDF --
  ;; and run-tests -- refuse.
  (%call-with-probe-files
   '(("full.lisp" . "(in-package #:clmcp-warn-probe)
(defun two-arguments (a b) (+ a b))
(defun wrong-arity () (two-arguments 1 2 3))
")
     ("style.lisp" . "(in-package #:clmcp-warn-probe)
(defun unused-argument (x y) (* x 2))
"))
   (lambda (path)
     (testing "a full warning: the compile is reported as failed"
       (let ((values (%suppressed (lambda () (compile-file (funcall path "full.lisp"))))))
         (ok (eq t (third values)) "failure-p")))
     (testing "a style warning: the compile is reported as clean"
       (let ((values (%suppressed (lambda () (compile-file (funcall path "style.lisp"))))))
         (ok (null (second values)) "warnings-p")
         (ok (null (third values)) "failure-p"))))))

(deftest a-warning-is-recorded-with-its-class-and-severity
  (multiple-value-bind (values records)
      (%suppressed (lambda ()
                     (warn 'loader-probe-warning)
                     (warn 'loader-probe-style-warning)
                     :done))
    (ok (equal '(:done) values))
    (ok (= 2 (length records)))
    (let ((full (first records))
          (style (second records)))
      (ok (equal "warning" (gethash "severity" full)))
      (ok (equal "CL-MCP/TESTS/SYSTEM-LOADER-TEST::LOADER-PROBE-WARNING"
                 (gethash "class" full)))
      (ok (equal "loader probe: a full warning" (gethash "message" full)))
      (ok (null (gethash "file" full)) "signalled outside a compile: no place")
      (ok (equal "style-warning" (gethash "severity" style)))
      (ok (equal "loader probe: a style warning" (gethash "message" style))))))

(deftest a-compile-time-warning-is-recorded-with-its-place
  ;; The first line is in Japanese: SBCL gives the place in octets, and a
  ;; position read as characters lands on another line.
  (%call-with-probe-files
   '(("place.lisp" . ";;;; 警告の位置を数える — 日本語のコメントが先頭にあるファイル
(in-package #:clmcp-warn-probe)

(defun unused-argument (x y)
  (* x 2))

;;; A comment between two forms: the place is the form's, not the comment's.
(defun two-arguments (a b)
  (+ a b))

(defun wrong-arity ()
  (two-arguments 1 2 3))
"))
   (lambda (path)
     (multiple-value-bind (values records)
         (%suppressed (lambda () (compile-file (funcall path "place.lisp"))))
       (declare (ignore values))
       (ok (= 2 (length records)))
       (let ((style (first records))
             (full (second records)))
         (ok (equal "style-warning" (gethash "severity" style)))
         (ok (eql 4 (gethash "line" style)))
         (ok (equal "(defun unused-argument)" (gethash "form" style)))
         (ok (search "place.lisp" (gethash "file" style)))
         (ok (equal "warning" (gethash "severity" full)))
         (ok (eql 11 (gethash "line" full)))
         (ok (equal "(defun wrong-arity)" (gethash "form" full))))))))

(deftest only-a-full-warning-from-inside-a-compile-is-marked-as-failing-it
  ;; COMPILE-FILE reports failure for a full warning signalled while it runs,
  ;; and for no other.  That, not having a place, is what tells the warning a
  ;; file was refused for from one that merely came earlier.
  (%call-with-probe-files
   '(("compiling.lisp" . "(in-package #:clmcp-warn-probe)
(eval-when (:compile-toplevel)
  (warn 'cl-mcp/tests/system-loader-test::loader-probe-warning))
(defun unused-argument (x y) (* x 2))
")
     ("loading.lisp" . "(in-package #:clmcp-warn-probe)
(warn 'cl-mcp/tests/system-loader-test::loader-probe-warning)
")
     ("deferred.lisp" . "(in-package #:clmcp-warn-probe)
(defun reads-undefined () (list *clmcp-warn-never-defined*))
"))
   (lambda (path)
     (flet ((marked-p (record)
              (eq t (gethash "fails_compile" record))))
       (testing "a full warning signalled while the file compiles"
         (multiple-value-bind (values records)
             (%suppressed (lambda () (compile-file (funcall path "compiling.lisp"))))
           (ok (eq t (third values)) "the compile is reported as failed")
           (ok (equal '("warning" "style-warning")
                      (mapcar (lambda (record) (gethash "severity" record)) records)))
           (ok (marked-p (first records)) "and the warning is marked")
           (ok (not (marked-p (second records))) "a style warning never is")))
       (testing "the same warning signalled while a file loads"
         (multiple-value-bind (values records)
             (%suppressed (lambda () (load (funcall path "loading.lisp"))))
           (declare (ignore values))
           (ok (equal "warning" (gethash "severity" (first records))))
           (ok (not (marked-p (first records))))))
       (testing "an undefined variable, reported when the unit ends"
         ;; In a unit of its own, as ASDF's plan compiles every file: alone,
         ;; COMPILE-FILE is the outermost unit and reports the variable
         ;; before it returns.
         (multiple-value-bind (values records)
             (%suppressed (lambda ()
                            (with-compilation-unit ()
                              (compile-file (funcall path "deferred.lisp")))))
           (ok (null (third values)) "the compile is reported as clean")
           (ok (equal "warning" (gethash "severity" (first records))))
           (ok (search "deferred.lisp" (gethash "file" (first records)))
               "it has a place")
           (ok (not (marked-p (first records))) "and has failed no compile")))))))

(deftest warnings-that-read-the-same-are-each-recorded
  ;; Nothing is merged.  A record made of class and text alone cannot tell a
  ;; warning signalled twice from two warnings that read the same, and taking
  ;; the second for a repeat of the first loses a warning.
  (%call-with-probe-files
   '(("compile.lisp" . "(in-package #:clmcp-warn-probe)
(eval-when (:compile-toplevel)
  (warn 'cl-mcp/tests/system-loader-test::loader-probe-style-warning))
")
     ("load.lisp" . "(in-package #:clmcp-warn-probe)
(warn 'cl-mcp/tests/system-loader-test::loader-probe-style-warning)
")
     ("same-text.lisp" . "(in-package #:clmcp-warn-probe)
(defun first-one (y) 1)
(defun second-one (y) 2)
(defun third-one () (clmcp-warn-missing-function))
"))
   (lambda (path)
     (testing "one form warns while its file compiles, another while its file loads"
       (multiple-value-bind (values records)
           (%suppressed (lambda ()
                          (compile-file (funcall path "compile.lisp"))
                          (load (funcall path "load.lisp"))))
         (declare (ignore values))
         (ok (equal '("loader probe: a style warning" "loader probe: a style warning")
                    (mapcar (lambda (record) (gethash "message" record)) records)))
         (ok (search "compile.lisp" (gethash "file" (first records)))
             "the first with the place the compiler knew")
         (ok (null (gethash "file" (second records)))
             "the second with none")))
     (testing "the same text in two places is two warnings of one kind"
       (multiple-value-bind (values records)
           (%suppressed (lambda () (compile-file (funcall path "same-text.lisp"))))
         (declare (ignore values))
         (ok (equal '(2 3 4) (mapcar (lambda (record) (gethash "line" record)) records)))
         (ok (eql (gethash "kind" (first records)) (gethash "kind" (second records)))
             "the two unused variables")
         (ok (not (eql (gethash "kind" (first records)) (gethash "kind" (third records))))
             "the undefined function is another kind"))))))

(deftest the-form-of-a-method-is-the-compilers-name-for-it
  ;; SBCL names a method by its specializers, without the parameter names that
  ;; lisp-edit-form's form_name is written with.  The record's form says where
  ;; the warning is; it is not that argument.
  (%call-with-probe-files
   '(("method.lisp" . "(in-package #:clmcp-warn-probe)
(defgeneric sample (x))
(defmethod sample ((x integer))
  (let ((unused 1))
    x))
"))
   (lambda (path)
     (multiple-value-bind (values records)
         (%suppressed (lambda () (compile-file (funcall path "method.lisp"))))
       (declare (ignore values))
       (ok (equal "(defmethod sample (integer))" (gethash "form" (first records))))
       (ok (eql 3 (gethash "line" (first records))))))))

(deftest load-system-drops-redefinition-notices-on-first-load-and-reload
  ;; Through load-system itself: a first load (force=false) and a reload
  ;; (force=true) of a system whose second file redefines its first file's
  ;; function, with a warning of another kind signalled while it loads.
  (let ((root (uiop:ensure-directory-pathname
               (uiop:merge-pathnames*
                (format nil "clmcp-redef-system-~36R/"
                        (random most-positive-fixnum (make-random-state t)))
                (uiop:temporary-directory))))
        (system "clmcp-redef-fixture")
        (package-name "CLMCP-REDEF-FIXTURE"))
    (flet ((write-file* (name text)
             (let ((path (uiop:merge-pathnames* name root)))
               (ensure-directories-exist path)
               (with-open-file (out path :direction :output :if-exists :supersede)
                 (write-string text out))
               path))
           (forget ()
             (asdf:clear-system system)
             (ignore-errors (delete-package package-name))
             (asdf:load-asd (uiop:merge-pathnames* "clmcp-redef-fixture.asd" root)))
           (bare-redefinitions (reload-p)
             ;; What ASDF's own load signals, with nothing dropped.  A reload
             ;; clears the system as load-system does: ASDF refuses :force in
             ;; a call nested in another operation, such as rove's test-op.
             (let ((count 0)
                   (*error-output* (make-broadcast-stream))
                   (*standard-output* (make-broadcast-stream)))
               (when reload-p
                 (asdf:clear-system system)
                 (asdf:load-asd (uiop:merge-pathnames* "clmcp-redef-fixture.asd" root)))
               (handler-bind ((warning (lambda (w)
                                         (when (typep w 'sb-kernel:redefinition-warning)
                                           (incf count))
                                         (muffle-warning w))))
                 (asdf:load-system system))
               count)))
      (unwind-protect
           (progn
             (write-file* "clmcp-redef-fixture.asd"
                          "(defsystem \"clmcp-redef-fixture\" :serial t
  :components ((:file \"package\") (:file \"a\") (:file \"b\") (:file \"other\")))")
             (write-file* "package.lisp" "(defpackage #:clmcp-redef-fixture (:use #:cl))")
             (write-file* "a.lisp" "(in-package #:clmcp-redef-fixture)
(defun probe () 1)")
             (write-file* "b.lisp" "(in-package #:clmcp-redef-fixture)
(defun probe () 2)")
             (write-file* "other.lisp" "(in-package #:clmcp-redef-fixture)
(warn \"clmcp-redef-fixture: a warning of another kind\")")
             (forget)
             (ok (plusp (bare-redefinitions nil)) "a bare first load signals a redefinition")
             (ok (plusp (bare-redefinitions t)) "and so does a bare reload")
             (forget)
             (dolist (force '(nil t))
               (let* ((ht (load-system system :force force))
                      (details (or (gethash "warning_details" ht) "")))
                 (ok (string= "loaded" (gethash "status" ht))
                     (format nil "~:[first load~;reload~] loaded" force))
                 (ok (search "a warning of another kind" details)
                     (format nil "~:[first load~;reload~]: the other warning is kept" force))
                 (ok (and (= 1 (gethash "warnings" ht))
                          (not (search "redefining" details)))
                     (format nil "~:[first load~;reload~]: no redefinition (~A)"
                             force details)))))
        (asdf:clear-system system)
        (ignore-errors (delete-package package-name))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))

(defun %call-with-warning-system (body thunk &key then)
  "Make the ASDF system clmcp-warn-fixture, whose one source file holds BODY in
the package CLMCP-WARN-FIXTURE, call THUNK with the system's name and a function
that makes ASDF forget what it loaded of it, and remove everything again.  THEN,
when given, is the text of a second file, compiled once the first has loaded."
  (let ((root (uiop:ensure-directory-pathname
               (uiop:merge-pathnames*
                (format nil "clmcp-warn-system-~36R/"
                        (random most-positive-fixnum (make-random-state t)))
                (uiop:temporary-directory))))
        (system "clmcp-warn-fixture")
        (package-name "CLMCP-WARN-FIXTURE"))
    (flet ((write-file* (name text)
             (let ((path (uiop:merge-pathnames* name root)))
               (ensure-directories-exist path)
               (with-open-file (out path :direction :output :if-exists :supersede)
                 (write-string text out))))
           (forget ()
             (asdf:clear-system system)
             (ignore-errors (delete-package package-name))
             (asdf:load-asd (uiop:merge-pathnames* "clmcp-warn-fixture.asd" root))))
      (unwind-protect
           (progn
             (write-file* "clmcp-warn-fixture.asd"
                          (format nil "(defsystem \"clmcp-warn-fixture\" :serial t
  :components ((:file \"package\") (:file \"body\")~:[~; (:file \"then\")~]))"
                                  then))
             (write-file* "package.lisp" "(defpackage #:clmcp-warn-fixture (:use #:cl))")
             (write-file* "body.lisp"
                          (format nil "(in-package #:clmcp-warn-fixture)~%~A~%" body))
             (when then
               (write-file* "then.lisp"
                            (format nil "(in-package #:clmcp-warn-fixture)~%~A~%" then)))
             (forget)
             (funcall thunk system #'forget))
        (asdf:clear-system system)
        (ignore-errors (delete-package package-name))
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))

(defun %response-text (system ht)
  "Return the text a client reads for HT, load-system's result for SYSTEM."
  (gethash "text" (aref (gethash "content" (build-load-system-response system ht)) 0)))

(deftest load-system-fails-on-a-full-warning-as-asdf-does
  (%call-with-warning-system
   "(defun two-arguments (a b) (+ a b))
(defun wrong-arity () (two-arguments 1 2 3))"
   (lambda (system forget)
     (testing "ASDF's own load refuses the file"
       (ok (typep (nth-value 1 (ignore-errors
                                (let ((*error-output* (make-broadcast-stream))
                                      (*standard-output* (make-broadcast-stream)))
                                  (asdf:load-system system))))
                  'uiop:compile-file-error)))
     (funcall forget)
     (testing "and so does load-system, naming the warning and its place"
       (let* ((ht (load-system system :force nil))
              (records (gethash "warning_records" ht))
              (text (%response-text system ht)))
         (ok (equal "error" (gethash "status" ht)))
         (ok (eql 1 (length records)))
         (ok (equal "warning" (gethash "severity" (aref records 0))))
         (ok (eql 3 (gethash "line" (aref records 0))))
         (ok (search "called with three arguments" text))
         (ok (search "body.lisp:3 (defun wrong-arity)" text))
         (ok (search "ASDF refuses a file that compiles with a WARNING" text))
         (ok (null (nth-value 1 (gethash "compile_failed" ht)))
             "what the builder was told about the error is not left in the response"))))))

(defun %load-app-with-dependency (&key gitignore (app-dir "") dep-dir
                                       (system "clmcp-app-fixture"))
  "Under a fresh root holding GITIGNORE as its .gitignore, write the system
clmcp-app-fixture in APP-DIR and clmcp-dep-fixture, which it depends on, in
DEP-DIR, load SYSTEM (the app unless given) with load-system and the root as the
project root, remove everything, and return load-system's result.  The
dependency warns twice: as it loads, where the compiler has no place for the
warning, and with an undefined variable, which has one.  The app reads an
undefined variable of its own."
  (let ((root (uiop:ensure-directory-pathname
               (uiop:merge-pathnames*
                (format nil "clmcp-vendored-~36R/"
                        (random most-positive-fixnum (make-random-state t)))
                (uiop:temporary-directory)))))
    (flet ((write-file* (name text)
             (let ((path (uiop:merge-pathnames* name root)))
               (ensure-directories-exist path)
               (with-open-file (out path :direction :output :if-exists :supersede)
                 (write-string text out))))
           (forget ()
             (dolist (system '("clmcp-app-fixture" "clmcp-dep-fixture"))
               (asdf:clear-system system))
             (dolist (package '("CLMCP-APP-FIXTURE" "CLMCP-DEP-FIXTURE"))
               (ignore-errors (delete-package package)))))
      (unwind-protect
           (progn
             (write-file* ".gitignore" gitignore)
             (write-file* (concatenate 'string dep-dir "clmcp-dep-fixture.asd")
                          "(defsystem \"clmcp-dep-fixture\" :components ((:file \"dep\")))")
             (write-file* (concatenate 'string dep-dir "dep.lisp")
                          "(defpackage #:clmcp-dep-fixture (:use #:cl))
(in-package #:clmcp-dep-fixture)
(defun dep-reads-undefined () *dep-no-such-special*)
(warn \"the dependency warns as it loads\")")
             (write-file* (concatenate 'string app-dir "clmcp-app-fixture.asd")
                          "(defsystem \"clmcp-app-fixture\" :depends-on (\"clmcp-dep-fixture\")
  :components ((:file \"app\")))")
             (write-file* (concatenate 'string app-dir "app.lisp")
                          "(defpackage #:clmcp-app-fixture (:use #:cl))
(in-package #:clmcp-app-fixture)
(defun reads-undefined () *no-such-special*)")
             (forget)
             (asdf:load-asd (uiop:merge-pathnames*
                             (concatenate 'string dep-dir "clmcp-dep-fixture.asd") root))
             (asdf:load-asd (uiop:merge-pathnames*
                             (concatenate 'string app-dir "clmcp-app-fixture.asd") root))
             (let ((cl-mcp/src/project-root:*project-root* (truename root)))
               (load-system system :force nil)))
        (forget)
        (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore)))))

(defun %warning-with (text records)
  "Return the record among RECORDS whose message contains TEXT."
  (find text records :key (lambda (r) (gethash "message" r)) :test #'search))

(defun %own-p (record)
  "True when RECORD is there and says it is the project's."
  (and record (eq t (gethash "in_project" record))))

(defun %outside-p (record)
  "True when RECORD is there and says it is not the project's: in_project is
present and false, not merely missing."
  (and record (eq yason:false (gethash "in_project" record))))

(deftest load-system-tells-the-projects-warnings-from-a-vendored-dependencys
  ;; A qlot project: the dependency lives under the project root, in .qlot/,
  ;; which .gitignore leaves out.
  (let* ((ht (%load-app-with-dependency :gitignore ".qlot/" :dep-dir ".qlot/dep/"))
         (records (coerce (gethash "warning_records" ht) 'list))
         (loading (%warning-with "the dependency warns" records))
         (placed (%warning-with "DEP-NO-SUCH-SPECIAL" records))
         (own (%warning-with "*NO-SUCH-SPECIAL*" (remove placed records)))
         (text (%response-text "clmcp-app-fixture" ht)))
    (ok (equal "loaded" (gethash "status" ht)))
    (testing "the dependency's warnings are not the project's"
      (ok (%outside-p loading) "one signalled as its file loads, judged by that file")
      (ok (and placed (gethash "file" placed) (%outside-p placed))
          "one with a compiler place, judged by the place"))
    (testing "the project's own is, and is listed with its place"
      (ok (%own-p own))
      (ok (search "app.lisp:3 (defun reads-undefined)" text)))
    (testing "the dependency's are summed up after it"
      (ok (search "2 from outside the project's files" text))
      (ok (< (search "CLMCP-APP-FIXTURE::*NO-SUCH-SPECIAL*" text)
             (search "from outside the project" text))))))

(deftest load-system-judges-a-dependency-by-the-roots-gitignore
  ;; The app is in a subdirectory of the root and its dependency vendored below
  ;; it; only the root's .gitignore says the dependency is not the project's.
  ;; Walking the app's directory for its files took the dependency in.
  (let* ((ht (%load-app-with-dependency :gitignore "apps/foo/vendor/"
                                        :app-dir "apps/foo/"
                                        :dep-dir "apps/foo/vendor/dep/"))
         (records (coerce (gethash "warning_records" ht) 'list)))
    (ok (equal "loaded" (gethash "status" ht)))
    (ok (%outside-p (%warning-with "the dependency warns" records)))
    (ok (%outside-p (%warning-with "DEP-NO-SUCH-SPECIAL" records)))))

(deftest load-system-takes-a-vendored-systems-own-warnings-as-the-projects
  ;; Loading the dependency by itself, as one does while working on a library
  ;; kept in .qlot/local-projects/: its warnings are the code being worked on,
  ;; though the root's .gitignore leaves its directory out.
  (let* ((ht (%load-app-with-dependency :gitignore ".qlot/" :dep-dir ".qlot/dep/"
                                        :system "clmcp-dep-fixture"))
         (records (coerce (gethash "warning_records" ht) 'list))
         (text (%response-text "clmcp-dep-fixture" ht)))
    (ok (equal "loaded" (gethash "status" ht)))
    (ok (%own-p (%warning-with "the dependency warns" records)))
    (ok (%own-p (%warning-with "DEP-NO-SUCH-SPECIAL" records)))
    (ok (search "dep.lisp:3 (defun dep-reads-undefined)" text))
    (ok (null (search "outside the project" text)))))

(deftest load-system-takes-a-sibling-systems-warnings-as-the-projects
  ;; Two primary systems side by side in the root, the app depending on the
  ;; other: both are the project's.  The other one's warning signalled as its
  ;; FASL loads is judged by the source the FASL was compiled from, not by
  ;; where the FASL is cached.
  (let* ((ht (%load-app-with-dependency :gitignore "" :dep-dir ""))
         (records (coerce (gethash "warning_records" ht) 'list)))
    (ok (equal "loaded" (gethash "status" ht)))
    (ok (%own-p (%warning-with "the dependency warns" records)))
    (ok (%own-p (%warning-with "DEP-NO-SUCH-SPECIAL" records)))))

(deftest load-system-leaves-a-warning-naming-no-file-unjudged
  ;; Nothing tells whose a warning signalled outside any file is, so it is
  ;; listed whole rather than summed up as a dependency's.
  (let* ((in-project (cl-mcp/src/warning-records::%in-project-predicate "no-such-system"))
         (tables (cl-mcp/src/warning-records::%warning-record-tables
                  (list (list :severity "warning" :class "SIMPLE-WARNING"
                              :message "from nowhere" :kind-key '(simple-warning)))
                  :in-project in-project)))
    (ok (null (nth-value 1 (gethash "in_project" (first tables)))))))

(deftest load-system-takes-the-loaded-projects-asd-as-the-projects
  ;; A warning signalled while the loaded system's own .asd loads -- ASDF's
  ;; about a secondary system misnamed, say -- is the project's, though the
  ;; .asd is no source component and sits in an ignored directory.
  (%call-with-probe-files
   '((".gitignore" . ".qlot/")
     (".qlot/dep/clmcp-asd-probe.asd" . "(defsystem \"clmcp-asd-probe\")"))
   (lambda (path)
     (let ((asd (truename (funcall path ".qlot/dep/clmcp-asd-probe.asd"))))
       (unwind-protect
            (progn
              (asdf:load-asd asd)
              (let ((in-project
                      (let ((cl-mcp/src/project-root:*project-root*
                              (truename (funcall path ""))))
                        (cl-mcp/src/warning-records::%in-project-predicate
                         "clmcp-asd-probe"))))
                (ok (eq t (funcall in-project (list :loading asd))))))
         (asdf:clear-system "clmcp-asd-probe"))))))

(deftest load-system-takes-the-loaded-systems-files-as-the-projects
  ;; A system loaded from outside the project root is still the code the caller
  ;; is working on: its warnings are not summed up as a dependency's.
  (%call-with-warning-system
   "(defun reads-undefined () *no-such-special*)"
   (lambda (system forget)
     (declare (ignore forget))
     (let* ((ht (let ((cl-mcp/src/project-root:*project-root*
                        (asdf:system-source-directory :cl-mcp)))
                  (load-system system :force nil)))
            (own (find "NO-SUCH-SPECIAL" (coerce (gethash "warning_records" ht) 'list)
                       :key (lambda (r) (gethash "message" r)) :test #'search)))
       (ok own)
       (ok (and own (eq t (gethash "in_project" own))))))))

(deftest load-system-counts-a-refused-compile-as-asdf-does
  ;; ASDF's own compilation unit counts the refusal as one aborted unit.  A
  ;; second unit around it counted it again, and the compiler output said
  ;; "caught 2 fatal ERROR conditions" for a file that had one warning.
  (%call-with-warning-system
   "(defun twice () 1)
(defun twice () 2)"
   (lambda (system forget)
     (declare (ignore forget))
     (let* ((ht (load-system system :force nil))
            (output (gethash "compiler_output" ht)))
       (ok (equal "error" (gethash "status" ht)))
       (ok (search "caught 1 fatal ERROR condition" output))
       (ok (null (search "caught 2 fatal ERROR conditions" output)))))))

(deftest load-system-response-keeps-the-compile-error-after-a-long-form
  (dolist (long-p '(nil t))
    (%call-with-warning-system
     "(defmacro fail-during-expansion (form)
  (declare (ignore form))
  (error \"THE-ACTUAL-REASON-IS-HERE\"))"
     (lambda (system forget)
       (declare (ignore forget))
       (let* ((ht (load-system system :force nil))
              (output (gethash "compiler_output" ht))
              (text (%response-text system ht)))
         (ok (equal "error" (gethash "status" ht)))
         (ok (search "THE-ACTUAL-REASON-IS-HERE" output))
         (ok (search "THE-ACTUAL-REASON-IS-HERE" text))
         (if long-p
             (progn
               (ok (> (length output) 2048))
               (ok (search "then.lisp" text))
               (ok (search (format nil "[~D characters omitted from the middle]"
                                   (- (length output) 2048))
                           text)))
             (progn
               (ok (<= (length output) 2048))
               (ok (search (format nil "Compiler output:~%~A~%~%Hint:"
                                   (string-right-trim '(#\Newline) output))
                           text))))))
     :then (format nil "(fail-during-expansion (~A))"
                   (if long-p (make-string 2400 :initial-element #\X) "short")))))

(deftest an-own-compilation-unit-reports-before-it-returns-inside-an-outer-one
  ;; Inside a unit someone else opened, the end-of-unit report -- here an
  ;; undefined variable -- would wait for that unit to end, past the caller's
  ;; handlers and output capture.  Outside one, no unit is added.
  (%call-with-probe-files
   '(("deferred.lisp" . "(in-package #:clmcp-warn-probe)
(defun reads-undefined () (list *clmcp-warn-never-defined*))
"))
   (lambda (path)
     (flet ((reported-within-p ()
              (let ((reported nil))
                (handler-bind ((warning
                                 (lambda (w)
                                   (when (search "CLMCP-WARN-NEVER-DEFINED"
                                                 (princ-to-string w))
                                     (setf reported t))
                                   (muffle-warning w))))
                  (cl-mcp/src/utils/compilation-unit:call-with-own-compilation-unit
                   (lambda ()
                     (with-compilation-unit ()
                       (let ((*error-output* (make-broadcast-stream)))
                         (compile-file (funcall path "deferred.lisp")
                                       :verbose nil :print nil))))))
                reported)))
       (ok (with-compilation-unit () (reported-within-p))
           "inside an outer unit, reported before the call returns")
       (ok (bt:join-thread (bt:make-thread #'reported-within-p))
           "on a thread with no unit open, ASDF's own unit is the outermost")
       (ok (not (bt:join-thread
                 (bt:make-thread
                  (lambda ()
                    (cl-mcp/src/utils/compilation-unit:call-with-own-compilation-unit
                     #'cl-mcp/src/utils/compilation-unit::%in-compilation-unit-p)))))
           "and there no unit is added")))))

(deftest a-load-that-never-started-reports-nothing-of-the-load-before-it
  ;; What a failed load had recorded was kept where the next call could read
  ;; it.  A load refused before it began -- the ASDF lock held by another load
  ;; -- then reported the earlier system's warnings and compiler output as its
  ;; own.
  (%call-with-warning-system
   "(defun two-arguments (a b) (+ a b))
(defun wrong-arity () (two-arguments 1 2 3))"
   (lambda (system forget)
     (declare (ignore forget))
     (let ((failed (load-system system :force nil)))
       (ok (equal "error" (gethash "status" failed)))
       (ok (eql 1 (length (gethash "warning_records" failed)))
           "precondition: the first load recorded its warning")
       (ok (search "TWO-ARGUMENTS" (gethash "compiler_output" failed))
           "precondition: and kept the compiler's output"))
     (let ((refused
             (let ((cl-mcp/src/system-loader-core:*system-load-lock-wrapper*
                     (lambda (thunk)
                       (declare (ignore thunk))
                       (error 'transient-error
                              :format-control "the load lock is held by another load"))))
               (load-system system :force nil :timeout-seconds 2))))
       (ok (equal "error" (gethash "status" refused)))
       (ok (search "the load lock is held" (gethash "message" refused)))
       (ok (null (gethash "warning_records" refused)) "no records of the earlier load")
       (ok (null (gethash "warnings" refused)) "no count of them")
       (ok (null (gethash "compiler_output" refused)) "no compiler output of the earlier load")
       (ok (null (search "TWO-ARGUMENTS" (%response-text system refused)))
           "and nothing of it in the text")))))

(deftest load-system-blames-a-refused-compile-on-its-own-warnings-only
  ;; The first file warns as it loads; the second is the one ASDF refuses.
  (testing "the refused file has an error and no warning: the earlier warning is not the cause"
    (%call-with-warning-system
     "(warn \"runtime-only advisory\")"
     (lambda (system forget)
       (declare (ignore forget))
       (let* ((ht (load-system system :force nil))
              (records (gethash "warning_records" ht))
              (text (%response-text system ht)))
         (ok (equal "error" (gethash "status" ht)))
         (ok (search "COMPILE-FILE-ERROR" (gethash "message" ht)))
         (ok (eql 1 (length records)))
         (ok (equal "runtime-only advisory" (gethash "message" (aref records 0))))
         (ok (null (gethash "fails_compile" (aref records 0))))
         (ok (search "Warnings before the error (1)" text))
         (ok (null (search "ASDF refuses" text)))
         (ok (null (search "fix the warning" text)))
         (ok (search "return for unknown block" text)
             "the compiler's output names what the file was refused for")))
     :then "(defun broken () (return-from absent-block 1))"))
  (testing "the refused file has a warning of its own: that one is the cause"
    (%call-with-warning-system
     "(warn \"runtime-only advisory\")"
     (lambda (system forget)
       (declare (ignore forget))
       (let* ((ht (load-system system :force nil))
              (records (coerce (gethash "warning_records" ht) 'list))
              (text (%response-text system ht))
              (cause (search "Warnings (1) -- ASDF refuses" text))
              (apart (search "Other warnings before the error (1)" text)))
         (ok (equal "error" (gethash "status" ht)))
         (ok (equal '(nil t)
                    (mapcar (lambda (record) (gethash "fails_compile" record)) records))
             "the advisory, then the warning the compile failed on")
         (ok (and cause apart
                  (< cause (search "called with three arguments" text)
                     apart (search "runtime-only advisory" text)))
             "the cause first, the advisory apart from it")
         (ok (search "fix the warning ASDF refused the file for" text)
             "the advice names the one to fix, with two lists of warnings above it")))
     :then "(defun two-arguments (a b) (+ a b))
(defun wrong-arity () (two-arguments 1 2 3))")))

(deftest load-system-loads-style-warnings-and-sums-them-up-by-kind
  (%call-with-warning-system
   "(defun first-one (y) 1)
(defun second-one (y) 2)
(defun third-one () (clmcp-warn-missing-function))"
   (lambda (system forget)
     (declare (ignore forget))
     (let* ((ht (load-system system :force nil))
            (text (%response-text system ht)))
       (ok (equal "loaded" (gethash "status" ht)))
       (ok (eql 3 (gethash "warnings" ht)))
       (ok (search "(3 style warnings)" text))
       (ok (search "2x The variable Y is defined but never used." text))
       (ok (search "body.lisp:2 (defun first-one)" text))
       (ok (search "body.lisp:3 (defun second-one)" text))
       (ok (search "CLMCP-WARN-MISSING-FUNCTION" text))))))

(defun %warning-record (&rest fields)
  "Return a warning record as load-system's core makes them, from FIELDS, a
property list of its JSON keys and values."
  (let ((record (make-hash-table :test #'equal)))
    (loop for (key value) on fields by #'cddr
          do (setf (gethash key record) value))
    record))

(defun %loaded-with (records)
  "Return a successful load-system result that carries RECORDS."
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "status" ht) "loaded"
          (gethash "duration_ms" ht) 7
          (gethash "warnings" ht) (length records)
          (gethash "warning_records" ht) (coerce records 'vector))
    ht))

(deftest load-system-response-shows-a-full-warning-whole
  (let ((text (%response-text
               "fake-system"
               (%loaded-with
                (list (%warning-record "severity" "warning"
                                       "class" "SIMPLE-WARNING"
                                       "message" (format nil "first line of it~%second line of it")
                                       "kind" 1))))))
    (ok (search "(1 warning)" text))
    (ok (search "first line of it" text))
    (ok (search "second line of it" text))))

(deftest load-system-response-bounds-what-it-lists-of-style-warnings
  (flet ((style (kind message &optional (line kind))
           (%warning-record "severity" "style-warning"
                            "class" "SB-INT:SIMPLE-STYLE-WARNING"
                            "message" message
                            "kind" kind
                            "file" "src/a.lisp"
                            "line" line
                            "form" (format nil "(defun f~D)" line))))
    (testing "kinds past the limit are counted, and named only by their first warning"
      (let ((text (let ((cl-mcp/src/tools/response-builders::*load-style-kinds-shown* 3))
                    (%response-text
                     "fake-system"
                     (%loaded-with
                      (loop for kind from 1 to 5
                            collect (style kind (format nil "style kind ~D" kind))))))))
        (ok (search "(5 style warnings)" text))
        (ok (search "style kind 3" text))
        (ok (search "2 more kinds" text))
        (ok (< (search "2 more kinds" text) (search "style kind 4" text)))
        (ok (search "style kind 4 at src/a.lisp:4 (defun f4)" text)
            "on one line with its place")))
    (testing "places past the limit are counted, not listed"
      (let ((text (let ((cl-mcp/src/tools/response-builders::*load-warning-places-shown* 2))
                    (%response-text
                     "fake-system"
                     (%loaded-with (loop for line from 11 to 14
                                         collect (style 1 "the same kind" line)))))))
        (ok (search "4x the same kind" text))
        (ok (search "src/a.lisp:12 (defun f12)" text))
        (ok (null (search "src/a.lisp:13" text)))
        (ok (search "2 more" text))))
    (testing "a style warning is shown by its first sentence"
      (let ((text (%response-text
                   "fake-system"
                   (%loaded-with
                    (list (style 1 (format nil "The headline.~%See also: some advice")))))))
        (ok (search "The headline." text))
        (ok (null (search "some advice" text)))))
    (testing "a sentence SBCL broke over lines is shown whole, on one line"
      (let ((text (%response-text
                   "fake-system"
                   (%loaded-with
                    (list (style 1 (format nil "using the lexical binding of the symbol ~
(*X*), not the~%dynamic binding, even though the name follows~%the usual naming ~
convention (names like *FOO*) for special variables")))))))
        (ok (search "not the dynamic binding, even though the name follows the usual" text)
            text)))))

(deftest load-system-response-names-each-style-warning-by-its-own-message
  (flet ((style (message line &key (kind 1) (file "src/a.lisp"))
           (%warning-record "severity" "style-warning"
                            "class" "SB-INT:SIMPLE-STYLE-WARNING"
                            "message" message
                            "kind" kind
                            "file" file
                            "line" line
                            "form" (format nil "(defun f~D)" line)))
         (placeless (message)
           (%warning-record "severity" "style-warning"
                            "class" "SB-INT:SIMPLE-STYLE-WARNING"
                            "message" message
                            "kind" 1)))
    (testing "a kind whose messages differ gives each place its own message"
      ;; SBCL signals every unused variable with one format control, so they
      ;; are one kind; the first one's text names a variable the others lack.
      (let ((text (%response-text
                   "fake-system"
                   (%loaded-with
                    (list (style "The variable B is defined but never used." 8)
                          (style "The variable C is defined but never used." 9)
                          (style "The variable B is defined but never used." 12))))))
        (ok (search "3x of one kind:" text))
        (ok (null (search "3x The variable B" text))
            "no message stands for the kind")
        (ok (search "src/a.lisp:8 (defun f8): The variable B is defined but never used." text))
        (ok (search "src/a.lisp:9 (defun f9): The variable C is defined but never used." text))
        (ok (search "src/a.lisp:12 (defun f12): The variable B is defined but never used."
                    text))))
    (testing "past the limit the rest of a mixed kind is counted"
      (let ((text (let ((cl-mcp/src/tools/response-builders::*load-warning-places-shown* 2))
                    (%response-text
                     "fake-system"
                     (%loaded-with
                      (loop for line from 1 to 4
                            collect (style (format nil "undefined function: F~D" line)
                                           line)))))))
        (ok (search "4x of one kind:" text))
        (ok (search "undefined function: F2" text))
        (ok (null (search "undefined function: F3" text)))
        (ok (search "(+2 more)" text))))
    (testing "a warning without a place is shown by its message, after those with one"
      (let* ((text (%response-text
                    "fake-system"
                    (%loaded-with
                     (list (placeless "undefined function: LATE")
                           (style "undefined function: EARLY" 3)))))
             (early (search "src/a.lisp:3 (defun f3): undefined function: EARLY" text))
             (late (search "undefined function: LATE" text)))
        (ok (and early late (< early late)))))
    (testing "places are listed in file and line order, not in the order signalled"
      ;; SBCL reports undefined functions when the compilation unit ends, in an
      ;; order of its own.
      (let ((text (%response-text
                   "fake-system"
                   (%loaded-with
                    (list (style "the same kind" 15)
                          (style "the same kind" 3 :file "src/b.lisp")
                          (style "the same kind" 13)))))
            (expected (concatenate 'string
                                   "at src/a.lisp:13 (defun f13); src/a.lisp:15 (defun f15); "
                                   "src/b.lisp:3 (defun f3)")))
        (ok (search "3x the same kind" text))
        (ok (search expected text))))))

(deftest load-system-response-names-the-style-kinds-it-leaves-out
  ;; SBCL reports undefined functions when the compilation unit ends, so their
  ;; kind came last and was the one left out past the limit -- counted as
  ;; "1 more kind", never named, though a typo is what it usually is.
  (flet ((style (kind message line)
           (%warning-record "severity" "style-warning"
                            "class" "SB-INT:SIMPLE-STYLE-WARNING"
                            "message" message "kind" kind
                            "file" "src/a.lisp" "line" line
                            "form" (format nil "(defun f~D)" line))))
    (let ((text (let ((cl-mcp/src/tools/response-builders::*load-style-kinds-shown* 1))
                  (%response-text
                   "fake-system"
                   (%loaded-with
                    (list (style 1 "The variable X is defined but never used." 1)
                          (style 2 "undefined function: APP::FROBNICATE" 2)
                          (style 2 "undefined function: APP::RECONCILE" 3)))))))
      (ok (search "The variable X" text) "the first kind is listed")
      (ok (search "1 more kind" text) "the rest is counted")
      (ok (search "undefined function: APP::FROBNICATE" text)
          (format nil "and named, by its first warning: ~A" text))
      (ok (search "2x" (subseq text (search "1 more kind" text)))
          "with its count"))))

(deftest load-system-response-bounds-the-style-kinds-it-names
  ;; A library that formats its own style warnings makes a kind per message:
  ;; naming every kind past the limit would grow the text without bound.
  (flet ((style (kind message line)
           (%warning-record "severity" "style-warning"
                            "class" "SB-INT:SIMPLE-STYLE-WARNING"
                            "message" message "kind" kind
                            "file" "src/a.lisp" "line" line
                            "form" (format nil "(defun f~D)" line))))
    (testing "as many kinds again are named, the rest counted"
      (let ((text (let ((cl-mcp/src/tools/response-builders::*load-style-kinds-shown* 2))
                    (%response-text
                     "fake-system"
                     (%loaded-with (loop for kind from 1 to 7
                                         collect (style kind (format nil "kind ~D." kind)
                                                        kind)))))))
        (ok (search "5 more kinds" text))
        (ok (search "kind 4." text) "the first kinds past the limit are named")
        (ok (null (search "kind 5." text)) "the ones past those are not")
        (ok (search "... and 3 more kinds, not named" text) "but counted")))
    (testing "a kind of identical warnings says whose place it gives"
      (let ((text (let ((cl-mcp/src/tools/response-builders::*load-style-kinds-shown* 1))
                    (%response-text
                     "fake-system"
                     (%loaded-with (list (style 1 "first kind." 1)
                                         (style 2 "same text." 2)
                                         (style 2 "same text." 3)))))))
        (ok (search "2x same text., first at src/a.lisp:2 (defun f2)" text) text)))))

(deftest headline-is-the-first-sentence-of-a-message
  (let ((headline #'cl-mcp/src/tools/response-builders::%headline)
        (long (make-string 250 :initial-element #\x)))
    (ok (equal "The headline." (funcall headline (format nil "~%~%The headline.~%advice")))
        "leading blank lines are skipped")
    (ok (equal "The headline." (funcall headline (format nil "   ~%The headline.")))
        "and so is a line of spaces")
    (ok (equal long (funcall headline long))
        "a long message of one line is kept whole")
    (ok (equal "" (funcall headline "")) "an empty message has an empty headline")))

(deftest load-system-response-lists-the-projects-style-warnings-first
  ;; A dependency under the project root loads first and its path can sort
  ;; first too: the project's own warning was the one cut behind "(+N more)".
  (flet ((style (kind message file line in-project)
           (%warning-record "severity" "style-warning"
                            "class" "SB-INT:SIMPLE-STYLE-WARNING"
                            "message" message "kind" kind
                            "file" file "line" line
                            "form" (format nil "(defun f~D)" line)
                            "in_project" (if in-project t yason:false))))
    (testing "within a kind"
      (let ((text (let ((cl-mcp/src/tools/response-builders::*load-warning-places-shown* 2))
                    (%response-text
                     "fake-system"
                     (%loaded-with
                      (list (style 1 "The variable A is defined but never used."
                                   ".qlot/dep/a.lisp" 1 nil)
                            (style 1 "The variable B is defined but never used."
                                   ".qlot/dep/a.lisp" 2 nil)
                            (style 1 "The variable C is defined but never used."
                                   ".qlot/dep/a.lisp" 3 nil)
                            (style 1 "The variable OWN is defined but never used."
                                   "src/route.lisp" 69 t)))))))
        (ok (search "src/route.lisp:69 (defun f69): The variable OWN" text)
            (format nil "the project's warning is listed: ~A" text))
        (ok (< (search "The variable OWN" text) (search "The variable A " text))
            "before the dependency's")))
    (testing "among kinds"
      (let ((text (let ((cl-mcp/src/tools/response-builders::*load-style-kinds-shown* 1))
                    (%response-text
                     "fake-system"
                     (%loaded-with
                      (list (style 1 "outside kind" ".qlot/dep/a.lisp" 1 nil)
                            (style 2 "own kind" "src/app.lisp" 5 t)))))))
        (ok (< (search "own kind" text) (search "outside kind" text))
            (format nil "a kind holding the project's warning comes first: ~A" text))))))

(deftest load-system-response-lists-style-warnings-before-a-failure
  ;; One of them can be the cause: a macro used before its DEFMACRO fails the
  ;; compile with "illegal function call", and only a style warning says why.
  (let ((text (%response-text
               "fake-system"
               (%failed-with
                (list (%warning-record "severity" "style-warning"
                                       "class" "SB-INT:SIMPLE-STYLE-WARNING"
                                       "message" "undefined function: APP::LATE-MACRO"
                                       "kind" 1 "file" "src/a.lisp" "line" 3
                                       "form" "(defun uses-it)"))
                :compile-failed t))))
    (ok (search "undefined function: APP::LATE-MACRO" text)
        (format nil "the style warning is shown: ~A" text))
    (ok (search "src/a.lisp:3" text) "with its place")))

(defun %full-warning (message &key (kind 1) (in-project t in-project-p) file line)
  "Return a full warning record with MESSAGE.  IN-PROJECT, when given, is stored
as load-system's core stores it: T, or YASON:FALSE for a warning from outside."
  (let ((record (%warning-record "severity" "warning"
                                 "class" "SIMPLE-WARNING"
                                 "message" message
                                 "kind" kind)))
    (when in-project-p
      (setf (gethash "in_project" record) (if in-project t yason:false)))
    (when file
      (setf (gethash "file" record) file
            (gethash "line" record) line
            (gethash "form" record) "(defun reads-undefined)"))
    record))

(deftest load-system-response-lists-the-projects-warnings-before-the-rest
  ;; A project's dependencies load first, so their warnings come first; listed
  ;; in that order, they took every line and hid the project's own.
  (let* ((outside (append
                   (loop for i from 1 to 3
                         collect (%full-warning
                                  (format nil "System definition file dep~D.asd contains ~
definition for system \"dep~D-test\"." i i)
                                  :kind 1 :in-project nil))
                   (list (%full-warning "redefining DEFTYPE type to be a class: DBI:<A>"
                                        :kind 2 :in-project nil)
                         (%full-warning "redefining DEFTYPE type to be a class: DBI:<B>"
                                        :kind 2 :in-project nil))))
         (own (%full-warning "undefined variable: APP::*NO-SUCH-SPECIAL*"
                             :kind 3 :file "src/app.lisp" :line 4))
         (text (let ((cl-mcp/src/tools/response-builders::*load-full-warnings-shown* 2))
                 (%response-text "fake-system" (%loaded-with (append outside (list own)))))))
    (testing "the project's warning is listed whole, with its place"
      (ok (search "undefined variable: APP::*NO-SUCH-SPECIAL*" text))
      (ok (search "at src/app.lisp:4 (defun reads-undefined)" text)))
    (testing "and before anything from outside the project"
      (ok (< (search "undefined variable" text)
             (search "from outside the project" text))))
    (testing "the rest are summed up by kind, not listed one by one"
      (ok (search "5 from outside the project's files" text))
      (ok (search "3x" text))
      (ok (search "2x" text))
      (ok (null (search "dep2.asd" text)))
      (ok (null (search "<B>" text))))
    (testing "the count still covers every warning"
      (ok (search "(6 warnings)" text)))))

(deftest load-system-response-keeps-a-record-without-in-project-in-the-list
  ;; A record carries no in_project when nothing tells whose it is: it is
  ;; listed whole, never hidden in the summary.
  (let ((text (%response-text
               "fake-system"
               (%loaded-with (list (%full-warning "a warning nothing tells the origin of"))))))
    (ok (search "a warning nothing tells the origin of" text))
    (ok (null (search "outside the project" text)))))

(deftest load-system-response-never-sums-up-the-warning-a-file-was-refused-for
  ;; A dependency compiled fresh can be refused too, and its warning is then
  ;; the cause of the failure, wherever it comes from.
  (let* ((refusing (%full-warning "Duplicate definition for TWICE found in one file."
                                  :in-project nil))
         (before (%full-warning "redefining DEFTYPE type to be a class: DBI:<A>"
                                :kind 2 :in-project nil))
         (text (progn
                 (setf (gethash "fails_compile" refusing) t)
                 (%response-text "fake-system"
                                 (%failed-with (list before refusing) :compile-failed t)))))
    (ok (search "ASDF refuses a file that compiles with a WARNING" text))
    (ok (search "Duplicate definition for TWICE" text))
    (ok (search "1 from outside the project's files" text))))

(deftest load-system-response-gives-the-variance-hint-for-the-projects-packages-only
  ;; A dependency at variance with its DEFPACKAGE is nothing the project can
  ;; fix, and the hint would have it throw away the worker for nothing.
  (flet ((variance (in-project)
           (let ((record (%full-warning "USOCKET also exports the following symbols: (X)"
                                        :in-project in-project)))
             (setf (gethash "class" record) "SB-INT:PACKAGE-AT-VARIANCE")
             record))
         (text (record)
           (let ((ht (%loaded-with (list record))))
             (setf (gethash "warning_details" ht) (gethash "message" record))
             (%response-text "fake-system" ht))))
    (ok (null (search "pool-kill-worker" (text (variance nil)))))
    (ok (search "pool-kill-worker" (text (variance t))))))

(defun %failed-with (records &key compile-failed)
  "Return a failed load-system result that carries RECORDS, as the core builds
one: COMPILE-FAILED when the error was the compiler's verdict on a file."
  (let ((ht (make-hash-table :test #'equal)))
    (setf (gethash "status" ht) "error"
          (gethash "duration_ms" ht) 7
          (gethash "message" ht) "the load stopped"
          (gethash "warnings" ht) (length records)
          (gethash "warning_records" ht) (coerce records 'vector))
    (when compile-failed
      (setf (gethash "compile_failed" ht) t))
    ht))

(deftest load-system-response-bounds-a-flood-of-full-warnings
  (let ((text (let ((cl-mcp/src/tools/response-builders::*load-full-warnings-shown* 2))
                (%response-text
                 "fake-system"
                 (%loaded-with
                  (loop for n from 1 to 5
                        collect (%warning-record
                                 "severity" "warning"
                                 "class" "COMMON-LISP:SIMPLE-WARNING"
                                 "message" (format nil "full warning number ~D" n)
                                 "kind" 1)))))))
    (ok (search "full warning number 2" text))
    (ok (null (search "full warning number 3" text)))
    (ok (search "3 more warnings" text))))

(deftest load-system-response-tells-a-refused-compile-from-another-error
  (flet ((refusing ()
           (%warning-record "severity" "warning"
                            "class" "COMMON-LISP:SIMPLE-WARNING"
                            "message" "a warning signalled while compiling"
                            "kind" 1
                            "fails_compile" t))
         (earlier ()
           (%warning-record "severity" "warning"
                            "class" "COMMON-LISP:SIMPLE-WARNING"
                            "message" "a warning signalled while loading"
                            "kind" 2))
         (style ()
           (%warning-record "severity" "style-warning"
                            "class" "SB-INT:SIMPLE-STYLE-WARNING"
                            "message" "a style warning"
                            "kind" 3))
         (variance (&rest more)
           (apply #'%warning-record
                  "severity" "warning"
                  "class" "SB-INT:PACKAGE-AT-VARIANCE"
                  "message" "FAKE also exports the following symbols: (FAKE:GONE)"
                  "kind" 4
                  more)))
    (testing "the compiler's verdict: the warning is the cause, the style warnings are counted"
      (let ((text (%response-text
                   "fake-system"
                   (%failed-with (list (refusing) (style)) :compile-failed t))))
        (ok (search "ASDF refuses a file that compiles with a WARNING" text))
        (ok (search "a warning signalled while compiling" text))
        (ok (search "Style warnings before the error (1)" text))
        (ok (search "fix the warning ASDF refused the file for" text))))
    (testing "a warning from before the refused compile is listed apart from the cause"
      (let* ((text (%response-text
                    "fake-system"
                    (%failed-with (list (earlier) (refusing)) :compile-failed t)))
             (cause (search "Warnings (1) -- ASDF refuses" text))
             (cause-text (search "a warning signalled while compiling" text))
             (apart (search "Other warnings before the error (1)" text))
             (apart-text (search "a warning signalled while loading" text)))
        (ok (and cause cause-text apart apart-text) "both are listed")
        (ok (and cause cause-text apart apart-text
                 (< cause cause-text apart apart-text))
            "each under its own heading, the cause first")
        (ok (search "fix the warning ASDF refused the file for" text)
            "and the advice is about the cause alone")))
    (testing "a compile refused for something else: no warning is blamed for it"
      (let ((text (%response-text
                   "fake-system"
                   (%failed-with (list (earlier)) :compile-failed t))))
        (ok (search "Warnings before the error (1)" text))
        (ok (search "a warning signalled while loading" text))
        (ok (null (search "ASDF refuses" text)))
        (ok (null (search "fix the warning" text)))))
    (testing "a package at variance: nothing in the file is wrong, the worker is stale"
      (let ((text (%response-text
                   "fake-system"
                   (%failed-with (list (variance "fails_compile" t)) :compile-failed t))))
        (ok (search "FAKE also exports the following symbols" text))
        (ok (search "the worker still holds a package" text))
        (ok (search "pool-kill-worker" text))))
    (testing "a package at variance met while an earlier file loaded is not the cause"
      (let ((text (%response-text
                   "fake-system"
                   (%failed-with (list (variance)) :compile-failed t))))
        (ok (search "Warnings before the error (1)" text))
        (ok (null (search "ASDF refuses" text)))
        (ok (null (search "the worker still holds a package" text)))))
    (testing "another error: the warnings came before it and are not blamed for it"
      (let ((text (%response-text "fake-system"
                                  (%failed-with (list (earlier) (refusing))))))
        (ok (search "Warnings before the error (2)" text))
        (ok (search "a warning signalled while loading" text))
        (ok (search "a warning signalled while compiling" text))
        (ok (null (search "ASDF refuses" text)))
        (ok (search "pool-kill-worker" text))))))

(deftest load-system-response-sends-to-a-fresh-worker-only-for-the-workers-state
  (flet ((text (kind &key detail compile-failed)
           (let ((ht (%failed-with '() :compile-failed compile-failed)))
             (when kind (setf (gethash "failure_kind" ht) kind))
             (when detail (setf (gethash "failure_detail" ht) detail))
             (%response-text "fake-system" ht))))
    (testing "a missing dependency"
      (let ((text (text "missing-dependency" :detail "no-such-ledger-lib")))
        (ok (search "no-such-ledger-lib" text))
        (ok (search ":depends-on" text) text)
        (ok (null (search "pool-kill-worker" text)))))
    (testing "a compile error"
      (let ((text (text nil :compile-failed t)))
        (ok (search "did not compile" text) text)
        (ok (null (search "pool-kill-worker" text)))))
    (testing "a DEFCONSTANT whose value is not EQL"
      (let ((text (text "defconstant")))
        (ok (search "defparameter" text) text)
        (ok (null (search "pool-kill-worker" text)))))
    (testing "and the variance hint names no kind of variance in particular"
      (let* ((record (%full-warning "APP also uses the following packages: (LIB)"))
             (text (progn (setf (gethash "class" record) "SB-INT:PACKAGE-AT-VARIANCE"
                                (gethash "fails_compile" record) t)
                          (%response-text "fake-system"
                                          (%failed-with (list record) :compile-failed t)))))
        (ok (search "pool-kill-worker" text))
        (ok (null (search "stale exports" text)) text)
        (ok (search "two definitions of the package disagree" text)
            "with the advice for when a fresh worker meets it again")))))

(deftest load-system-names-a-missing-dependency
  (let* ((name "clmcp-missing-dep-fixture")
         (dir (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "~A/" name) (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (ensure-directories-exist dir)
           (with-open-file (out (merge-pathnames (format nil "~A.asd" name) dir)
                                :direction :output :if-exists :supersede)
             (format out "(asdf:defsystem ~S :depends-on (\"clmcp-no-such-dependency\"))~%"
                     name))
           (asdf:load-asd (merge-pathnames (format nil "~A.asd" name) dir))
           (let ((ht (load-system name)))
             (ok (string= "error" (gethash "status" ht)))
             (ok (equal "missing-dependency" (gethash "failure_kind" ht))
                 (format nil "the failure is classified: ~S" (gethash "failure_kind" ht)))
             (ok (equal "clmcp-no-such-dependency" (gethash "failure_detail" ht)))))
      (ignore-errors (asdf:clear-system name))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(deftest load-system-tells-a-missing-system-from-a-missing-dependency
  ;; A name ASDF knows nowhere, with no .asd under the project root, is a
  ;; typo in the request, not a :depends-on entry.
  (let* ((ht (load-system "clmcp-no-such-system-at-all"))
         (text (progn (cl-mcp/src/tools/response-builders:build-load-system-response
                       "clmcp-no-such-system-at-all" ht)
                      (gethash "text" (aref (gethash "content" ht) 0)))))
    (ok (string= "error" (gethash "status" ht)))
    (ok (search "ASDF knows no system clmcp-no-such-system-at-all" text) text)
    (ok (null (search ":depends-on" text)))
    (ok (null (gethash "failure_kind" ht)) "the classification stays internal")))

(deftest load-system-force-reload-reports-no-redefinitions
  (testing "force=true on an already-loaded system reports zero warnings
(the redefinitions a reload makes are dropped)"
    (let ((ht (load-system "cl-mcp" :force t)))
      (ok (hash-table-p ht))
      (ok (string= "loaded" (gethash "status" ht)))
      (ok (integerp (gethash "warnings" ht)))
      (ok (zerop (gethash "warnings" ht))
          "reloading an already-loaded system must not surface noise"))))

(defun %check-preserved-warm-dependency (vendor &key fresh-registry)
  (let ((dep-asd (concatenate 'string vendor "warm-dep.asd"))
        (dep-src (concatenate 'string vendor "dep.lisp")))
    (%call-with-probe-files
     `(("owned-app.asd" .
        "(defsystem \"owned-app\" :depends-on (\"warm-dep\") :components ((:file \"app\")))")
       ("app.lisp" . "(in-package :cl-user)")
       (,dep-asd . "(defsystem \"warm-dep\" :components ((:file \"dep\")))")
       (,dep-src . "(in-package :cl-user)"))
     (lambda (path)
       (unwind-protect
            (progn
              (asdf:load-asd (funcall path dep-asd))
              (asdf:load-asd (funcall path "owned-app.asd"))
              (asdf:load-system "owned-app")
              (let* ((fasl (asdf:apply-output-translations
                            (compile-file-pathname (funcall path dep-src))))
                     (stamp (file-write-date fasl))
                     (result
                       (let ((cl-mcp/src/system-loader-core:*system-load-lock-wrapper*
                               (lambda (load)
                                 ;; The registry binding belongs on the load thread.
                                 (let ((asdf:*central-registry*
                                         (cons (funcall path vendor) asdf:*central-registry*)))
                                   (funcall load)))))
                         (when fresh-registry (asdf:clear-system "warm-dep"))
                         (load-system "owned-app" :clear-fasls t))))
                (ok (equal "loaded" (gethash "status" result)))
                (ok (eql 1 (gethash "fasls_deleted" result)))
                (ok (and (probe-file fasl) (= stamp (file-write-date fasl))))))
         (asdf:clear-system "owned-app")
         (asdf:clear-system "warm-dep"))))))


(deftest dependency-warnings-policy
  (flet ((run (dep app options &key missing-output (root t) (vendor ".qlot/"))
           (%call-with-probe-files
            `(("policy-app.asd" . "(defsystem \"policy-app\" :depends-on (\"policy-dep\") :components ((:file \"app\")))")
              ("app.lisp" . ,app)
              (,(concatenate 'string vendor "policy-dep.asd") .
               ,(if missing-output
                    "(defsystem \"policy-dep\" :components
                       ((:file \"dep\" :perform (compile-op :after (op file)
                         (delete-file (first (output-files op file)))))))"
                    "(defsystem \"policy-dep\" :components ((:file \"dep\")))"))
              (,(concatenate 'string vendor "dep.lisp") . ,dep))
            (lambda (path)
              (unwind-protect
                   (let ((cl-mcp/src/project-root:*project-root* (and root (funcall path "./"))))
                     (asdf:load-asd (funcall path (concatenate 'string vendor "policy-dep.asd")))
                     (asdf:load-asd (funcall path "policy-app.asd"))
                     (apply #'load-system "policy-app" options))
                (asdf:clear-system "policy-app")
                (asdf:clear-system "policy-dep"))))))
    (let ((warn "(eval-when (:compile-toplevel) (warn \"cold compile warning\"))")
          (clean "(in-package :cl-user)")
          (policy '(:dependency-warnings "warn")))
      (ok (equal "error" (gethash "status" (run warn clean nil))))
      (ok (equal "loaded" (gethash "status" (run warn clean policy :root nil))))
      (ok (equal "loaded" (gethash "status" (run warn clean policy :vendor "vendor/policy-dep/"))))
      (let ((result (run warn clean policy)))
        (ok (equal "loaded" (gethash "status" result)))
        (let ((warning (%warning-with "cold compile warning" (gethash "warning_records" result))))
          (ok (%outside-p warning))
          (ok (null (gethash "fails_compile" warning)))))
      (ok (equal "error" (gethash "status" (run clean warn policy))))
      (ok (equal "error" (gethash "status" (run warn clean policy :missing-output t))))
      (ok (equal "error" (gethash "status" (run "(defun invalid (1) 3)" clean policy))))
      (ok (equal "error" (gethash "status" (run "(error \"load fails\")" clean policy)))))))

(deftest load-system-allows-a-late-dependency-warning
  (call-with-late-warning-project
   (lambda (root)
     (let ((asdf:*central-registry* (cons root asdf:*central-registry*)))
       (unwind-protect
            (let* ((result (load-system "clmcp-late-app" :force nil :timeout-seconds nil
                                                       :dependency-warnings "warn"))
                   (records (gethash "warning_records" result)))
              (ok (equal "loaded" (gethash "status" result)) (gethash "message" result))
              (dolist (message '("bootstrap compile warning" "late dependency compile warning"))
                (let ((record (%warning-with message records)))
                  (ok (%outside-p record))
                  (when record
                    (ok (not (nth-value 1 (gethash "fails_compile" record))))))))
         (mapc #'asdf:clear-system
               '("clmcp-late-app" "clmcp-late-bootstrap" "clmcp-late-dep")))))))

(deftest load-system-keeps-a-shared-project-sources-warning-strict
  (%call-with-probe-files
   '(("shared-warning-app.asd" .
      "(defsystem \"shared-warning-app\" :defsystem-depends-on (\"shared-warning-bootstrap\")
         :depends-on (\"shared-warning-bootstrap/shared\") :components ((:file \"shared\")))")
     ("shared-warning-bootstrap.asd" .
      "(defsystem \"shared-warning-bootstrap\" :components ((:file \"bootstrap\")))
       (defsystem \"shared-warning-bootstrap/shared\" :components ((:file \"shared\")))")
     ("bootstrap.lisp" . "(eval-when (:compile-toplevel) (warn \"bootstrap compile warning\"))")
     ("shared.lisp" . "(eval-when (:compile-toplevel) (warn \"shared source compile warning\"))"))
   (lambda (path)
     (let* ((root (truename (funcall path "./")))
            (asdf:*central-registry* (cons root asdf:*central-registry*))
            (asdf/output-translations:*output-translations*
              (list (cons (list (uiop:wilden root) t) (asdf:ensure-output-translations)))))
       (unwind-protect
            (let* ((result (load-system "shared-warning-app" :force nil :timeout-seconds nil
                                                            :dependency-warnings "warn"))
                   (records (gethash "warning_records" result))
                   (bootstrap (%warning-with "bootstrap compile warning" records))
                   (shared (%warning-with "shared source compile warning" records)))
              (ok (equal "error" (gethash "status" result)))
              (ok (%outside-p bootstrap))
              (ok (%own-p shared))
              (when shared
                (ok (eq t (gethash "fails_compile" shared)))))
         (mapc #'asdf:clear-system
               '("shared-warning-app" "shared-warning-bootstrap/shared"
                 "shared-warning-bootstrap")))))))

(deftest load-system-clear-fasls-preserves-warm-dependency
  (%check-preserved-warm-dependency ".qlot/"))

(deftest load-system-preserves-a-primary-systems-qlot-output
  (flet ((check (clear-fasls)
           (%call-with-probe-files
            '(("qlot-family.asd" .
               "(defsystem \"qlot-family\" :pathname \"src/\" :components ((:file \"app\")))
                (defsystem \"qlot-family/vendor\" :pathname \".qlot/vendor/\"
                  :components ((:file \"dep\")))
                (defsystem \"qlot-family/cli\" :pathname \"cli/\"
                  :depends-on (\"qlot-family\" \"qlot-family/vendor\") :components ((:file \"cli\")))")
              ("src/app.lisp" . "(in-package :cl-user)")
              (".qlot/vendor/dep.lisp" . "(in-package :cl-user)")
              ("cli/cli.lisp" . "(in-package :cl-user)"))
            (lambda (path)
              (let* ((root (truename (funcall path "./")))
                     (asdf:*central-registry* (cons root asdf:*central-registry*))
                     (asdf/output-translations:*output-translations*
                       (list (cons (list (uiop:wilden root) t) (asdf:ensure-output-translations))))
                     (dep-source (funcall path ".qlot/vendor/dep.lisp"))
                     (dep-fasl (compile-file-pathname dep-source)))
                (unwind-protect
                     (let* ((epoch (encode-universal-time 0 0 0 1 1 1970 0))
                            (older (- (get-universal-time) epoch 60)))
                       (dolist (file '("src/app.lisp" "cli/cli.lisp"))
                         (uiop:symbol-call :sb-posix :utimes (namestring (funcall path file))
                                           older older))
                       (asdf:load-system "qlot-family/cli")
                       (let* ((stamp (file-write-date dep-fasl))
                              (unix (- stamp epoch)))
                         (uiop:symbol-call :sb-posix :utimes (namestring dep-source) unix unix)
                         (let ((result (load-system "qlot-family/cli" :force (not clear-fasls)
                                                                      :clear-fasls clear-fasls
                                                                      :timeout-seconds nil)))
                           (ok (equal "loaded" (gethash "status" result))
                               (gethash "message" result))
                           (if clear-fasls
                               (ok (eql 2 (gethash "fasls_deleted" result)))
                               (ok (null (gethash "same_second_fasls_deleted" result))))
                           (ok (and (probe-file dep-fasl)
                                    (eql stamp (file-write-date dep-fasl)))))))
                  (mapc #'asdf:clear-system
                        '("qlot-family/cli" "qlot-family/vendor" "qlot-family"))))))))
    (asdf/session:with-asdf-session (:override t :override-cache t)
      (testing "clear_fasls applies the directory rule to all members of the ASDF primary"
        (check t))
      (testing "same-second cleanup also preserves the shared output"
        (check nil)))))

(deftest load-system-reloading-a-vendored-system-preserves-unregistered-sibling
  (%call-with-probe-files
   '(("qlot-selected.asd" .
      "(defsystem \"qlot-selected\" :pathname \".qlot/selected/\"
         :components ((:file \"selected\")))")
     (".qlot/selected/selected.lisp" . "(in-package :cl-user)")
     (".qlot/sibling/sibling.lisp" . "(in-package :cl-user)"))
   (lambda (path)
     (let* ((root (truename (funcall path "./")))
            (asdf:*central-registry* (cons root asdf:*central-registry*))
            (asdf/output-translations:*output-translations*
              (list (cons (list (uiop:wilden root) t) (asdf:ensure-output-translations))))
            (sibling (funcall path ".qlot/sibling/sibling.lisp")))
       (unwind-protect
            (let* ((fasl (compile-file sibling))
                   (stamp (file-write-date fasl))
                   (unix (- stamp (encode-universal-time 0 0 0 1 1 1970 0))))
              (uiop:symbol-call :sb-posix :utimes (namestring sibling) unix unix)
              (asdf:load-system "qlot-selected")
              (let ((result (load-system "qlot-selected" :timeout-seconds nil)))
                (ok (equal "loaded" (gethash "status" result)) (gethash "message" result))
                (ok (probe-file fasl) "the sibling's shared FASL remains")))
         (asdf:clear-system "qlot-selected"))))))

(deftest load-system-clear-fasls-reuses-a-warm-qlot-component
  (%call-with-probe-files
   '(("qlot-component.asd" .
      "(defsystem \"qlot-component\" :components ((:file \"app\") (:file \".qlot/vendor/dep\")))")
     ("app.lisp" . "(in-package :cl-user)")
     (".qlot/vendor/dep.lisp" .
      "(eval-when (:compile-toplevel)
         (when (probe-file (merge-pathnames \"warmed.marker\" *compile-file-truename*))
           (warn \"compiled a warm qlot component\")))"))
   (lambda (path)
     (let* ((root (truename (funcall path "./")))
            (asdf:*central-registry* (cons root asdf:*central-registry*))
            (asdf/output-translations:*output-translations*
              (list (cons (list (uiop:wilden root) t) (asdf:ensure-output-translations)))))
       (unwind-protect
            (asdf/session:with-asdf-session (:override t :override-cache t)
              (asdf:load-system "qlot-component")
              (with-open-file (marker (funcall path ".qlot/vendor/warmed.marker") :direction :output)
                (write-line "warmed" marker))
              (let ((result (load-system "qlot-component" :force nil :clear-fasls t
                                                          :timeout-seconds nil)))
                (ok (equal "loaded" (gethash "status" result)) (gethash "message" result))
                (ok (eql 1 (gethash "fasls_deleted" result)))
                (ok (probe-file (compile-file-pathname (funcall path "app.lisp"))))))
         (asdf:clear-system "qlot-component"))))))

(deftest load-system-clear-fasls-preserves-tracked-vendor
  (%check-preserved-warm-dependency "vendor/warm-dep/"))

(deftest load-system-clear-fasls-preserves-unregistered-tracked-vendor
  (%check-preserved-warm-dependency "vendor/warm-dep/" :fresh-registry t))

(deftest load-system-clear-fasls-recompiles-package-inferred
  (testing "clear_fasls recompiles dependency subsystems regardless of timestamps"
    ;; ASDF's :FORCE T only forces the NAMED system, not its
    ;; dependencies.  For package-inferred systems the actual code
    ;; lives in dependency subsystems (\"fixture/src/main\"), so a
    ;; source rewrite landing in the same second as the previous
    ;; compile is masked by second-granularity FILE-WRITE-DATE and
    ;; the stale fasl gets reloaded.  clear_fasls must delete the
    ;; cached fasls so recompilation happens unconditionally.
    (let* ((dir (merge-pathnames "clmcp-clear-fasls-fixture/"
                                 (uiop:temporary-directory)))
           (src-dir (merge-pathnames "src/" dir))
           (asd (merge-pathnames "clmcp-clear-fasls-fixture.asd" dir))
           (main (merge-pathnames "main.lisp" src-dir)))
      (unwind-protect
          (flet ((write-main (value)
                   (with-open-file (out main :direction :output
                                             :if-exists :supersede)
                     (format out "(defpackage #:clmcp-clear-fasls-fixture/src/main~%~
                                    (:use #:cl)~%  (:export #:answer))~%~
                                  (in-package #:clmcp-clear-fasls-fixture/src/main)~%~
                                  (defun answer () ~A)~%"
                             value))))
            (uiop:delete-directory-tree dir :validate t
                                            :if-does-not-exist :ignore)
            (ensure-directories-exist src-dir)
            (with-open-file (out asd :direction :output
                                     :if-exists :supersede)
              (write-string "(asdf:defsystem \"clmcp-clear-fasls-fixture\"
  :class :package-inferred-system
  :depends-on (\"clmcp-clear-fasls-fixture/src/main\"))" out))
            (write-main 1)
            (asdf:load-asd asd)
            (ok (string= "loaded"
                         (gethash "status"
                                  (load-system "clmcp-clear-fasls-fixture"))))
            (ok (= 1 (funcall (find-symbol
                               "ANSWER" "CLMCP-CLEAR-FASLS-FIXTURE/SRC/MAIN"))))
            ;; Rewrite the dependency subsystem's source immediately —
            ;; almost always within the same second as the compile above,
            ;; which is exactly the case clear_fasls must defeat.
            (write-main 2)
            (ok (string= "loaded"
                         (gethash "status"
                                  (load-system "clmcp-clear-fasls-fixture"
                                               :clear-fasls t))))
            (ok (= 2 (funcall (find-symbol
                               "ANSWER" "CLMCP-CLEAR-FASLS-FIXTURE/SRC/MAIN")))
                "clear_fasls must pick up a same-second source rewrite"))
        (uiop:delete-directory-tree dir :validate t
                                        :if-does-not-exist :ignore)))))

(deftest load-system-force-recompiles-a-same-second-edit
  (testing "force=true recompiles a file written in the same second as its fasl"
    ;; ASDF compares timestamps at one-second resolution. Set the source
    ;; timestamp to the FASL's timestamp to reproduce a same-second edit.
    (require :sb-posix)
    (let* ((name "clmcp-same-second-fixture")
           (dir (merge-pathnames (format nil "~A/" name) (uiop:temporary-directory)))
           (main (merge-pathnames "src/main.lisp" dir))
           (package (format nil "~:@(~A~)/SRC/MAIN" name)))
      (unwind-protect
          (flet ((write-main (value)
                   (with-open-file (out main :direction :output :if-exists :supersede)
                     (format out "(defpackage #:~A/src/main (:use #:cl) (:export #:answer))~%~
                                  (in-package #:~A/src/main)~%~
                                  (defun answer () ~A)~%"
                             name name value)))
                 (answer ()
                   (funcall (find-symbol "ANSWER" package))))
            (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)
            (ensure-directories-exist main)
            (with-open-file (out (merge-pathnames (format nil "~A.asd" name) dir)
                                 :direction :output :if-exists :supersede)
              (format out "(asdf:defsystem ~S :class :package-inferred-system ~
                             :depends-on (~S))~%"
                      name (format nil "~A/src/main" name)))
            (write-main 1)
            (asdf:load-asd (merge-pathnames (format nil "~A.asd" name) dir))
            (ok (string= "loaded" (gethash "status" (load-system name))))
            (ok (= 1 (answer)))
            (write-main 2)
            (let* ((fasl (asdf:apply-output-translations (compile-file-pathname main)))
                   (unix (- (file-write-date fasl) (encode-universal-time 0 0 0 1 1 1970 0))))
              (uiop:symbol-call :sb-posix :utimes (namestring main) unix unix))
            (let ((ht (load-system name)))
              (ok (string= "loaded" (gethash "status" ht)))
              (ok (= 2 (answer)) "the edit is what runs")
              (ok (eql 1 (gethash "same_second_fasls_deleted" ht))
                  "the response counts the fasl it deleted")
              (ok (search "Deleted 1 FASL whose source was written in the same second"
                          (let ((content (gethash "content"
                                                  (build-load-system-response name ht))))
                            (gethash "text" (aref content 0))))
                  "and the text says so")))
        (ignore-errors (asdf:clear-system name))
        (ignore-errors (asdf:clear-system (format nil "~A/src/main" name)))
        (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))

(deftest load-system-does-not-count-a-newer-source-as-same-second
  ;; A source newer than its fasl is ASDF's to recompile; counting it said
  ;; "written in the same second" after every ordinary edit.
  (require :sb-posix)
  (let* ((name "clmcp-newer-source-fixture")
         (dir (merge-pathnames (format nil "~A/" name) (uiop:temporary-directory)))
         (main (merge-pathnames "src/main.lisp" dir))
         (package (format nil "~:@(~A~)/SRC/MAIN" name)))
    (unwind-protect
        (flet ((write-main (value)
                 (with-open-file (out main :direction :output :if-exists :supersede)
                   (format out "(defpackage #:~A/src/main (:use #:cl) (:export #:answer))~%~
                                (in-package #:~A/src/main)~%~
                                (defun answer () ~A)~%"
                           name name value))))
          (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)
          (ensure-directories-exist main)
          (with-open-file (out (merge-pathnames (format nil "~A.asd" name) dir)
                               :direction :output :if-exists :supersede)
            (format out "(asdf:defsystem ~S :class :package-inferred-system ~
                           :depends-on (~S))~%"
                    name (format nil "~A/src/main" name)))
          (write-main 1)
          (asdf:load-asd (merge-pathnames (format nil "~A.asd" name) dir))
          (ok (string= "loaded" (gethash "status" (load-system name))))
          (write-main 2)
          (let* ((fasl (asdf:apply-output-translations (compile-file-pathname main)))
                 (unix (+ 30 (- (file-write-date fasl)
                                (encode-universal-time 0 0 0 1 1 1970 0)))))
            (uiop:symbol-call :sb-posix :utimes (namestring main) unix unix))
          (let ((ht (load-system name)))
            (ok (= 2 (funcall (find-symbol "ANSWER" package))) "the edit is what runs")
            (ok (member (gethash "same_second_fasls_deleted" ht) '(nil 0))
                (format nil "no fasl is counted as same-second (~S)"
                        (gethash "same_second_fasls_deleted" ht)))
            (ok (null (search "same second"
                              (let ((content (gethash "content"
                                                      (build-load-system-response name ht))))
                                (gethash "text" (aref content 0)))))
                "and the text does not say so")))
      (ignore-errors (asdf:clear-system name))
      (ignore-errors (asdf:clear-system (format nil "~A/src/main" name)))
      (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore))))

(deftest warning-record-message-is-not-cut-at-the-printer-margin
  ;; SBCL formats many compiler messages in a logical block, so printed at the
  ;; default margin they wrap mid-sentence -- and a style warning is shown by
  ;; its first line.
  (let* ((words (format nil "~{~A~^ ~}" (loop repeat 30 collect "word")))
         (warning (make-condition 'sb-int:simple-style-warning
                                  :format-control "~@<~A ~A~:@>"
                                  :format-arguments (list words words)))
         (message (getf (cl-mcp/src/warning-records:%make-warning-record warning)
                        :message)))
    (ok (null (position #\Newline message))
        (format nil "one line: ~S" message))))

(deftest fasl-source-directory-distinguishes-inferred-and-explicit-children
  (let* ((name (format nil "fasl-owner-~D" (random 1000000000)))
         (child (concatenate 'string name "/sub"))
         (file (merge-pathnames (format nil "~A.asd" name) (uiop:temporary-directory)))
         (other (merge-pathnames "sub/explicit.asd" (uiop:temporary-directory))))
    (flet ((check (class path expected-file owner)
             (asdf:clear-system child)
             (asdf/system-registry:register-system
              (make-instance class :name child :source-file path))
             (multiple-value-bind (dir from)
                 (cl-mcp/src/utils/fasls:fasl-source-directory child)
               (ok (equal (uiop:pathname-directory-pathname expected-file) dir))
               (ok (equal owner from)))))
      (unwind-protect
           (progn
             (asdf/system-registry:register-system
              (make-instance 'asdf:package-inferred-system :name name :source-file file))
             ;; Older ASDF has no source file for the inferred child.
             (check 'asdf:package-inferred-system nil file name)
             (check 'asdf:package-inferred-system file file name)
             (check 'asdf:system file file child)
             (check 'asdf:system other other child))
        (asdf:clear-system child)
        (asdf:clear-system name)))))

(deftest load-system-clear-fasls-on-a-subsystem-clears-its-primary
  (testing "clear_fasls given a package-inferred subsystem recompiles its dependencies (#167)"
    ;; A subsystem such as fixture/src/contracts shares its primary system's
    ;; source directory. Future-dated FASLs make a stale cache reproducible.
    (let* ((name "clmcp-clear-fasls-sub")
           (dir (merge-pathnames (format nil "~A/" name) (uiop:temporary-directory)))
           (src-dir (merge-pathnames "src/" dir))
           (impl (merge-pathnames "impl.lisp" src-dir)))
      (unwind-protect
           (flet ((write-impl (body)
                    (with-open-file (out impl :direction :output :if-exists :supersede)
                      (format out "(defpackage #:~A/src/impl (:use #:cl) (:export #:twice))~%~
                                   (in-package #:~A/src/impl)~%~
                                   (defun twice (x) ~A)~%"
                              name name body)))
                  (twice (x)
                    (funcall (find-symbol "TWICE" (format nil "~:@(~A~)/SRC/IMPL" name)) x))
                  (date-fasls-ahead ()
                    (let ((future (- (+ (get-universal-time) 120) 2208988800)))
                      (dolist (fasl (directory
                                     (merge-pathnames
                                      "**/*.fasl" (asdf:apply-output-translations dir))))
                        (uiop:symbol-call :sb-posix :utimes
                                          (namestring fasl) future future)))))
             (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)
             (ensure-directories-exist src-dir)
             (with-open-file (out (merge-pathnames (format nil "~A.asd" name) dir)
                                  :direction :output :if-exists :supersede)
               (format out "(asdf:defsystem ~S :class :package-inferred-system~%~
                             :depends-on (~S))~%"
                       name (format nil "~A/src/impl" name)))
             (with-open-file (out (merge-pathnames "contracts.lisp" src-dir)
                                  :direction :output :if-exists :supersede)
               (format out "(defpackage #:~A/src/contracts (:use #:cl)~%~
                             (:import-from #:~A/src/impl #:twice))~%~
                            (in-package #:~A/src/contracts)~%"
                       name name name))
             (write-impl "(+ x x 1)")
             (asdf:load-asd (merge-pathnames (format nil "~A.asd" name) dir))
             (let ((subsystem (format nil "~A/src/contracts" name)))
               (ok (string= "loaded" (gethash "status" (load-system subsystem))))
               (ok (= 7 (twice 3)) "precondition: the wrong definition is loaded")
               (write-impl "(* 2 x)")
               (date-fasls-ahead)
               (asdf:clear-system (format nil "~A/src/impl" name))
               (asdf:clear-system subsystem)
               (let ((ht (load-system subsystem :clear-fasls t)))
                 (ok (string= "loaded" (gethash "status" ht)))
                 (ok (= 2 (gethash "fasls_deleted" ht 0))
                     "both the target and its imported implementation were recompiled")
                 (ok (equal (uiop:native-namestring
                             (truename (merge-pathnames (format nil "~A.asd" name) dir)))
                            (gethash "resolved_asd" ht)))
                 (ok (equal name (gethash "fasls_cleared_from" ht))
                     "from the primary system's directory")
                 (ok (search "clear_fasls: deleted"
                             (gethash "text"
                                      (aref (gethash "content"
                                                     (build-load-system-response
                                                      subsystem ht))
                                            0)))
                     "and the response says how many"))
               (ok (= 6 (twice 3)) "the edited dependency was recompiled")))
        (ignore-errors (asdf:clear-system name))
        (uiop:delete-directory-tree dir :validate t :if-does-not-exist :ignore)))))

(deftest load-system-response-says-when-clear-fasls-deleted-nothing
  (testing "a clear_fasls that deleted nothing is not silent"
    (let ((ht (make-hash-table :test #'equal)))
      (setf (gethash "status" ht) "loaded"
            (gethash "duration_ms" ht) 5
            (gethash "warnings" ht) 0
            (gethash "fasls_deleted" ht) 0)
      (let ((text (gethash "text" (aref (gethash "content"
                                                 (build-load-system-response "nowhere" ht))
                                        0))))
        (ok (search "clear_fasls deleted no FASLs" text) text)
        (ok (search "no source directory found for nowhere" text) text)))))
