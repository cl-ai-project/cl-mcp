;;;; tests/repl-test.lisp

(defpackage #:cl-mcp/tests/repl-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/repl #:repl-eval)
  (:import-from #:cl-mcp/src/inspect #:generate-result-preview)
  (:import-from #:cl-mcp/src/object-registry #:inspectable-p))


(in-package #:cl-mcp/tests/repl-test)

(defparameter *timeout-flag* nil)

(deftest repl-eval-simple
  (testing "(+ 1 2) returns 3 as a string"
    (multiple-value-bind (printed value)
        (repl-eval "(+ 1 2)")
      (ok (string= printed "3"))
      (ok (= value 3)))))

(deftest repl-eval-multiple-forms
  (testing "evaluates forms sequentially and returns last value"
    (let ((input "(defparameter *x* 10) (incf *x* 2) (* *x* 2)"))
      (multiple-value-bind (printed value)
          (repl-eval input)
        (ok (string= printed "24"))
        (ok (= value 24))))))

(deftest repl-eval-read-eval-enabled
  (testing "#.(...) is evaluated at read time"
    (multiple-value-bind (printed value)
        (repl-eval "#.(+ 1 2)")
      (ok (string= printed "3"))
      (ok (= value 3)))))

(deftest repl-eval-print-length
  (testing "respects print-length when printing result"
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval "(list 1 2 3 4)" :print-length 2)
      (ok (equal value '(1 2 3 4)))
      (ok (search "..." printed))
      (ok (string= stdout ""))
      (ok (string= stderr "")))))

(deftest repl-eval-captures-stdout-stderr
  (testing "captures stdout and stderr separately"
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval "(progn (format t \"hi\") (format *error-output* \"oops\") 99)")
      (ok (string= printed "99"))
      (ok (= value 99))
      (ok (string= stdout "hi"))
      (ok (string= stderr "oops")))))

(deftest repl-eval-invalid-package
  (testing "returns error string when package is missing"
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval "(+ 1 1)" :package "NO-SUCH-PACKAGE")
      (ok (search "does not exist" printed))
      (ok (string= printed value))
      (ok (string= stdout ""))
      (ok (string= stderr "")))))

(deftest repl-eval-timeout
  (testing "timeouts return a descriptive string without hanging"
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval "(loop)" :timeout-seconds 0.1d0)
      (ok (search "timed out" printed))
      (ok (eql value :timeout))
      (ok (string= stdout ""))
      (ok (string= stderr "")))))

(deftest repl-eval-timeout-kills-worker
  (testing "timeout stops the worker thread so side effects never run"
    (setf *timeout-flag* nil)
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval "(progn (sleep 2) (setf cl-mcp/tests/repl-test::*timeout-flag* :done))"
                   :timeout-seconds 0.1d0)
      (ok (search "timed out" printed))
      (ok (eql value :timeout))
      (ok (string= stdout ""))
      (ok (string= stderr ""))
      ;; give any stray worker time to run if it survived; it should not.
      (sleep 0.2d0)
      (ok (null *timeout-flag*)))))

(deftest repl-eval-safe-read-disables-reader-eval
  (testing "safe-read prevents #. reader evaluation"
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval "#.(+ 1 2)" :safe-read t)
      (ok (or (search "#." printed) (search "read-eval" printed) (search "reader" printed)))
      (ok (string= printed value))
      (ok (string= stdout ""))
      (ok (string= stderr "")))))

(deftest repl-eval-package-error-clean-message
  (testing "package-error returns clean message without backtrace"
    ;; (in-package :nonexistent) signals a real PACKAGE-ERROR condition,
    ;; unlike %resolve-eval-package which signals SIMPLE-ERROR.
    (multiple-value-bind (printed value stdout stderr error-context)
        (repl-eval "(in-package :no-such-package-xyz-999)")
      (declare (ignore stdout stderr))
      (ok (search "Package error" printed)
          "printed should start with Package error prefix")
      (ok (string= printed value)
          "printed and raw value should be the same string")
      ;; Should NOT have a backtrace
      (ok (not (search "Backtrace" printed))
          "should not contain backtrace")
      ;; Should have minimal error-context (condition type + message, no frames)
      (ok error-context
          "package-error should produce minimal error-context")
      (ok (getf error-context :condition-type)
          "error-context should have condition-type")
      (ok (getf error-context :message)
          "error-context should have message")
      (ok (null (getf error-context :frames))
          "error-context should have no backtrace frames"))))

(deftest repl-eval-package-arg-not-found-signals-package-error
  (testing "package keyword arg with nonexistent package signals package-error cleanly"
    ;; This tests the %resolve-eval-package path which signals
    ;; %package-not-found-error (a subtype of package-error).
    (multiple-value-bind (printed value stdout stderr error-context)
        (repl-eval "(+ 1 1)" :package "NONEXISTENT-PKG-12345")
      (declare (ignore stdout stderr))
      (ok (search "does not exist" printed)
          "printed should contain 'does not exist'")
      (ok (string= printed value)
          "printed and raw value should be the same string")
      ;; Should NOT have a backtrace (caught by package-error handler)
      (ok (not (search "Backtrace" printed))
          "should not contain backtrace")
      ;; Should have minimal error-context
      (ok error-context
          "should produce error-context")
      (ok (getf error-context :condition-type)
          "error-context should have condition-type")
      (ok (search "PACKAGE" (getf error-context :condition-type))
          "condition-type should indicate a package error")
      (ok (null (getf error-context :frames))
          "error-context should have no backtrace frames"))))

(deftest repl-eval-package-case-insensitive
  (testing "lowercase package name is accepted (case-insensitive lookup)"
    (multiple-value-bind (printed value)
        (repl-eval "(+ 1 1)" :package "cl-user")
      (ok (string= printed "2") "lowercase 'cl-user' should resolve correctly")
      (ok (= value 2))))
  (testing "mixed-case package name is accepted"
    (multiple-value-bind (printed value)
        (repl-eval "(+ 3 4)" :package "Cl-User")
      (ok (string= printed "7") "mixed-case 'Cl-User' should resolve correctly")
      (ok (= value 7)))))

(deftest repl-eval-reader-error-clean-message
  (testing "reader-error returns clean message without backtrace"
    ;; #.(+ 1 2) with safe-read=t signals READER-ERROR (not END-OF-FILE).
    ;; END-OF-FILE from unbalanced parens is not a subtype of READER-ERROR.
    (multiple-value-bind (printed value stdout stderr error-context)
        (repl-eval "#.(+ 1 2)" :safe-read t)
      (declare (ignore stdout stderr))
      (ok (or (search "Reader error" printed)
              (search "reader error" printed)
              (search "read-eval" (string-downcase printed)))
          "printed should indicate reader error")
      (ok (string= printed value)
          "printed and raw value should be the same string")
      ;; Should NOT have a backtrace
      (ok (not (search "Backtrace" printed))
          "should not contain backtrace")
      ;; Should have minimal error-context (condition type + message, no frames)
      (ok error-context
          "reader-error should produce minimal error-context")
      (ok (getf error-context :condition-type)
          "error-context should have condition-type")
      (ok (getf error-context :message)
          "error-context should have message")
      (ok (null (getf error-context :frames))
          "error-context should have no backtrace frames"))))

(deftest repl-eval-max-output-length
  (testing "max-output-length truncates printed result"
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval "(make-string 20 :initial-element #\\a)" :max-output-length 5)
      (declare (ignore value))
      (ok (search "...(truncated)" printed))
      (ok (<= (length printed) (+ 5 (length "...(truncated)"))))
      (ok (string= stdout ""))
      (ok (string= stderr "")))))

(defclass counted-result ()
  ((writes :initform 0 :accessor result-writes)))

(defmethod print-object ((value counted-result) stream)
  ;; SBCL can first call this printer to discover shared objects. Count the
  ;; writes of the final rendering pass, whose stream receives the result.
  (setf (result-writes value) 0)
  (dotimes (i 32)
    (incf (result-writes value))
    (write-char #\x stream)))

(deftest repl-eval-stops-printing-at-the-output-limit
  (dolist (limit '(0 3 32))
    (multiple-value-bind (printed value stdout stderr context)
        (repl-eval "(make-instance 'counted-result)"
                   :package "CL-MCP/TESTS/REPL-TEST" :max-output-length limit)
      (ok (string= printed (concatenate 'string (make-string limit :initial-element #\x)
                                        (if (< limit 32) "...(truncated)" ""))))
      (ok (= (result-writes value) (min 32 (1+ limit))))
      (ok (and (string= "" stdout) (string= "" stderr) (null context))))))

(deftest repl-eval-captures-compiler-warnings
  (testing "compiler warnings are routed to stderr"
    (let* ((fn (gensym "WARN-FN-"))
           (var (gensym "UNDEFINED-VAR-"))
           (code (format nil "(defun ~A (x) (+ x ~A))" fn var)))
      (multiple-value-bind (_printed _value stdout stderr)
          (repl-eval code)
        (declare (ignore _printed _value stdout))
        (ok (search (symbol-name var)
                    stderr
                    :test #'char-equal))))))

(deftest repl-eval-captures-compiler-warnings-under-compilation-unit
  (testing "compiler warnings are captured even under an outer compilation unit"
    #+sbcl
    (sb-ext::with-compilation-unit ()
      (let* ((fn (gensym "WARN-FN-"))
             (var (gensym "UNDEFINED-VAR-"))
             (code (format nil "(defun ~A (x) (+ x ~A))" fn var)))
        (multiple-value-bind (printed value stdout stderr)
            (repl-eval code)
          (declare (ignore printed value stdout))
          (ok (search (symbol-name var) stderr :test #'char-equal)))))))

(defun %call-with-warning-system (body thunk)
  "Make the ASDF system clmcp-repl-warn-fixture, whose one file holds BODY in its
own package, call THUNK with the system's name and its file's pathname, and
remove everything again."
  (let* ((root (uiop:ensure-directory-pathname
                (uiop:merge-pathnames*
                 (format nil "clmcp-repl-warn-~36R/"
                         (random most-positive-fixnum (make-random-state t)))
                 (uiop:temporary-directory))))
         (system "clmcp-repl-warn-fixture")
         (package-name "CLMCP-REPL-WARN-FIXTURE")
         (asd (uiop:merge-pathnames* "clmcp-repl-warn-fixture.asd" root))
         (file (uiop:merge-pathnames* "body.lisp" root)))
    (unwind-protect
         (progn
           (ensure-directories-exist root)
           (with-open-file (out asd :direction :output :if-exists :supersede)
             (write-string "(defsystem \"clmcp-repl-warn-fixture\"
  :components ((:file \"body\")))" out))
           (with-open-file (out file :direction :output :if-exists :supersede)
             (format out "(defpackage #:clmcp-repl-warn-fixture (:use #:cl))~%~
                          (in-package #:clmcp-repl-warn-fixture)~%~A~%"
                     body))
           (asdf:load-asd asd)
           (funcall thunk system file))
      (asdf:clear-system system)
      (ignore-errors (delete-package package-name))
      ;; Both paths are computed, so each deletion checks it is the fixture's.
      (flet ((fixture-dir-p (path)
               (search "clmcp-repl-warn-" (namestring path))))
        (uiop:delete-directory-tree root :validate #'fixture-dir-p
                                         :if-does-not-exist :ignore)
        ;; ASDF's FASLs of it, in its output-translation cache.
        (ignore-errors
         (uiop:delete-directory-tree (asdf:apply-output-translations root)
                                     :validate #'fixture-dir-p
                                     :if-does-not-exist :ignore))))))

(deftest repl-eval-asdf-load-system-refuses-a-full-warning
  ;; compile-file's failure flag is what ASDF fails a build on, and a full
  ;; WARNING muffled by an outer handler is never counted towards it: muffled,
  ;; asdf:load-system in repl-eval loaded a file that ASDF itself refuses.
  (%call-with-warning-system
   "(defun two-arguments (a b) (+ a b))
(defun wrong-arity () (two-arguments 1 2 3))"
   (lambda (system file)
     (testing "compile-file reports the compile as failed"
       ;; Under a name of its own: a body.fasl beside the source would be the
       ;; one ASDF loads when output translations are disabled.
       (ok (equal "t" (repl-eval (format nil "(nth-value 2 (compile-file ~S :output-file ~S))"
                                         (namestring file)
                                         (namestring (make-pathname :name "direct"
                                                                    :type "fasl"
                                                                    :defaults file)))))))
     (testing "asdf:load-system fails with ASDF's own error"
       (multiple-value-bind (printed value stdout stderr error-context)
           ;; No :force: under rove's test-op this is a nested OPERATE, which
           ;; refuses one, and the system is new to ASDF anyway.
           (repl-eval (format nil "(asdf:load-system ~S)" system))
         (declare (ignore value stdout))
         (ok (search "COMPILE-FILE-ERROR" printed))
         (ok (search "COMPILE-FILE-ERROR" (getf error-context :condition-type)))
         (ok (search "called with three arguments" stderr)
             "the warning's text is still in stderr")
         ;; repl-eval closes its compilation unit before reading stderr. The
         ;; inner handler catches ASDF's error, so the count comes from ASDF.
         (ok (search "caught 1 fatal ERROR condition" stderr)
             (format nil "the compilation unit's trailer is in stderr: ~A" stderr)))))))

(deftest repl-eval-error-leaves-no-compilation-trailer
  ;; Caught outside repl-eval's own compilation unit, an error aborted that
  ;; unit, which then reported "compilation unit aborted / caught 1 fatal ERROR
  ;; condition" for an evaluation that compiled nothing wrong.
  (multiple-value-bind (printed value stdout stderr error-context)
      (repl-eval "(error \"boom\")")
    (declare (ignore value stdout))
    (ok (search "boom" printed))
    (ok (getf error-context :condition-type) "it is reported as an error")
    (ok (string= "" stderr) (format nil "stderr is empty: ~S" stderr))))

(deftest repl-eval-an-unwind-a-cleanup-takes-over-is-a-result
  ;; A cleanup form may leave for an exit point of its own, abandoning the
  ;; unwind repl-eval's error handler began (CLHS 5.2).  The evaluation then
  ;; completes, and its value is the result -- not an error, and not a
  ;; TYPE-ERROR from treating that value as the error's message.
  (multiple-value-bind (printed value stdout stderr error-context)
      (repl-eval "(block b (unwind-protect (error \"a\") (return-from b :cleaned)))")
    (declare (ignore value stdout stderr))
    (ok (equal ":cleaned" printed) (format nil "the value is the result: ~A" printed))
    (ok (null error-context) "and no error is reported")))

(deftest repl-eval-writes-a-full-warning-outside-a-compile-once
  (testing "a WARN in evaluated code is written once to stderr and evaluation goes on"
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval "(progn (warn \"plain probe warning\") :after)")
      (declare (ignore value stdout))
      (ok (equal ":after" (string-downcase printed)))
      (let ((first (search "plain probe warning" stderr)))
        (ok first "the warning is in stderr")
        (ok (eql first (search "plain probe warning" stderr :from-end t))
            "and only once")))))

(deftest repl-eval-compile-counts-a-full-warning-as-sbcl-does
  ;; Muffled by repl-eval, the warning never reached the compiler, and COMPILE
  ;; said there was none: (f NIL NIL) where SBCL says (f T T).
  (multiple-value-bind (printed value stdout stderr)
      (repl-eval "(rest (multiple-value-list
                         (compile nil '(lambda () (the fixnum \"not a number\")))))")
    (declare (ignore value stdout))
    (ok (equal "(t t)" printed) (format nil "warnings-p and failure-p: ~A" printed))
    (ok (search "not a number" stderr) "the compiler wrote the warning to stderr")))

(deftest repl-eval-style-warning-in-a-compile-keeps-its-place
  ;; Written as `Warning: ...', a compiler's style warning lost the form it was
  ;; in; left to the compiler, it is reported with it, as outside repl-eval.
  (%call-with-warning-system
   "(defun style-only () (let ((unused 1)) 2))"
   (lambda (system file)
     (declare (ignore system))
     (multiple-value-bind (printed value stdout stderr)
         (repl-eval (format nil "(nth-value 1 (compile-file ~S :output-file ~S))"
                            (namestring file)
                            (namestring (make-pathname :name "style" :type "fasl"
                                                       :defaults file))))
       (declare (ignore value stdout))
       (ok (equal "t" printed) "compile-file reports the style warning")
       (ok (search "UNUSED" stderr) "the warning is in stderr")
       (ok (search "in: DEFUN STYLE-ONLY" stderr)
           (format nil "with the form it is in: ~A" stderr))))))

(deftest repl-eval-leaves-uninteresting-redefinitions-to-sbcl
  ;; SBCL muffles a redefinition from the same source (sb-ext:*muffled-warnings*),
  ;; but only a warning no handler took.  repl-eval took every one, so loading a
  ;; file twice printed `redefining ...' for each definition in it.  (Under
  ;; repl-eval every definition's source is recorded as "repl-eval" (#249), so
  ;; loading two different files would be quiet too.)
  (%call-with-warning-system
   "(defun loaded-twice () 1)"
   (lambda (system file)
     (declare (ignore system))
     (multiple-value-bind (printed value stdout stderr)
         (repl-eval (format nil "(progn (load ~S) (load ~S) :loaded)"
                            (namestring file) (namestring file)))
       (declare (ignore value stdout))
       (ok (equal ":loaded" printed) "both loads ran")
       (ok (not (search "redefining" stderr))
           (format nil "no redefinition notice: ~A" stderr))))))

(deftest repl-eval-suppresses-compiler-trace-output
  (testing "compiler trace output is discarded"
    #+sbcl
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval
         "(let ((s (find-symbol \"*COMPILER-TRACE-OUTPUT*\" \"SB-C\")))
  (when s
    (format (symbol-value s) \"TRACE-OUT\"))
  :ok)")
      (declare (ignore printed value))
      (ok (string= stdout ""))
      (ok (not (search "trace-out" (string-downcase stderr) :test #'char-equal))))))

(deftest repl-eval-sanitizes-ansi-escape-codes
  (testing "ANSI escape codes are stripped from stdout"
    (multiple-value-bind (printed value stdout stderr)
        ;; Output text with ANSI color codes (ESC[32m = green, ESC[0m = reset)
        (repl-eval "(progn (format t \"~C[32mgreen~C[0m\" (code-char 27) (code-char 27)) :ok)")
      (declare (ignore value stderr))
      (ok (string= printed ":ok"))
      ;; ANSI codes should be stripped, leaving just "green"
      (ok (string= stdout "green"))
      ;; Verify no ESC character remains
      (ok (not (find (code-char 27) stdout)))))) ; ESC

(deftest repl-eval-sanitizes-control-chars
  (testing "control characters are stripped from output"
    (multiple-value-bind (printed value stdout stderr)
        ;; Output with control characters (bell, backspace)
        (repl-eval "(progn (format t \"hello~Cworld~Ctest\" (code-char 7) (code-char 8)) :ok)")
      (declare (ignore value stderr))
      (ok (string= printed ":ok"))
      ;; Control chars should be removed
      (ok (string= stdout "helloworldtest"))
      ;; Verify no control chars remain (except allowed ones)
      (ok (not (find-if (lambda (c)
                          (and (< (char-code c) 32)
                               (not (member c '(#\Tab #\Newline #\Return)))))
                        stdout))))))

(defun %has-control-chars-p (string)
  "Check if STRING contains any disallowed control characters.
Checks for control chars (0-31 except tab/newline/CR) and DEL (127)."
  (and string
       (find-if
        (lambda (c)
          (or (and (< (char-code c) 32)
                   (not (member c '(#\Tab #\Newline #\Return))))
              (= (char-code c) 127)))
        string)))

(deftest repl-eval-no-control-chars-in-printed
  (testing "printed result never contains control characters"
    ;; Test with a value that contains control chars when printed
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval "(format nil \"result~C~Cend\" (code-char 7) (code-char 27))")
      (declare (ignore value stdout stderr))
      (ok (not (%has-control-chars-p printed))
          "printed should not contain control characters"))))

(deftest repl-eval-no-control-chars-in-stderr
  (testing "stderr never contains control characters"
    (multiple-value-bind (printed value stdout stderr)
        ;; Output ANSI codes and control chars to stderr
        (repl-eval "(progn (format *error-output* \"~C[31merror~C[0m~Cbeep\" (code-char 27) (code-char 27) (code-char 7)) :done)")
      (declare (ignore printed value stdout))
      (ok (not (%has-control-chars-p stderr))
          "stderr should not contain control characters")
      (ok (not (find (code-char 27) stderr)) ; ESC
          "stderr should not contain ESC character")
      (ok (string= stderr "errorbeep")
          "ANSI codes and control chars should be stripped from stderr"))))

(deftest repl-eval-no-control-chars-in-error-output
  (testing "error messages never contain control characters"
    (multiple-value-bind (printed value stdout stderr)
        ;; Trigger an error - the error message should be sanitized
        (repl-eval "(error \"fail~Cbeep\" (code-char 7))")
      (declare (ignore value stdout stderr))
      (ok (not (%has-control-chars-p printed))
          "error output should not contain control characters"))))

(deftest repl-eval-all-outputs-sanitized
  (testing "all output streams are sanitized comprehensively"
    (multiple-value-bind (printed value stdout stderr)
        ;; Comprehensive test: control chars in stdout, stderr, and result
        (repl-eval
         "(progn
            (format t \"out~C\" (code-char 8))
            (format *error-output* \"err~C\" (code-char 7))
            (format nil \"res~C\" (code-char 27)))")
      (declare (ignore value))
      ;; All outputs should be free of control characters
      (ok (not (%has-control-chars-p printed))
          "printed should be sanitized")
      (ok (not (%has-control-chars-p stdout))
          "stdout should be sanitized")
      (ok (not (%has-control-chars-p stderr))
          "stderr should be sanitized")
      ;; Verify content is preserved (minus control chars)
      (ok (search "out" stdout) "stdout content preserved")
      (ok (search "err" stderr) "stderr content preserved")
      (ok (search "res" printed) "printed content preserved"))))

(deftest repl-eval-strips-del-character
  (testing "DEL character (127) is stripped from all outputs"
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval "(progn (format t \"a~Cb\" (code-char 127)) (format nil \"x~Cy\" (code-char 127)))")
      (declare (ignore value))
      (ok (string= stdout "ab") "DEL stripped from stdout")
      (ok (string= printed "\"xy\"") "DEL stripped from printed")
      (ok (not (%has-control-chars-p stdout)) "no control chars in stdout")
      (ok (not (%has-control-chars-p stderr)) "no control chars in stderr"))))

(deftest generate-result-preview-list
  (testing "generates preview for list with kind, summary, elements, id"
    (let ((preview (generate-result-preview (list 1 2 3))))
      (ok (hash-table-p preview))
      (ok (string= (gethash "kind" preview) "list"))
      (ok (gethash "id" preview) "should have object id")
      (ok (gethash "elements" preview) "should have elements")
      (ok (= 3 (length (gethash "elements" preview)))))))

(deftest generate-result-preview-hash-table
  (testing "generates preview for hash-table"
    (let ((ht (make-hash-table :test 'equal)))
      (setf (gethash "key" ht) "value")
      (let ((preview (generate-result-preview ht)))
        (ok (string= (gethash "kind" preview) "hash-table"))
        (ok (gethash "id" preview))
        (ok (gethash "entries" preview))))))

(deftest generate-result-preview-max-elements
  (testing "respects max-elements and sets truncated flag"
    (let ((preview (generate-result-preview (list 1 2 3 4 5 6 7 8 9 10)
                                            :max-elements 3)))
      (ok (string= (gethash "kind" preview) "list"))
      (let ((meta (gethash "meta" preview)))
        (ok meta "should have meta")
        (ok (gethash "truncated" meta) "should be truncated"))
      (ok (<= (length (gethash "elements" preview)) 3)))))

(deftest generate-result-preview-circular-reference
  (testing "handles circular references without infinite loop"
    (let ((lst (list 1 2 3)))
      (setf (cdr (last lst)) lst)
      (let ((preview (generate-result-preview lst :max-elements 10)))
        (ok (hash-table-p preview) "should return hash-table")
        (ok (gethash "id" preview) "should have id")))))

(deftest generate-result-preview-shared-reference-not-circular
  (testing "shared nested objects are object-ref, not circular-ref, at max_depth boundary"
    (let* ((shared (list :x))
           (preview (generate-result-preview (list shared shared) :max-depth 1))
           (elements (gethash "elements" preview))
           (first (first elements))
           (second (second elements)))
      (ok (string= "object-ref" (gethash "kind" first)))
      (ok (string= "object-ref" (gethash "kind" second)))
      (ok (equal (gethash "id" first) (gethash "id" second)))
      (ok (null (gethash "ref_id" second))))))

(deftest generate-result-preview-vector
  (testing "generates preview for vector (as array)"
    (let ((preview (generate-result-preview #(a b c d e))))
      (ok (string= (gethash "kind" preview) "array"))
      (ok (gethash "id" preview))
      (ok (gethash "elements" preview))
      (ok (= 5 (length (gethash "elements" preview)))))))


(deftest repl-eval-primitive-not-inspectable
  (testing "primitive values are not inspectable"
    (multiple-value-bind (printed raw-value)
        (repl-eval "42")
      (declare (ignore printed))
      (ok (not (inspectable-p raw-value)) "number should not be inspectable"))
    (multiple-value-bind (printed raw-value)
        (repl-eval "\"hello\"")
      (declare (ignore printed))
      (ok (not (inspectable-p raw-value)) "string should not be inspectable"))
    (multiple-value-bind (printed raw-value)
        (repl-eval ":keyword")
      (declare (ignore printed))
      (ok (not (inspectable-p raw-value)) "symbol should not be inspectable"))))

(deftest repl-eval-non-primitive-inspectable
  (testing "non-primitive values are inspectable and previewable"
    (multiple-value-bind (printed raw-value)
        (repl-eval "(list 1 2 3)")
      (declare (ignore printed))
      (ok (inspectable-p raw-value) "list should be inspectable")
      (let ((preview (generate-result-preview raw-value)))
        (ok (string= (gethash "kind" preview) "list"))
        (ok (gethash "id" preview))))))

;;; Tests for locals-preview-frames feature

(defun %test-error-with-locals ()
  "Test function with debug optimization for local capture."
  (declare (optimize (debug 3)))
  (let ((my-hash (make-hash-table)))
    (setf (gethash :key my-hash) (list 1 2 3))
    (error "test error")))

(defun %test-error-without-debug ()
  "Test function without debug optimization (locals may be unavailable)."
  (declare (optimize (speed 3) (debug 0) (safety 1)))
  (let ((my-list (list 1 2 3))
        (my-hash (make-hash-table)))
    (setf (gethash :key my-hash) my-list)
    (error "test error without debug 3")))

(defun %test-assert-with-locals ()
  "Test function whose error SBCL's ASSERT-ERROR signals: an SBCL frame then
lies above this one, the first frame of the backtrace."
  (declare (optimize (debug 3)))
  (let ((my-hash (make-hash-table)))
    (setf (gethash :key my-hash) (list 1 2 3))
    (assert (zerop (hash-table-count my-hash)))))

(deftest repl-eval-locals-preview-without-debug3-safe
  (testing "locals preview does not fail when debug 3 is not enabled"
    (multiple-value-bind (printed raw stdout stderr error-context)
        (repl-eval "(cl-mcp/tests/repl-test::%test-error-without-debug)"
                   :locals-preview-frames 10
                   :locals-preview-max-depth 2
                   :locals-preview-max-elements 5)
      (declare (ignore printed raw stdout stderr))
      (ok error-context "should still return structured error context")
      (ok (listp (getf error-context :frames)) "frames should still be a list")
      (ok (every #'listp
                 (mapcar (lambda (f)
                           (getf f :locals))
                         (getf error-context :frames)))
          "locals should remain list-typed even when debug info is limited"))))

(deftest repl-eval-locals-preview-disabled-by-default
  (testing "locals preview is disabled by default (locals-preview-frames=0)"
    (multiple-value-bind (printed raw stdout stderr error-context)
        (repl-eval "(cl-mcp/tests/repl-test::%test-error-with-locals)")
      (declare (ignore printed raw stdout stderr))
      (ok error-context "should have error context")
      ;; Find frame with our test function
      (let ((frame (find-if (lambda (f)
                              (search "TEST-ERROR-WITH-LOCALS" (getf f :function)))
                            (getf error-context :frames))))
        (ok frame "should find test function frame")
        (when frame
          (let ((locals (getf frame :locals)))
            ;; Should have object-id but NOT preview (default behavior)
            (when locals
              (let ((local (first locals)))
                (ok (getf local :object-id) "should have object-id")
                (ok (null (getf local :preview)) "should NOT have preview by default")))))))))

(deftest repl-eval-locals-preview-enabled
  (testing "locals preview is generated when locals-preview-frames > 0"
    (multiple-value-bind (printed raw stdout stderr error-context)
        (repl-eval "(cl-mcp/tests/repl-test::%test-error-with-locals)"
                   :locals-preview-frames 10)
      (declare (ignore printed raw stdout stderr))
      (ok error-context "should have error context")
      (let ((frame (find-if (lambda (f)
                              (search "TEST-ERROR-WITH-LOCALS" (getf f :function)))
                            (getf error-context :frames))))
        (ok frame "should find test function frame")
        (when frame
          (let ((locals (getf frame :locals)))
            (when locals
              (let ((local (first locals)))
                (ok (getf local :object-id) "should have object-id")
                (ok (getf local :preview) "should have preview")
                (when (getf local :preview)
                  (let ((preview (getf local :preview)))
                    (ok (string= (gethash "kind" preview) "hash-table")
                        "preview should show hash-table kind")
                    (ok (gethash "id" preview) "preview should have id")))))))))))

(deftest repl-eval-locals-preview-only-top-frames
  (testing "only top N frames get preview when counting all frames"
    (multiple-value-bind (printed raw stdout stderr error-context)
        ;; One preview, counted over every frame: SBCL's ASSERT-ERROR, above
        ;; the test function, takes it.
        (repl-eval "(cl-mcp/tests/repl-test::%test-assert-with-locals)"
                   :locals-preview-frames 1
                   :locals-preview-skip-internal nil)
      (declare (ignore printed raw stdout stderr))
      (ok error-context "should have error context")
      (let ((frame (find-if (lambda (f)
                              (search "TEST-ASSERT-WITH-LOCALS"
                                      (getf f :function)))
                            (getf error-context :frames))))
        (ok frame "should find test function frame")
        (ok (getf (first (getf error-context :frames)) :implementation)
            "an SBCL frame lies above it")
        (ok (and frame (> (getf frame :index) 0))
            "so the test function is not the first frame")
        (let ((locals (getf frame :locals)))
          (ok locals "the test function compiled with DEBUG 3 should have a visible local")
          (let ((local (first locals)))
            (ok (getf local :object-id) "should have object-id")
            (ok (null (getf local :preview))
                "frame beyond locals-preview-frames should NOT have preview")))))))

(deftest repl-eval-locals-preview-skip-internal-basic
  (testing "skip-internal (default) gives user frames preview"
    ;; With skip-internal=true (default), preview-frames=2 counts USER frames,
    ;; so our test function should be included even though its raw index is 5+
    (multiple-value-bind (printed raw stdout stderr error-context)
        (repl-eval "(cl-mcp/tests/repl-test::%test-error-with-locals)"
                   :locals-preview-frames 2)  ; skip-internal defaults to t
      (declare (ignore printed raw stdout stderr))
      (ok error-context "should have error context")
      (let ((frame (find-if
                    (lambda (f)
                      (search "TEST-ERROR-WITH-LOCALS" (getf f :function)))
                    (getf error-context :frames))))
        (ok frame "should find test function frame")
        ;; With skip-internal=true (default), user frame should get preview
        (let ((locals (getf frame :locals)))
          (ok locals "the test function compiled with DEBUG 3 should have a visible local")
          (let ((local (first locals)))
            (ok (getf local :object-id) "should have object-id")
            (ok (getf local :preview)
                "user frame should get preview with skip-internal=true")))))))

(deftest repl-eval-locals-preview-skip-internal-comparison
  (testing "skip-internal=true vs false should differ for same preview-frames"
    ;; One preview each.  Counting every frame, SBCL's ASSERT-ERROR above the
    ;; test function takes it; skipping SBCL's frames, the test function does.
    (multiple-value-bind (printed-1 raw-1 stdout-1 stderr-1 ctx-1)
        (repl-eval "(cl-mcp/tests/repl-test::%test-assert-with-locals)"
                   :locals-preview-frames 1
                   :locals-preview-skip-internal nil)
      (declare (ignore printed-1 raw-1 stdout-1 stderr-1))
      (multiple-value-bind (printed-2 raw-2 stdout-2 stderr-2 ctx-2)
          (repl-eval "(cl-mcp/tests/repl-test::%test-assert-with-locals)"
                     :locals-preview-frames 1
                     :locals-preview-skip-internal t)
        (declare (ignore printed-2 raw-2 stdout-2 stderr-2))
        (let ((frame-1 (find-if
                        (lambda (f)
                          (search "TEST-ASSERT-WITH-LOCALS" (getf f :function)))
                        (getf ctx-1 :frames)))
              (frame-2 (find-if
                        (lambda (f)
                          (search "TEST-ASSERT-WITH-LOCALS" (getf f :function)))
                        (getf ctx-2 :frames))))
          (ok frame-1 "should find test function in ctx-1")
          (ok frame-2 "should find test function in ctx-2")
          (ok (> (getf frame-1 :index) 0)
              "an SBCL frame lies above the test function")
          (let ((locals-1 (getf frame-1 :locals))
                (locals-2 (getf frame-2 :locals)))
            (ok locals-1 "frame-1 should have locals")
            (ok locals-2 "frame-2 should have locals")
            (ok (null (getf (first locals-1) :preview))
                "without skip-internal, user frame should NOT have preview")
            (ok (getf (first locals-2) :preview)
                "with skip-internal, user frame SHOULD have preview")))))))

(deftest repl-eval-printer-variable-isolation
  (testing "user (setf *print-base* 16) does not affect result printing"
    ;; C-1 fix: %eval-forms rebinds *print-base* to 10, so user's setf
    ;; only modifies the local binding. After %eval-forms returns,
    ;; prin1-to-string sees the outer (default) binding.
    (multiple-value-bind (printed value)
        (repl-eval "(progn (setf *print-base* 16) 255)")
      (ok (= value 255))
      (ok (string= printed "255")
          "result should be decimal 255, not hex FF")))
  (testing "user (setf *print-radix*) does not leak to result printing"
    (multiple-value-bind (printed value)
        (repl-eval "(progn (setf *print-radix* t) 42)")
      (ok (= value 42))
      (ok (string= printed "42")
          "result should be plain 42, not #10r42")))
  (testing "printer variable changes do not leak across calls"
    (repl-eval "(setf *print-base* 16)")
    (multiple-value-bind (printed value)
        (repl-eval "10")
      (ok (= value 10))
      (ok (string= printed "10")
          "second call should print 10 in decimal, not A in hex"))))

(deftest repl-eval-print-circle-prevents-hang
  (testing "circular structure prints with circle notation instead of hanging"
    ;; M-3 fix: *print-circle* bound to T in result printing context.
    (multiple-value-bind (printed value)
        (repl-eval "(let ((x (list 1))) (setf (cdr x) x) x)"
                   :timeout-seconds 5.0d0)
      (declare (ignore value))
      ;; Should NOT timeout - circular printing should work
      (ok (not (search "timed out" printed))
          "should not timeout on circular structure")
      ;; Should contain circular reference notation
      (ok (or (search "#1=" printed) (search "#" printed))
          "should contain circular reference notation"))))

(deftest repl-eval-truncate-sanitizes-correctly
  (testing "truncated output is also sanitized for control characters"
    ;; M-5 fix: truncate first, then sanitize (not the other way around).
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval
         "(make-string 100 :initial-element (code-char 7))"
         :max-output-length 20)
      (declare (ignore value stdout stderr))
      (ok (search "...(truncated)" printed)
          "should be truncated")
      (ok (not (%has-control-chars-p printed))
          "truncated output should be sanitized"))))

(deftest repl-eval-prints-relative-to-eval-package
  (testing "result symbols print relative to the eval package, not the caller's"
    (multiple-value-bind (printed value)
        (repl-eval "'cl-mcp-print-package-probe" :package "CL-USER")
      (declare (ignore value))
      (ok (string= printed "cl-mcp-print-package-probe")
          "a symbol interned in the eval package prints unqualified and downcased"))))

(deftest repl-eval-prints-downcased
  (testing "symbols print in lower case so results can be pasted back into source"
    (multiple-value-bind (printed value)
        (repl-eval "(list :alpha :beta)")
      (declare (ignore value))
      (ok (string= printed "(:alpha :beta)")))))

(deftest repl-eval-pretty-prints-wide-results
  (testing "results wider than the right margin are broken across lines"
    (multiple-value-bind (printed value)
        (repl-eval "(list (make-list 12 :initial-element :aaaaaaaaaa)
                          (make-list 12 :initial-element :bbbbbbbbbb))")
      (declare (ignore value))
      (ok (find #\Newline printed)
          "output wider than *print-right-margin* should contain a newline"))))

(deftest repl-eval-short-results-stay-on-one-line
  (testing "short results are not broken across lines by the pretty printer"
    (multiple-value-bind (printed value)
        (repl-eval "(list 1 2 3)")
      (declare (ignore value))
      (ok (string= printed "(1 2 3)")))))

(deftest repl-eval-print-pretty-isolated-from-user-code
  (testing "user (setf *print-pretty*) inside repl-eval does not change the global value"
    (let ((before *print-pretty*))
      (repl-eval "(setf *print-pretty* nil)")
      (ok (eq *print-pretty* before)
          "global *print-pretty* must be unchanged after evaluation"))))

(deftest repl-eval-unbalanced-parens-clean-error
  (testing "unbalanced parentheses return a short hint without a backtrace"
    (let ((result (repl-eval "(defun foo (x")))
      ;; Should mention unbalanced parentheses, not a raw SBCL backtrace
      (ok (search "unbalanced parentheses" result)
          "message should mention unbalanced parentheses")
      ;; Should NOT contain backtrace noise
      (ok (not (search "SB-INT" result))
          "no SBCL internal frames in output")
      (ok (not (search "Backtrace" result))
          "no backtrace header in output")))
  (testing "deeply nested unbalanced form also gives clean error"
    (let ((result (repl-eval "(let ((x 1)) (when x (list 1 2 3)")))
      (ok (search "unbalanced parentheses" result))))
  (testing "runtime EOF from user code is NOT rewritten as unbalanced-paren hint"
    ;; (read) on an empty stream is a legitimate runtime error, not a
    ;; parse mistake.  It must produce a real error with backtrace context.
    (let ((result (repl-eval "(with-input-from-string (s \"\") (read s))")))
      (ok (not (search "unbalanced parentheses" result))
          "runtime EOF should not claim unbalanced parentheses"))))

(defun %make-scratch-package (name)
  "Create a scratch package named NAME, replacing any leftover from a prior run."
  (let ((existing (find-package name)))
    (when existing
      (delete-package existing)))
  (make-package name :use '(:cl)))

(defun %delete-scratch-package (name)
  "Delete the scratch package named NAME when it still exists."
  (let ((pkg (find-package name)))
    (when pkg
      (delete-package pkg))))

(deftest repl-eval-survives-deleting-its-own-package
  (testing "code that deletes its own eval package returns normally"
    ;; The result-printing block binds *PACKAGE* to the resolved eval package
    ;; but sits OUTSIDE %do-repl-eval's HANDLER-BIND.  Once user code deletes
    ;; that package, PRIN1-TO-STRING signals "*PACKAGE* can't be a deleted
    ;; package" with no handler in scope, so the condition escapes repl-eval.
    (let ((name "CL-MCP-TEST-DELETED-PKG-A"))
      (%make-scratch-package name)
      (unwind-protect
           (multiple-value-bind (printed value stdout stderr error-context)
               (handler-case
                   (repl-eval "(delete-package :cl-mcp-test-deleted-pkg-a)"
                              :package name)
                 (serious-condition (e)
                   (values (format nil "PROPAGATED: ~A" e) nil "" "" nil)))
             (declare (ignore stdout stderr))
             (ok (not (search "PROPAGATED" printed))
                 "no condition may escape repl-eval")
             (ok (string-equal printed "t")
                 "delete-package returned T and it printed")
             (ok (eq value t)
                 "raw value is the T returned by delete-package")
             (ok (null error-context)
                 "a successful delete-package is not an error"))
        (%delete-scratch-package name)))))

(deftest repl-eval-survives-deleting-its-own-package-with-timeout
  (testing "the same deletion under a timeout does not take the worker down"
    ;; With TIMEOUT-SECONDS the thunk runs in a bare bordeaux-threads thread.
    ;; An unhandled condition there reaches the debugger hook, and a worker
    ;; process runs under SB-EXT:DISABLE-DEBUGGER, where that means
    ;; (exit :abort t) -- the whole process, and the session state with it.
    (let ((name "CL-MCP-TEST-DELETED-PKG-B"))
      (%make-scratch-package name)
      (unwind-protect
           (multiple-value-bind (printed value stdout stderr error-context)
               (handler-case
                   (repl-eval "(delete-package :cl-mcp-test-deleted-pkg-b)"
                              :package name
                              :timeout-seconds 5.0d0)
                 (serious-condition (e)
                   (values (format nil "PROPAGATED: ~A" e) nil "" "" nil)))
             (declare (ignore stdout stderr))
             (ok (not (search "PROPAGATED" printed))
                 "no condition may escape repl-eval")
             (ok (not (search "timed out" printed))
                 "an instant form must not be reported as a timeout")
             (ok (string-equal printed "t")
                 "delete-package returned T and it printed")
             (ok (eq value t)
                 "raw value is the T returned by delete-package")
             (ok (null error-context)
                 "a successful delete-package is not an error"))
        (%delete-scratch-package name)))))

(deftest repl-eval-with-timeout-contains-escaping-conditions
  (testing "a serious-condition escaping the thunk becomes an error result"
    ;; Defense in depth for the whole family: nothing raised inside the timeout
    ;; thread -- evaluation or printing -- may reach the debugger hook, so
    ;; %repl-eval-with-timeout degrades it to a normal five-value result.
    (let ((result (handler-case
                      (multiple-value-list
                       (cl-mcp/src/repl-core::%repl-eval-with-timeout
                        (lambda () (error "layer-two-probe-boom"))
                        5.0d0))
                    (serious-condition (e)
                      (list (format nil "PROPAGATED: ~A" e))))))
      (ok (= (length result) 5)
          "an escaped condition still yields the five-value repl-eval result")
      (ok (not (search "PROPAGATED" (first result)))
          "the condition must not reach the caller as a signal")
      (ok (search "Evaluation error" (first result))
          "the printed value is labelled as an evaluation error")
      (ok (search "layer-two-probe-boom" (first result))
          "the condition report reaches the caller as text")
      (ok (search "layer-two-probe-boom" (or (getf (fifth result) :message) ""))
          "error-context carries the same message"))))

(deftest repl-eval-keeps-the-interactive-streams-bidirectional
  ;; The three interactive streams are redirected away from the worker's dead
  ;; stdout pipe, but ANSI requires them to be bidirectional.  Bound to an
  ;; output-only stream, any read reached from evaluated code -- a stray
  ;; Y-OR-N-P, a restart prompt -- fails with "not an input stream" rather
  ;; than seeing the empty input a non-interactive process should present.
  (testing "*query-io* and its siblings accept input operations"
    (multiple-value-bind (printed value)
        (repl-eval "(list (input-stream-p *query-io*)
                          (input-stream-p *terminal-io*)
                          (input-stream-p *debug-io*))")
      (declare (ignore printed))
      (ok (equal '(t t t) value)
          "all three are readable as well as writable")))
  (testing "reading from them yields EOF rather than an error"
    (multiple-value-bind (printed value)
        (repl-eval "(read-char *query-io* nil :eof)")
      (declare (ignore printed))
      (ok (eq :eof value))))
  (testing "and they still carry output into the captured stdout"
    (multiple-value-bind (printed value stdout)
        (repl-eval "(write-string \"via-query-io\" *query-io*)")
      (declare (ignore printed value))
      (ok (search "via-query-io" (or stdout ""))))))

(deftest repl-eval-does-not-retain-output-it-will-not-report
  ;; max_output_length governs what is reported; it has to govern what is held
  ;; too.  Captured into a STRING-OUTPUT-STREAM and truncated afterwards, a
  ;; form printing 40 million characters cost 313 MB of heap to report 50 KB,
  ;; and under a 256 MB dynamic space it died with HEAP-EXHAUSTED-ERROR in a
  ;; quarter of a second -- so the evaluation deadline was no protection.
  ;; repl-eval runs whatever the client sends, which makes this one request
  ;; rather than a suite someone had to write first.
  (testing "a form printing far past the limit is capped, and says how far"
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval "(dotimes (i 100000) (write-string \"0123456789\"))"
                   :max-output-length 1000)
      (declare (ignore printed value stderr))
      ;; Room for the note and nothing more.  A looser bound lets a stream
      ;; that quietly keeps extra characters past the limit pass.
      (ok (<= (length stdout) 1040)
          (format nil "reported ~D chars for a limit of 1000" (length stdout)))
      (let ((marker (search "(truncated, " stdout)))
        (ok marker "the note is present")
        ;; The true total, not the retained length: that number is the only
        ;; signal the caller gets about how much was lost.  Exact rather than
        ;; a lower bound -- the form writes exactly a million characters, and
        ;; >= would accept an overstated count as readily as the right one.
        (let ((total (and marker (parse-integer stdout :start (+ marker 12)
                                                       :junk-allowed t))))
          (ok (eql 1000000 total)
              (format nil "the note reports the real total (~A)" total))))))
  (testing "and holds a fraction of what retaining it would cost"
    ;; The assertion above passes on a stream that keeps everything and
    ;; truncates at the end -- it is a guard on reporting shape.  This one is
    ;; the memory property, calibrated against the stream this replaced rather
    ;; than a fixed byte count.
    (flet ((consed (thunk)
             (sb-ext:gc :full t)
             ;; The counter covers the whole process. Drain the work this GC
             ;; queued for earlier suites before measuring either stream.
             (sb-kernel:run-pending-finalizers)
             (let ((before (sb-ext:get-bytes-consed)))
               (funcall thunk)
               (- (sb-ext:get-bytes-consed) before))))
      (let ((bounding (consed
                       (lambda ()
                         (repl-eval "(dotimes (i 100000) (write-string \"0123456789\"))"
                                    :max-output-length 1000))))
            (retaining (consed
                        (lambda ()
                          (let ((s (make-string-output-stream)))
                            (dotimes (i 100000) (write-string "0123456789" s))
                            (get-output-stream-string s))))))
        ;; A clear margin rather than a bare <: the bounded run still conses
        ;; for reading and evaluating the form, so the assertion has to say
        ;; "a fraction of", not merely "less than".
        (ok (< bounding (floor retaining 4))
            (format nil "~D bytes to bound 1 000 000 characters, against ~D to retain them"
                    bounding retaining))))))

(deftest repl-eval-captures-what-the-read-phase-writes
  ;; With the warning handler gone, a #. form's warning -- and its output --
  ;; went to the worker's own streams: the read ran outside the capture.
  (multiple-value-bind (printed raw stdout stderr)
      (repl-eval "#.(progn (warn \"read-time probe\") (princ \"read-out\") 42)" :safe-read nil)
    (declare (ignore raw))
    (ok (equal "42" printed))
    (ok (search "read-time probe" stderr) (format nil "stderr: ~S" stderr))
    (ok (search "read-out" stdout) (format nil "stdout: ~S" stdout))))

(deftest repl-eval-capture-limit-edges
  (testing "a zero limit suppresses the output rather than falling back"
    ;; max_output_length is declared (integer 0), and zero asks for the output
    ;; to be suppressed.  Treating it as "no limit given" hands back up to the
    ;; 50 000 character default instead -- the opposite of what was asked.
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval "(write-string \"secret\")" :max-output-length 0)
      (declare (ignore printed value stderr))
      (ok (null (search "secret" stdout))
          (format nil "nothing of the output survives: ~S" stdout))
      (ok (search "truncated" stdout)
          "and the caller is told output was suppressed")))
  (testing "an escape sequence cut by the limit cannot eat the note"
    ;; Capture that stops mid-sequence leaves an introducer whose terminator
    ;; was dropped.  Sanitizing the composed string then consumes everything
    ;; after it -- including the note -- and the caller gets shortened output
    ;; with nothing saying so.  Sanitizing has to run on the retained text
    ;; alone, before the note is attached.
    (multiple-value-bind (printed value stdout stderr)
        (repl-eval "(progn (write-string \"abc\")
                           (write-char (code-char 27))
                           (write-string \"]\")
                           (dotimes (i 100) (write-string \"xxxxxxxxxx\")))"
                   :max-output-length 5)
      (declare (ignore printed value stderr))
      (let ((marker (search "(truncated, " stdout)))
        (ok marker
            (format nil "the note survives sanitizing: ~S" stdout))
        ;; EQL against the parse, not =: when the note is gone MARKER is NIL
        ;; and = would fail with a type error rather than for the reason the
        ;; assertion names.
        (ok (eql 1005 (and marker (parse-integer stdout :start (+ marker 12)
                                                        :junk-allowed t)))
            "and still reports the true total")
        (ok (notany (lambda (c) (< (char-code c) 32))
                    (remove #\Newline stdout))
            "while the escape itself is still stripped")))))
