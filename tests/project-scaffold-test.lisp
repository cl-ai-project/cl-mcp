;;;; tests/project-scaffold-test.lisp

(defpackage #:cl-mcp/tests/project-scaffold-test
  (:use #:cl #:rove)
  (:import-from #:cl-mcp/src/project-scaffold-core
                #:escape-lisp-string
                #:*scaffold-marker-file*)
  (:import-from #:cl-mcp/src/project-scaffold
                #:%scaffold-owned-p
                #:%abort-scaffold-generation)
  (:import-from #:cl-mcp/src/project-scaffold-ownership
                #:*scaffold-signing-key*)
  (:import-from #:cl-mcp/src/fs
                #:*fs-read-max-bytes*
                #:fs-project-directory-names)
  (:import-from #:cl-mcp/src/project-root)
  (:import-from #:cl-mcp/src/validate)
  (:import-from #:cl-mcp/src/tools/registry #:*enabled-tool-groups* #:get-tool-handler)
  (:import-from #:cl-mcp/src/test-runner
                #:detect-test-framework)
  (:import-from #:cl-mcp/src/tools/response-builders
                #:build-run-tests-response))

(in-package #:cl-mcp/tests/project-scaffold-test)

(deftest project-scaffold-exports
  (testing "public core symbols are fbound"
    (ok (fboundp 'cl-mcp/src/project-scaffold-core:validate-project-name))
    (ok (fboundp 'cl-mcp/src/project-scaffold-core:validate-destination))
    (ok (fboundp 'cl-mcp/src/project-scaffold-core:validate-text-field))
    (ok (fboundp 'cl-mcp/src/project-scaffold-core:render-template))
    (ok (fboundp 'cl-mcp/src/project-scaffold-core:plan-scaffold))
    (ok (fboundp 'cl-mcp/src/project-scaffold:write-scaffold)))
  (testing "invalid-argument-error is a subclass of error"
    (ok (subtypep 'cl-mcp/src/project-scaffold-core:invalid-argument-error 'error))))

(deftest validate-project-name-valid
  (testing "accepts valid names"
    (ok (cl-mcp/src/project-scaffold-core:validate-project-name "foo-lib"))
    (ok (cl-mcp/src/project-scaffold-core:validate-project-name "a"))
    (ok (cl-mcp/src/project-scaffold-core:validate-project-name "foo-123"))))

(deftest validate-project-name-rejects
  (testing "rejects empty string"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-project-name "")
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects uppercase"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-project-name "FooLib")
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects leading digit"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-project-name "1foo")
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects underscore"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-project-name "foo_lib")
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects slash"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-project-name "foo/lib")
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects overlong name"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-project-name
                  (make-string 65 :initial-element #\a))
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects non-string"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-project-name :foo)
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error))))

(deftest validate-destination
  (testing "accepts a plain relative directory"
    (ok (cl-mcp/src/project-scaffold-core:validate-destination "scaffolds")))
  (testing "accepts a nested relative directory"
    (ok (cl-mcp/src/project-scaffold-core:validate-destination "work/samples")))
  (testing "rejects absolute path"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-destination "/tmp/foo")
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects parent traversal"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-destination "../outside")
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects embedded parent traversal"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-destination "scaffolds/../..")
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects empty"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-destination "")
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error))))

(deftest validate-text-field
  (testing "accepts normal text"
    (ok (cl-mcp/src/project-scaffold-core:validate-text-field "author" "Ada Lovelace")))
  (testing "accepts empty string"
    (ok (cl-mcp/src/project-scaffold-core:validate-text-field "description" "")))
  (testing "rejects newline"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-text-field
                  "author" (format nil "Ada~%Lovelace"))
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects CR"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-text-field
                  "description" (format nil "foo~Abar" #\Return))
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects double quote"
    ;; A quote closes the Lisp string literal these fields are pasted into
    ;; inside the generated .asd, turning the rest of the value into code.
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-text-field
                  "description" "A \"cool\" parser")
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects backslash"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-text-field
                  "author" "C:\\Ada")
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects non-string"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-text-field "license" 42)
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error))))

(deftest render-template
  (testing "substitutes a single placeholder"
    (ok (equal "hello foo"
               (cl-mcp/src/project-scaffold-core:render-template
                "hello {{name}}" '(("name" . "foo"))))))
  (testing "substitutes multiple placeholders"
    (ok (equal "foo by Ada (MIT)"
               (cl-mcp/src/project-scaffold-core:render-template
                "{{name}} by {{author}} ({{license}})"
                '(("name" . "foo") ("author" . "Ada") ("license" . "MIT"))))))
  (testing "leaves unknown placeholder unchanged"
    (ok (equal "hello {{unknown}}"
               (cl-mcp/src/project-scaffold-core:render-template
                "hello {{unknown}}" '(("name" . "foo"))))))
  (testing "handles repeated placeholder"
    (ok (equal "foo-foo"
               (cl-mcp/src/project-scaffold-core:render-template
                "{{name}}-{{name}}" '(("name" . "foo"))))))
  (testing "passes through regex-sensitive characters in values"
    (ok (equal "value: a.b*c"
               (cl-mcp/src/project-scaffold-core:render-template
                "value: {{v}}" '(("v" . "a.b*c"))))))
  (testing "leaves format directive ~A unchanged in value"
    (ok (equal "value: ~A done"
               (cl-mcp/src/project-scaffold-core:render-template
                "value: {{v}} done" '(("v" . "~A"))))))
  (testing "handles backslash in value"
    (ok (equal "value: a\\b"
               (cl-mcp/src/project-scaffold-core:render-template
                "value: {{v}}" '(("v" . "a\\b"))))))
  (testing "handles dollar sign in value"
    (ok (equal "value: $1.00"
               (cl-mcp/src/project-scaffold-core:render-template
                "value: {{v}}" '(("v" . "$1.00")))))))

(deftest compute-parent-prompts-path
  (testing "scaffolds destination"
    (ok (equal "../../prompts"
               (cl-mcp/src/project-scaffold-core:compute-parent-prompts-path
                "scaffolds"))))
  (testing "two-segment destination"
    (ok (equal "../../../prompts"
               (cl-mcp/src/project-scaffold-core:compute-parent-prompts-path
                "work/samples"))))
  (testing "three-segment destination"
    (ok (equal "../../../../prompts"
               (cl-mcp/src/project-scaffold-core:compute-parent-prompts-path
                "a/b/c")))))

(deftest plan-scaffold
  (let ((plan (cl-mcp/src/project-scaffold-core:plan-scaffold
               :name "foo-lib"
               :description "A demo library"
               :author "Ada Lovelace"
               :license "MIT"
               :destination "scaffolds")))
    (testing "returns seven entries"
      (ok (= 7 (length plan))))
    (testing "each entry is (relative-path . content) of strings"
      (ok (every (lambda (entry)
                   (and (consp entry)
                        (stringp (car entry))
                        (stringp (cdr entry))))
                 plan)))
    (testing "asd file is keyed by <name>.asd and has substitutions"
      (let ((asd (cdr (assoc "foo-lib.asd" plan :test #'string=))))
        (ok asd)
        (ok (search "foo-lib" asd))
        (ok (search "Ada Lovelace" asd))
        (ok (search "A demo library" asd))
        (ok (search "MIT" asd))))
    (testing "CLAUDE.md has resolved parent-prompts path"
      (let ((md (cdr (assoc "CLAUDE.md" plan :test #'string=))))
        (ok md)
        (ok (search "../../prompts/repl-driven-development.md" md))))
    (testing "main.lisp uses the project-qualified package name"
      (let ((src (cdr (assoc "src/main.lisp" plan :test #'string=))))
        (ok src)
        (ok (search "#:foo-lib/src/main" src))))
    (testing "main-test.lisp has a scaffold-smoke deftest and no greet reference"
      (let ((test (cdr (assoc "tests/main-test.lisp" plan :test #'string=))))
        (ok test)
        (ok (search "scaffold-smoke" test))
        (ok (search ":foo-lib/src/main" test))
        (ok (null (search "greet" test)))))
    (testing "main.lisp scaffold has no :export clause"
      (let ((src (cdr (assoc "src/main.lisp" plan :test #'string=))))
        (ok src)
        (ok (null (search ":export" src)))
        (ok (null (search "defun greet" src)))))
    (testing "no unresolved placeholders remain"
      (dolist (entry plan)
        (ok (null (search "{{" (cdr entry))))))))

(deftest plan-scaffold-deeper-destination
  (let ((plan (cl-mcp/src/project-scaffold-core:plan-scaffold
               :name "demo"
               :description "d"
               :author "a"
               :license "MIT"
               :destination "work/samples")))
    (testing "parent-prompts resolves with extra ../"
      (let ((md (cdr (assoc "CLAUDE.md" plan :test #'string=))))
        (ok (search "../../../prompts/repl-driven-development.md" md))))))

(deftest validate-framework
  (testing "NIL selects the default framework"
    (ok (eq :rove (cl-mcp/src/project-scaffold-core:validate-framework nil))))
  (testing "accepts the supported framework names"
    (ok (eq :rove (cl-mcp/src/project-scaffold-core:validate-framework "rove")))
    (ok (eq :fiveam (cl-mcp/src/project-scaffold-core:validate-framework "fiveam"))))
  (testing "accepts a keyword designator"
    (ok (eq :fiveam (cl-mcp/src/project-scaffold-core:validate-framework :fiveam))))
  (testing "is case-insensitive, so FiveAM's own spelling works"
    (ok (eq :fiveam (cl-mcp/src/project-scaffold-core:validate-framework "FiveAM"))))
  (testing "rejects a framework with no template"
    ;; run-tests can execute Prove suites, but project-scaffold has no Prove
    ;; template, so accepting the name would generate a Rove project under a
    ;; Prove label.
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-framework "prove")
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects an empty string"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-framework "")
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
  (testing "rejects a non-string, non-symbol"
    (ok (signals (cl-mcp/src/project-scaffold-core:validate-framework 42)
                 'cl-mcp/src/project-scaffold-core:invalid-argument-error))))

(deftest plan-scaffold-defaults-to-rove
  ;; The framework argument is optional, and every caller that predates it
  ;; must keep getting the Rove project it used to get.
  (let* ((plan (cl-mcp/src/project-scaffold-core:plan-scaffold
                :name "rove-default"
                :description "d" :author "a" :license "MIT"
                :destination "scaffolds"))
         (asd (cdr (assoc "rove-default.asd" plan :test #'string=)))
         (test (cdr (assoc "tests/main-test.lisp" plan :test #'string=))))
    (testing "the test system depends on rove, not fiveam"
      (ok (search "\"rove\"" asd))
      (ok (null (search "fiveam" asd))))
    (testing "the smoke test is written against Rove"
      (ok (search "#:rove" test))
      (ok (search "(deftest scaffold-smoke" test)))))

(deftest scaffold-rove-explains-direct-registration
  (let* ((plan (cl-mcp/src/project-scaffold-core:plan-scaffold
                :name "two-suite" :description "d" :author "a" :license "MIT"
                :destination "scaffolds"))
         (guide (cdr (assoc "CLAUDE.md" plan :test #'equal))))
    (dolist (text '("tests/other-test.lisp" "#:two-suite/tests/other-test"
                    "(deftest deliberate-red" "(ok (= 2 3))"
                    ":depends-on" "\"two-suite/tests/main-test\"" "\"two-suite/tests/other-test\""
                    "unreached_tests" "run-tests" "{\"system\": \"two-suite/tests\"}"
                    "(asdf:test-system :two-suite)" "1 pass" "1 failure" "twice"))
      (ok (search text guide) text))))

(deftest plan-scaffold-fiveam
  (let* ((plan (cl-mcp/src/project-scaffold-core:plan-scaffold
                :name "fa-demo"
                :description "A FiveAM demo"
                :author "Ada Lovelace"
                :license "MIT"
                :destination "scaffolds"
                :framework :fiveam))
         (asd (cdr (assoc "fa-demo.asd" plan :test #'string=)))
         (test (cdr (assoc "tests/main-test.lisp" plan :test #'string=)))
         (claude (cdr (assoc "CLAUDE.md" plan :test #'string=)))
         (readme (cdr (assoc "README.md" plan :test #'string=)))
         (agents (cdr (assoc "AGENTS.md" plan :test #'string=))))
    (testing "the manifest still holds the same seven files"
      (ok (= 7 (length plan)))
      (ok (assoc "src/main.lisp" plan :test #'string=)))
    (testing "the test system depends on fiveam and never on rove"
      (ok (search "\"fiveam\"" asd))
      (ok (null (search "rove" asd))))
    (testing "test-op runs the project's own suite rather than every suite"
      ;; FiveAM's suite registry is global, so a blanket run would execute
      ;; other systems' suites too.
      (ok (search ":fiveam :run!" asd))
      (ok (search ":fa-demo" asd)))
    (testing "the smoke test is written against FiveAM"
      (ok (search "#:fiveam" test))
      (ok (search "(def-suite :fa-demo" test))
      (ok (search "(in-suite :fa-demo)" test))
      (ok (search "scaffold-smoke" test))
      (ok (search ":fa-demo/src/main" test))
      (ok (null (search "deftest" test)))
      (ok (null (search "rove" test))))
    (testing "the generated docs name FiveAM, not Rove"
      (ok (search "FiveAM" claude))
      (ok (null (search "Rove" claude)))
      (ok (search "FiveAM" readme))
      (ok (null (search "Rove" readme)))
      (ok (null (search "Rove" agents))))
    (testing "src/main.lisp is framework-independent and unchanged"
      (ok (equal (cdr (assoc "src/main.lisp" plan :test #'string=))
                 (cdr (assoc "src/main.lisp"
                             (cl-mcp/src/project-scaffold-core:plan-scaffold
                              :name "fa-demo" :description "A FiveAM demo"
                              :author "Ada Lovelace" :license "MIT"
                              :destination "scaffolds")
                             :test #'string=)))))
    (testing "no unresolved placeholders remain"
      (dolist (entry plan)
        (ok (null (search "{{" (cdr entry))))))))

(defmacro with-temp-project-root ((root-var) &body body)
  "Run BODY with ROOT-VAR and *PROJECT-ROOT* bound to a private temporary directory."
  `(let ((,root-var
           (uiop:parse-native-namestring
            (sb-posix:mkdtemp
             (uiop:native-namestring
              (merge-pathnames "cl-mcp-scaffold-test-XXXXXX" (uiop:temporary-directory))))
            :ensure-directory t)))
     (declare (ignorable ,root-var))
     (unwind-protect
          (let ((cl-mcp/src/project-root:*project-root* ,root-var))
            ,@body)
       (uiop:delete-directory-tree ,root-var :validate t))))

(deftest scaffold-project-roots-survive-identical-random-states
  ;; Two fresh SBCL processes can start with the same random state and TMPDIR.
  (let ((*random-state* (make-random-state)))
    (let ((initial (make-random-state)))
      (with-temp-project-root (outer)
        (let ((*random-state* initial))
          (with-temp-project-root (inner)
            (ok (not (uiop:pathname-equal outer inner)))))
        (ok (probe-file outer))))))

(deftest write-scaffold-creates-all-files
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "foo-lib"
     :description "demo"
     :author "Ada"
     :license "MIT"
     :destination "scaffolds")
    (let ((target (uiop:merge-pathnames* "scaffolds/foo-lib/" root)))
      (testing "target directory exists"
        (ok (uiop:directory-exists-p target)))
      (testing "all seven files exist"
        (dolist (rel '("foo-lib.asd" "CLAUDE.md" "AGENTS.md" "README.md"
                       ".gitignore" "src/main.lisp" "tests/main-test.lisp"))
          (ok (probe-file (uiop:merge-pathnames* rel target))))))))

(deftest scaffold-prompt-includes-resolve
  (dolist (case '((:rove "scaffolds" ())
                  (:fiveam "nested/projects" ("repl-driven-development.md"))
                  (:rove "nested/deeper/projects"
                   ("repl-driven-development.md" "common-lisp-expert.md"))
                  (:fiveam "samples/new/projects" ("common-lisp-expert.md") t)))
    (destructuring-bind (framework destination overrides &optional aliased) case
      (with-temp-project-root (root)
        (when aliased
          (let ((real (merge-pathnames "work/examples/" root)))
            (ensure-directories-exist real)
            (uiop:symbol-call :sb-posix :symlink
                              (uiop:native-namestring real)
                              (uiop:native-namestring (merge-pathnames "samples" root)))))
        (dolist (name overrides)
          (let ((path (merge-pathnames (concatenate 'string "prompts/" name) root)))
            (ensure-directories-exist path)
            (with-open-file (out path :direction :output :if-exists :supersede)
              (write-string name out))))
        (let* ((result (cl-mcp/src/project-scaffold:write-scaffold
                        :name "guide-test" :framework framework :destination destination))
               (target (getf result :target-dir))
               (files (getf result :files))
               (marker (merge-pathnames *scaffold-marker-file* target)))
          (ok (equal files (getf (first (read-top-level-forms (uiop:read-file-string marker)))
                                 :files)))
          (dolist (guide '("AGENTS.md" "CLAUDE.md"))
            (let ((includes (loop for line in (uiop:read-file-lines (merge-pathnames guide target))
                                  when (uiop:string-prefix-p "@" line) collect (subseq line 1))))
              (ok (= 2 (length (remove-duplicates includes :test #'string=))))
              (dolist (include includes)
                (let* ((path (merge-pathnames include target))
                       (name (file-namestring path))
                       (local (concatenate 'string "prompts/" name)))
                  (ok (uiop:file-exists-p path) include)
                  (when (uiop:file-exists-p path)
                    (if (member name overrides :test #'string=)
                        (progn
                          (ok (equal name (uiop:read-file-string path)))
                          (ok (not (member local files :test #'string=))))
                        (progn
                          (ok (member local files :test #'string=))
                          (ok (equal (uiop:read-file-string path)
                                     (uiop:read-file-string
                                      (asdf:system-relative-pathname :cl-mcp local))))))))))))))))

(deftest write-scaffold-rejects-existing-target
  (with-temp-project-root (root)
    (let ((target (uiop:merge-pathnames* "scaffolds/foo-lib/" root)))
      (ensure-directories-exist target)
      (testing "generating into existing dir errors"
        (ok (signals
             (cl-mcp/src/project-scaffold:write-scaffold
              :name "foo-lib" :description "d" :author "a" :license "MIT"
              :destination "scaffolds")
             'cl-mcp/src/project-scaffold-core:invalid-argument-error))))))

(deftest write-scaffold-validates-inputs
  (with-temp-project-root (root)
    (testing "invalid name errors"
      (ok (signals
           (cl-mcp/src/project-scaffold:write-scaffold
            :name "BadName" :description "d" :author "a" :license "MIT"
            :destination "scaffolds")
           'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
    (testing "newline in author errors"
      (ok (signals
           (cl-mcp/src/project-scaffold:write-scaffold
            :name "ok" :description "d" :author (format nil "a~%b") :license "MIT"
            :destination "scaffolds")
           'cl-mcp/src/project-scaffold-core:invalid-argument-error)))))

(deftest write-scaffold-no-temp-dir-on-failure
  (with-temp-project-root (root)
    (ignore-errors
     (cl-mcp/src/project-scaffold:write-scaffold
      :name "BadName" :description "d" :author "a" :license "MIT"
      :destination "scaffolds"))
    (let ((scaffolds (uiop:merge-pathnames* "scaffolds/" root)))
      (testing "no .tmp-project-scaffold-* directory remains"
        (let ((remnants
               (when (uiop:directory-exists-p scaffolds)
                 (remove-if-not
                  (lambda (p)
                    (let ((last-seg (car (last (pathname-directory p)))))
                      (and (stringp last-seg)
                           (uiop:string-prefix-p ".tmp-project-scaffold-"
                                                 last-seg))))
                  (uiop:subdirectories scaffolds)))))
          (ok (null remnants)))))))

(defmacro with-nested-rove-run (&body body)
  "Keep the enclosing test's reporter while BODY loads or runs another Rove suite."
  `(let ((rove/core/stats:*stats* rove/core/stats:*stats*))
     ,@body))

(deftest scaffold-e2e-load-and-test
  (with-temp-project-root (root)
    ;; The scaffold's CLAUDE.md uses ../../prompts/... which, relative to
    ;; root/scaffolds/foo-lib-e2e/, resolves to root/prompts/. Create stubs
    ;; so file-based @-includes would resolve if anything ever opened them.
    (let ((prompts (uiop:ensure-directory-pathname
                    (merge-pathnames "prompts/" root))))
      (ensure-directories-exist prompts)
      (with-open-file (s (merge-pathnames "repl-driven-development.md" prompts)
                         :direction :output :if-exists :supersede)
        (write-string "stub" s))
      (with-open-file (s (merge-pathnames "common-lisp-expert.md" prompts)
                         :direction :output :if-exists :supersede)
        (write-string "stub" s)))
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "foo-lib-e2e"
     :description "e2e demo"
     :author "Test"
     :license "MIT"
     :destination "scaffolds")
    (let ((asd-path (merge-pathnames "scaffolds/foo-lib-e2e/foo-lib-e2e.asd" root))
          (system-name "foo-lib-e2e")
          (test-system-name "foo-lib-e2e/tests"))
      (unwind-protect
           (progn
             (testing "asd is loadable"
               (ok (asdf:load-asd asd-path)))
             (testing "system loads cleanly"
               (ok (asdf:load-system system-name)))
             (testing "bundled test system loads"
               (ok (with-nested-rove-run (asdf:load-system test-system-name))))
             (testing "generated main package exists with no dangling exports"
               (let ((pkg (find-package "FOO-LIB-E2E/SRC/MAIN")))
                 (ok pkg)
                 (let ((externals '()))
                   (do-external-symbols (s pkg) (push s externals))
                   (ok (null externals)
                       "scaffold main package starts with zero exports")))))
        (ignore-errors (asdf:clear-system test-system-name))
        (ignore-errors (asdf:clear-system system-name))))))

(deftest scaffold-asd-is-readable
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "readable-asd" :description "d" :author "a" :license "MIT"
     :destination "scaffolds")
    (let ((asd-path (merge-pathnames "scaffolds/readable-asd/readable-asd.asd" root)))
      (testing "both defsystem forms parse via CL reader"
        (with-open-file (in asd-path :direction :input)
          (let ((form1 (read in nil nil))
                (form2 (read in nil nil))
                (form3 (read in nil nil)))
            (ok (and (consp form1) (eq (first form1) 'asdf:defsystem)))
            (ok (and (consp form2) (eq (first form2) 'asdf:defsystem)))
            (ok (null form3))))))))

(deftest scaffold-lisp-files-have-balanced-parens
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "balanced" :description "d" :author "a" :license "MIT"
     :destination "scaffolds")
    (let ((main (merge-pathnames "scaffolds/balanced/src/main.lisp" root))
          (test (merge-pathnames "scaffolds/balanced/tests/main-test.lisp" root)))
      (testing "generated main.lisp has balanced parens"
        (ok (gethash "ok"
                     (cl-mcp/src/validate:lisp-check-parens
                      :code (alexandria:read-file-into-string main)))))
      (testing "generated main-test.lisp has balanced parens"
        (ok (gethash "ok"
                     (cl-mcp/src/validate:lisp-check-parens
                      :code (alexandria:read-file-into-string test))))))))

(defun %scaffold-tool-handler ()
  (let ((*enabled-tool-groups* '("SCAFFOLD")))
    (get-tool-handler "project-scaffold")))

(deftest scaffold-handler-preserves-the-bound-root
  (with-temp-project-root (root)
    ;; A cold provider lookup can reload this dependency. Exercise that
    ;; transition even when another test has already installed the handler.
    (let* ((system (asdf:find-system "cl-mcp/src/project-root"))
           (source (first (asdf:component-children system))))
      (load (asdf:output-file 'asdf:compile-op source)))
    (ok (equal root cl-mcp/src/project-root:*project-root*))
    (loop repeat 2 do
      (ok (functionp (%scaffold-tool-handler)))
      (ok (equal root cl-mcp/src/project-root:*project-root*)))))

(deftest scaffold-tool-response-shape
  (with-temp-project-root (root)
    (let ((handler (%scaffold-tool-handler))
          (args (make-hash-table :test #'equal)))
      (setf (gethash "name" args) "shape-test")
      (setf (gethash "description" args) "tool response shape test")
      (setf (gethash "author" args) "Shape")
      (setf (gethash "license" args) "MIT")
      (setf (gethash "destination" args) "scaffolds")
      (testing "project-scaffold is registered in the tool registry"
        (ok handler)
        ;; Never invoke a handler under the wrong root, even on a regression.
        (assert (equal root cl-mcp/src/project-root:*project-root*)))
      (let* ((response (funcall handler nil 42 args))
             (result (gethash "result" response))
             (created (gethash "created" result))
             (path (gethash "path" result))
             (absolute-path (gethash "absolute_path" result))
             (files (gethash "files" result))
             (next-steps (gethash "next_steps" result)))
        (testing "response has created t"
          (ok (eq created t)))
        (testing "response has path string"
          (ok (stringp path)))
        (testing "response has absolute_path string"
          (ok (stringp absolute-path)))
        (testing "response includes the seven base files and two bundled guides"
          (ok (vectorp files))
          (ok (= 9 (length files)))
          (ok (every #'stringp (coerce files 'list))))
        (testing "the scaffold and every reported file are under the fixture root"
          (let ((target (merge-pathnames "scaffolds/shape-test/" root)))
            (ok (equal (truename target) (truename (uiop:parse-native-namestring absolute-path))))
            (loop for file across files
                  for actual = (truename (merge-pathnames file target))
                  do (ok (uiop:subpathp actual (truename target))))))
        (testing "response has next_steps vector of four non-empty strings"
          (ok (vectorp next-steps))
          (ok (= 4 (length next-steps)))
          (ok (every (lambda (s) (and (stringp s) (plusp (length s))))
                     (coerce next-steps 'list))))
        (testing "next_steps mentions asdf:load-asd, load-system, run-tests, lisp-edit-form"
          (ok (find-if (lambda (s) (search "asdf:load-asd" s))
                       (coerce next-steps 'list)))
          (ok (find-if (lambda (s) (search "load-system" s))
                       (coerce next-steps 'list)))
          (ok (find-if (lambda (s) (search "run-tests" s))
                       (coerce next-steps 'list)))
          (ok (find-if (lambda (s) (search "lisp-edit-form" s))
                       (coerce next-steps 'list))))
        (testing "next_steps does not claim any ASDF registration happened"
          ;; project-scaffold no longer loads the generated .asd: doing so
          ;; evaluated freshly generated code in the parent process, outside
          ;; the worker isolation boundary. Nothing is registered anywhere
          ;; until the agent calls load-system, and the message must say so.
          (ok (notany (lambda (s) (search "Auto-registered with ASDF" s))
                      (coerce next-steps 'list)))
          (ok (notany (lambda (s) (search "registration happened" s))
                      (coerce next-steps 'list)))
          (ok (find-if (lambda (s)
                         (and (search "not registered with ASDF" s)
                              (search "load-system" s)
                              (search "worker" s)))
                       (coerce next-steps 'list))
              "load-system is named as the way to register in the worker"))))))

(deftest scaffold-e2e-test-system-runs-smoke-test
  ;; Recreate the same package under a second root in this worker. Rove's
  ;; file index normally records only the path of the first registration.
  (loop repeat 2 do
    (with-temp-project-root (root)
      (cl-mcp/src/project-scaffold:write-scaffold
       :name "test-op-demo" :description "d" :author "a" :license "MIT"
       :destination "scaffolds")
      (let ((asd-path (merge-pathnames "scaffolds/test-op-demo/test-op-demo.asd" root))
            (rove:*last-suite-report* nil)
            (asdf/session:*asdf-session* nil))
        (unwind-protect
             (progn
               (asdf:load-asd asd-path)
               (let ((*standard-output* (make-broadcast-stream)))
                 (with-nested-rove-run (asdf:test-system "test-op-demo")))
               (let* ((suite (first rove:*last-suite-report*))
                      (package (and suite (first (rove/core/result:passed-tests suite))))
                      (tests (and package (rove/core/result:passed-tests package))))
                 (ok (= 1 (length tests)))
                 (ok (and tests
                          (string= "SCAFFOLD-SMOKE" (rove/core/result:test-name (first tests)))))))
          (dolist (suffix '("/tests/main-test" "/tests" "/src/main" ""))
            (asdf:clear-system (concatenate 'string "test-op-demo" suffix))))))))

(defun read-top-level-forms (text)
  "Return the list of top-level forms READ from TEXT.
Lets the .asd tests assert on structure rather than on substrings: a
quote smuggled into a template value shows up as extra top-level forms,
which a SEARCH-based check would happily miss.

*READ-EVAL* is bound to NIL because TEXT is generated from the very
injection payloads these tests feed in.  Reading it with read-time eval
enabled would let a `#.' in a payload execute here, inside the test that
exists to prove such a payload cannot execute."
  (let ((*read-eval* nil))
    (with-input-from-string (in text)
      (loop for form = (read in nil :eof)
            until (eq form :eof)
            collect form))))

(deftest scaffold-claude-regression-instructions
  (dolist (case '(("foo-lib" :rove) ("parser-v2" :fiveam)))
    (destructuring-bind (name framework) case
      (let* ((description "Keep {{name}} and {{main-package}} literal.")
             (plan (cl-mcp/src/project-scaffold-core:plan-scaffold
                    :name name :framework framework :description description
                    :author "Ada" :license "MIT" :destination "scaffolds"))
             (md (cdr (assoc "CLAUDE.md" plan :test #'equal)))
             (asd (cdr (assoc (format nil "~A.asd" name) plan :test #'equal)))
             (systems (mapcar #'second (read-top-level-forms asd)))
             (source (cdr (assoc "src/main.lisp" plan :test #'equal)))
             (package (symbol-name (second (first (read-top-level-forms source)))))
             (heading "## Fixing a regression")
             (start (search heading md)))
        (ok (equal systems (list name (format nil "~A/tests" name))))
        (ok (equal package (string-upcase (format nil "~A/src/main" name))))
        (ok (search description md))
        (ok (search (format nil "{\"system\": \"~A\"}" (second systems)) md))
        (ok (not (search heading (cdr (assoc "AGENTS.md" plan :test #'equal)))))
        (ok start (format nil "~A instructions for ~A" framework name))
        (when start
          (let ((section (subseq md start)))
            (ok (not (search heading section :start2 1)))
            (ok (not (search "{{" section)))
            (ok (search (format nil "ASDF system `~A`." (first systems)) section))
            (ok (search (format nil "In the `~A` package" package) section))
            (ok (search "`probe-regression`" section))
            (ok (search "call the same function without redefining it" section))
            (ok (uiop:string-suffix-p
                 section
                 (format nil "If the live worker is unavailable, use the project's test runner ~
                              and report the limitation.~%")))))))))

(deftest escape-lisp-string-escapes-quote-and-backslash
  (testing "leaves ordinary text alone"
    (ok (equal "Ada Lovelace" (escape-lisp-string "Ada Lovelace"))))
  (testing "escapes a double quote"
    (ok (equal "a\\\"b" (escape-lisp-string "a\"b"))))
  (testing "escapes a backslash"
    (ok (equal "a\\\\b" (escape-lisp-string "a\\b"))))
  (testing "escapes a trailing backslash"
    (ok (equal "MIT\\\\" (escape-lisp-string "MIT\\"))))
  (testing "escaped output reads back as the original string"
    ;; *READ-EVAL* NIL: these inputs are injection payloads, and reading them
    ;; with read-time eval enabled would let a `#.' among them execute inside
    ;; the test that exists to prove it cannot.
    (let ((*read-eval* nil))
      (dolist (raw (list "a\"b" "a\\b" "MIT\\" "x\") (defparameter *evil* 1) (\""
                         "#.(error \"read-time eval must not fire\")"))
        (ok (equal raw
                   (read-from-string
                    (concatenate 'string "\"" (escape-lisp-string raw) "\""))))))))

(deftest scaffold-asd-neutralizes-quote-injection
  ;; PLAN-SCAFFOLD is called directly (it performs no validation) so that
  ;; this exercises the escaping layer on its own, independently of
  ;; VALIDATE-TEXT-FIELD's up-front rejection of the same characters.
  (let* ((payload
          "x\") (defparameter *injected-marker* :executed) (asdf:defsystem \"junk")
         (plan (cl-mcp/src/project-scaffold-core:plan-scaffold
                :name "inject-demo"
                :description payload
                :author "a"
                :license "MIT"
                :destination "scaffolds"))
         (asd (cdr (assoc "inject-demo.asd" plan :test #'string=)))
         (forms (read-top-level-forms asd)))
    (testing "the .asd still reads as exactly two defsystem forms"
      (ok (= 2 (length forms)))
      (ok (every (lambda (form)
                   (and (consp form) (eq (first form) 'asdf:defsystem)))
                 forms)))
    (testing "the payload round-trips as the :description string, not as code"
      (ok (equal payload (getf (cddr (first forms)) :description))))))

(deftest scaffold-asd-neutralizes-backslashes
  (let* ((description "windows path C:\\temp\\x")
         (author "Ada\\Lovelace")
         (license "MIT\\")
         (plan (cl-mcp/src/project-scaffold-core:plan-scaffold
                :name "slash-demo"
                :description description
                :author author
                :license license
                :destination "scaffolds"))
         (asd (cdr (assoc "slash-demo.asd" plan :test #'string=)))
         (forms (read-top-level-forms asd))
         (options (cddr (first forms))))
    (testing "the .asd still reads as exactly two defsystem forms"
      (ok (= 2 (length forms))))
    (testing "backslashes round-trip verbatim through read"
      ;; A trailing backslash is the nastiest case: unescaped it would eat
      ;; the closing quote of the literal and swallow the following keys.
      (ok (equal description (getf options :description)))
      (ok (equal author (getf options :author)))
      (ok (equal license (getf options :license))))))

(deftest scaffold-fiveam-asd-is-readable
  (let* ((plan (cl-mcp/src/project-scaffold-core:plan-scaffold
                :name "fa-readable" :description "d" :author "a" :license "MIT"
                :destination "scaffolds" :framework :fiveam))
         (asd (cdr (assoc "fa-readable.asd" plan :test #'string=)))
         (forms (read-top-level-forms asd)))
    (testing "the .asd reads as exactly two defsystem forms"
      (ok (= 2 (length forms)))
      (ok (every (lambda (form)
                   (and (consp form) (eq (first form) 'asdf:defsystem)))
                 forms)))
    (testing "the test system declares fiveam in :depends-on"
      (let ((deps (getf (cddr (second forms)) :depends-on)))
        (ok (member "fiveam" deps :test #'equal))
        (ok (member "fa-readable/tests/main-test" deps :test #'equal))))))

(deftest write-scaffold-rejects-quote-and-backslash-fields
  (with-temp-project-root (root)
    (testing "double quote in description errors"
      (ok (signals
           (cl-mcp/src/project-scaffold:write-scaffold
            :name "quoted" :description "A \"cool\" parser" :author "a"
            :license "MIT" :destination "scaffolds")
           'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
    (testing "backslash in author errors"
      (ok (signals
           (cl-mcp/src/project-scaffold:write-scaffold
            :name "quoted" :description "d" :author "C:\\Ada"
            :license "MIT" :destination "scaffolds")
           'cl-mcp/src/project-scaffold-core:invalid-argument-error)))
    (testing "nothing was created for the rejected calls"
      (ok (null (uiop:directory-exists-p
                 (uiop:merge-pathnames* "scaffolds/quoted/" root)))))))

(deftest write-scaffold-writes-ownership-marker
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "marked" :description "d" :author "a" :license "MIT"
     :destination "scaffolds")
    (let* ((target (uiop:merge-pathnames* "scaffolds/marked/" root))
           (marker (uiop:merge-pathnames* *scaffold-marker-file* target)))
      (testing "the marker file exists in the generated scaffold"
        (ok (probe-file marker)))
      (testing "the marker holds a readable manifest plist"
        (let ((form (first (read-top-level-forms
                            (alexandria:read-file-into-string marker)))))
          (ok (equal "marked" (getf form :name)))
          (ok (member "marked.asd" (getf form :files) :test #'string=))
          (ok (member "src/main.lisp" (getf form :files) :test #'string=)))))))

(deftest scaffold-overwrite-eligibility-requires-an-unchanged-tree
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "preserve-edits" :destination "scaffolds")
    (let* ((target (uiop:merge-pathnames* "scaffolds/preserve-edits/" root))
           (readme (merge-pathnames "README.md" target)))
      (testing "the untouched scaffold is eligible for replacement"
        (ok (%scaffold-owned-p target)))
      (testing "editing a generated file makes the scaffold ineligible"
        (with-open-file (out readme :direction :output :if-exists :append)
          (write-line "User notes" out))
        (ok (null (%scaffold-owned-p target)))))))

(deftest scaffold-tool-preserves-user-files-on-overwrite-refusal
  (with-temp-project-root (root)
    (let* ((handler (%scaffold-tool-handler))
           (args (alexandria:alist-hash-table '(("name" . "saved-work")) :test 'equal))
           (target (merge-pathnames "scaffolds/saved-work/" root))
           (readme (merge-pathnames "README.md" target))
           (notes (merge-pathnames ".notes.txt" target))
           (empty (merge-pathnames "empty/" target)))
      (ok (eq t (gethash "created" (gethash "result" (funcall handler nil 1 args)))))
      (let ((edited (make-string (length (alexandria:read-file-into-string readme))
                                 :initial-element #\x)))
        (with-open-file (out readme :direction :output :if-exists :supersede)
          (write-string edited out))
        (with-open-file (out notes :direction :output :if-does-not-exist :create)
          (write-string "User notes" out))
        (ensure-directories-exist empty)
        (setf (gethash "overwrite" args) t)
        (let* ((response (funcall handler nil 2 args))
               (result (gethash "result" response))
               (diagnostic (gethash "error" result)))
          (testing "the tool reports a refusal and identifies the changed entries"
            (ok (= 2 (gethash "id" response)))
            (ok (hash-table-p result))
            (ok (nth-value 1 (gethash "created" result)))
            (ok (eq 'yason:false (gethash "created" result)))
            (ok (and (stringp diagnostic) (search "README.md" diagnostic)))
            (ok (and (stringp diagnostic) (search ".notes.txt" diagnostic)))
            (ok (and (stringp diagnostic) (search "empty" diagnostic))))
          (testing "the edited bytes and the added entries survive"
            (ok (equal edited (alexandria:read-file-into-string readme)))
            (ok (equal "User notes" (alexandria:read-file-into-string notes)))
            (ok (uiop:directory-exists-p empty))))))))

(deftest scaffold-overwrite-eligibility-is-bound-to-the-original-location
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "original" :destination "scaffolds")
    (let ((original (merge-pathnames "scaffolds/original/" root))
          (moved (merge-pathnames "scaffolds/moved/" root)))
      (rename-file original moved)
      (ok (null (%scaffold-owned-p moved)))
      (rename-file moved original)
      (ok (%scaffold-owned-p original)))))

(deftest scaffold-overwrite-eligibility-requires-the-server-key
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "earlier-process" :destination "scaffolds")
    (let ((target (merge-pathnames "scaffolds/earlier-process/" root))
          (*scaffold-signing-key* nil))
      (ok (null (%scaffold-owned-p target)))
      (ok (probe-file (merge-pathnames "README.md" target))))))

(deftest scaffold-overwrite-eligibility-observes-the-file-read-cap
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "capped-read" :destination "scaffolds")
    (let ((target (merge-pathnames "scaffolds/capped-read/" root)))
      (testing "a receipt that fits in the cap can be verified"
        (let ((*fs-read-max-bytes* 4096))
          (ok (%scaffold-owned-p target))))
      (testing "a partial receipt is refused"
        (let ((*fs-read-max-bytes* 128))
          (ok (null (%scaffold-owned-p target))))))))

(deftest scaffold-overwrite-eligibility-requires-a-regular-file
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "with-link" :destination "scaffolds")
    (let* ((target (merge-pathnames "scaffolds/with-link/" root))
           (readme (merge-pathnames "README.md" target))
           (same-bytes (merge-pathnames "readme-copy.md" root)))
      (rename-file readme same-bytes)
      (sb-posix:symlink (uiop:native-namestring same-bytes) (uiop:native-namestring readme))
      (ok (null (%scaffold-owned-p target)))
      (ok (probe-file same-bytes)))))

(deftest scaffold-directory-listing-refuses-a-linked-component
  (with-temp-project-root (root)
    (let* ((real (merge-pathnames "real/" root))
           (child (merge-pathnames "child/" real))
           (through-link (merge-pathnames "alias/child/" (truename root)))
           (note (merge-pathnames ".note" child)))
      (ensure-directories-exist child)
      (with-open-file (out note :direction :output :if-does-not-exist :create)
        (write-string "A local test file" out))
      (sb-posix:symlink (uiop:native-namestring real)
                        (uiop:native-namestring (merge-pathnames "alias" root)))
      (ok (member ".note" (fs-project-directory-names (uiop:native-namestring (truename child)))
                  :test #'string=))
      (ok (handler-case
              (progn (fs-project-directory-names (uiop:native-namestring through-link)) nil)
            (file-error () t))))))

(deftest scaffold-directory-listing-allows-a-search-only-ancestor
  (with-temp-project-root (root)
    (if (zerop (sb-posix:geteuid))
        (skip "root can list directories without read permission")
        (let* ((ancestor (merge-pathnames "search-only/" root))
               (child (merge-pathnames "child/" ancestor))
               (native-ancestor (uiop:native-namestring ancestor)))
          (ensure-directories-exist child)
          (with-open-file (out (merge-pathnames ".note" child)
                               :direction :output :if-does-not-exist :create)
            (write-string "A local test file" out))
          (let ((physical-child (uiop:native-namestring (truename child))))
            (unwind-protect
                 (progn
                   (sb-posix:chmod native-ancestor #o100)
                   (ok (member ".note" (ignore-errors (fs-project-directory-names physical-child))
                               :test #'string=)))
              (sb-posix:chmod native-ancestor #o700)))))))

(deftest scaffold-overwrite-eligibility-rejects-hard-linked-files
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "with-hard-link" :destination "scaffolds")
    (let* ((target (merge-pathnames "scaffolds/with-hard-link/" root))
           (readme (merge-pathnames "README.md" target))
           (same-bytes (merge-pathnames "readme-copy.md" root)))
      (rename-file readme same-bytes)
      (sb-posix:link (uiop:native-namestring same-bytes) (uiop:native-namestring readme))
      (ok (null (%scaffold-owned-p target)))
      (ok (probe-file same-bytes)))))

(deftest scaffold-abort-restores-the-backup-found-on-disk
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "interrupted" :destination "scaffolds")
    (let* ((target (merge-pathnames "scaffolds/interrupted/" root))
           (notes (merge-pathnames "notes.txt" target))
           (scratch (merge-pathnames "scaffolds/staging/" root))
           (temp (merge-pathnames "new/" scratch))
           (backup (merge-pathnames "old/" scratch)))
      (with-open-file (out notes :direction :output :if-does-not-exist :create)
        (write-string "Preserve these notes" out))
      (ensure-directories-exist temp)
      (rename-file target backup)
      (%abort-scaffold-generation scratch temp backup target)
      (ok (equal "Preserve these notes" (alexandria:read-file-into-string notes)))
      (ok (null (uiop:directory-exists-p scratch))))))

(deftest scaffold-abort-cleans-staging-even-when-the-target-is-occupied
  (with-temp-project-root (root)
    (let* ((target (merge-pathnames "scaffolds/occupied/" root))
           (scratch (merge-pathnames "scaffolds/staging/" root))
           (temp (merge-pathnames "new/" scratch))
           (backup (merge-pathnames "old/" scratch))
           (notes (merge-pathnames "notes.txt" backup)))
      (mapc #'ensure-directories-exist (list target temp backup))
      (with-open-file (out notes :direction :output :if-does-not-exist :create)
        (write-string "Preserved original" out))
      (ok (handler-case (progn (%abort-scaffold-generation scratch temp backup target) nil)
            (cl-mcp/src/project-scaffold-core:invalid-argument-error () t)))
      (ok (null (uiop:directory-exists-p temp)))
      (ok (equal "Preserved original" (alexandria:read-file-into-string notes)))
      (ok (uiop:directory-exists-p target)))))

(deftest scaffold-replacement-preserves-an-open-save
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "open-save" :destination "scaffolds")
    (let ((readme (merge-pathnames "scaffolds/open-save/README.md" root))
          (backup nil))
      (with-open-file (out readme :direction :output :if-exists :append)
        (let ((replacement
                (cl-mcp/src/project-scaffold:write-scaffold
                 :name "open-save" :destination "scaffolds" :overwrite t)))
          (setf backup (getf replacement :leftover-backup)))
        (write-line "A save completed after replacement" out))
      (ok (and backup
               (search "A save completed after replacement"
                       (alexandria:read-file-into-string
                        (merge-pathnames "README.md" backup)))))
      (ok (null (search "A save completed after replacement"
                        (alexandria:read-file-into-string readme)))))))

(deftest write-scaffold-overwrite-replaces-own-scaffold
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "over-me" :description "初版" :author "a" :license "MIT"
     :destination "scaffolds")
    (let* ((target (merge-pathnames "scaffolds/over-me/" root))
           (new-asd (merge-pathnames "over-me.asd" target))
           (replacement (cl-mcp/src/project-scaffold:write-scaffold
                         :name "over-me" :description "改訂版" :author "a" :license "MIT"
                         :destination "scaffolds" :overwrite t))
           (backup (getf replacement :leftover-backup)))
      (testing "the replacement contains the requested description"
        (ok (search "改訂版" (alexandria:read-file-into-string new-asd))))
      (testing "the previous definition is kept without adding an ASDF discovery candidate"
        (ok (getf replacement :archived-backup-asd))
        (ok (and backup
                 (search "初版" (alexandria:read-file-into-string
                                  (merge-pathnames "over-me.asd.backup" backup)))))
        (ok (equal (truename new-asd)
                   (cl-mcp/src/utils/paths:discover-asd-in-project "over-me")))))))

(deftest write-scaffold-overwrite-refuses-foreign-directory
  (with-temp-project-root (root)
    (let* ((target (uiop:merge-pathnames* "scaffolds/precious/" root))
           (victim (uiop:merge-pathnames* "keep.txt" target)))
      (ensure-directories-exist target)
      (with-open-file (s victim :direction :output :if-exists :supersede)
        (write-string "do not delete" s))
      (testing "overwrite is refused for a directory cl-mcp did not generate"
        (ok (handler-case
                (progn
                  (cl-mcp/src/project-scaffold:write-scaffold
                   :name "precious" :description "d" :author "a" :license "MIT"
                   :destination "scaffolds" :overwrite t)
                  nil)
              (cl-mcp/src/project-scaffold-core:invalid-argument-error () t))))
      (testing "the original contents survive untouched"
        (ok (uiop:directory-exists-p target))
        (ok (probe-file victim))
        (ok (equal "do not delete" (alexandria:read-file-into-string victim)))))))

(deftest write-scaffold-refuses-existing-source-directory
  (with-temp-project-root (root)
    (let* ((src (uiop:merge-pathnames* "src/" root))
           (victim (uiop:merge-pathnames* "main.lisp" src)))
      (ensure-directories-exist src)
      (with-open-file (s victim :direction :output :if-exists :supersede)
        (write-string ";;;; precious source" s))
      (testing "name colliding with a real source dir at destination . is refused"
        (ok (handler-case
                (progn
                  (cl-mcp/src/project-scaffold:write-scaffold
                   :name "src" :description "d" :author "a" :license "MIT"
                   :destination "." :overwrite t)
                  nil)
              (cl-mcp/src/project-scaffold-core:invalid-argument-error () t))))
      (testing "the source tree survives"
        (ok (uiop:directory-exists-p src))
        (ok (probe-file victim))
        (ok (equal ";;;; precious source"
                   (alexandria:read-file-into-string victim)))))))

(deftest scaffold-tool-does-not-register-generated-system
  (with-temp-project-root (root)
    ;; Loading the generated .asd would evaluate freshly generated code in
    ;; the cl-mcp parent process, outside the worker isolation boundary.
    ;; The tool must leave this process's ASDF registry untouched.
    (let ((handler (%scaffold-tool-handler))
          (args (make-hash-table :test #'equal))
          (system-name "no-autoload-demo"))
      (setf (gethash "name" args) system-name)
      (setf (gethash "destination" args) "scaffolds")
      (unwind-protect
           (let* ((response (funcall handler nil 7 args))
                  (result (gethash "result" response)))
             (testing "generation still reports success"
               (ok (eq t (gethash "created" result))))
             (testing "the generated system is not registered in this process"
               (ok (null (asdf:find-system system-name nil)))))
        (ignore-errors (asdf:clear-system system-name))))))

(defmacro when-fiveam-available (&body body)
  "Evaluate BODY only when the FiveAM system can be found, else report a skip.
FiveAM is deliberately not a declared dependency of this test system: cl-mcp's
own tests are Rove tests, and the production FiveAM backend resolves its
symbols at run time for the same reason.  A generated FiveAM project cannot be
*run* without it though, so the tests that do so are skipped rather than failed
when it is absent."
  `(if (null (asdf:find-system "fiveam" nil))
       (skip "FiveAM is not installed; a generated FiveAM project cannot run here")
       (progn
         (asdf:load-system "fiveam")
         ,@body)))

(defun fiveam-run-suite (suite-name)
  "Run SUITE-NAME through FiveAM with its progress output muted.
Every FiveAM symbol is resolved at run time so that this file compiles in an
image where FiveAM was never loaded. Only call inside WHEN-FIVEAM-AVAILABLE."
  (let ((run (uiop:find-symbol* '#:run :fiveam))
        (dribble (uiop:find-symbol* '#:*test-dribble* :fiveam)))
    (progv (list dribble) (list (make-broadcast-stream))
      (funcall run suite-name))))

(defun forget-fiveam-toplevel-suite (suite-name)
  "Drop SUITE-NAME from FiveAM's global toplevel-suite registry.
That registry outlives the temporary project a test generated, so a suite left
in it would stay a selection candidate for every later system whose name
happens to nest below it."
  (let ((var (uiop:find-symbol* '#:*toplevel-suites* :fiveam)))
    (setf (symbol-value var) (remove suite-name (symbol-value var)))))

(defun break-the-generated-smoke-test (root name)
  "Rewrite NAME's generated smoke assertion in ROOT so that it fails.
Replaces the (find-package ...) call the scaffold asserts on with a false
comparison. One replacement covers both framework templates, because only the
assertion macro wrapped around that call differs between them. Returns the
path, and signals rather than silently doing nothing when the call is absent."
  (let* ((path (merge-pathnames
                (format nil "scaffolds/~A/tests/main-test.lisp" name) root))
         (text (alexandria:read-file-into-string path))
         (broken (cl-ppcre:regex-replace "\\(find-package [^)]*\\)" text "(= 1 2)")))
    (assert (string/= text broken) ()
            "no (find-package ...) assertion to break in ~A" path)
    (alexandria:write-string-into-file broken path :if-exists :supersede)
    path))

(deftest scaffold-fiveam-e2e-suite-is-discoverable-and-green
  (when-fiveam-available
    (with-temp-project-root (root)
      (let ((prompts (uiop:ensure-directory-pathname
                      (merge-pathnames "prompts/" root))))
        (ensure-directories-exist prompts)
        (dolist (stub '("repl-driven-development.md" "common-lisp-expert.md"))
          (with-open-file (s (merge-pathnames stub prompts)
                             :direction :output :if-exists :supersede)
            (write-string "stub" s))))
      (cl-mcp/src/project-scaffold:write-scaffold
       :name "fiveam-e2e-demo" :description "d" :author "a" :license "MIT"
       :destination "scaffolds" :framework "fiveam")
      (let ((asd-path (merge-pathnames
                       "scaffolds/fiveam-e2e-demo/fiveam-e2e-demo.asd" root)))
        (unwind-protect
             (progn
               (asdf:load-asd asd-path)
               (asdf:load-system "fiveam-e2e-demo/tests")
               (testing "run-tests detects FiveAM from the generated :depends-on"
                 (ok (eq :fiveam (detect-test-framework "fiveam-e2e-demo/tests"))))
               (testing "run-tests' suite matcher finds the generated suite"
                 ;; The matcher is what decides which suites run-tests executes.
                 ;; A suite it cannot see means a run of zero tests, and zero
                 ;; tests render as a pass -- the failure mode a scaffold must
                 ;; never ship with.
                 (ok (cl-mcp/src/test-runner/fiveam::%find-fiveam-suites-for-system
                      "fiveam-e2e-demo/tests")))
               (testing "the generated smoke test runs and passes"
                 (let ((results (fiveam-run-suite :fiveam-e2e-demo)))
                   (ok (plusp (length results))
                       "the suite ran at least one check")
                   (ok (funcall (uiop:find-symbol* '#:results-status :fiveam)
                                results)
                       "and every check passed"))))
          (forget-fiveam-toplevel-suite :fiveam-e2e-demo)
          (ignore-errors (asdf:clear-system "fiveam-e2e-demo/tests/main-test"))
          (ignore-errors (asdf:clear-system "fiveam-e2e-demo/tests"))
          (ignore-errors (asdf:clear-system "fiveam-e2e-demo")))))))

(deftest scaffold-e2e-switches-framework-on-warm-worker
  (when-fiveam-available
    (dolist (frameworks '(("rove" "fiveam") ("fiveam" "rove")))
      (destructuring-bind (from to) frameworks
        (testing (format nil "~A to ~A in the same Lisp image" from to)
          (with-temp-project-root (root)
            (let* ((name (format nil "scaffold-switch-~A-~D" from (random #xFFFFFFFF)))
                   (system (format nil "~A/tests" name))
                   (test-path (merge-pathnames
                               (format nil "scaffolds/~A/tests/main-test.lisp" name) root)))
              (unwind-protect
                   (flet ((scaffold (framework &key overwrite)
                            (cl-mcp/src/project-scaffold:write-scaffold
                             :name name :destination "scaffolds"
                             :framework framework :overwrite overwrite))
                          (check-smoke (framework)
                            ;; A tool request runs outside the umbrella TEST-OP's ASDF session.
                            (let ((report (build-run-tests-response
                                           (let ((asdf/session:*asdf-session* nil))
                                             (with-nested-rove-run (cl-mcp/src/test-runner:run-tests system))))))
                              (ok (equal "pass" (gethash "verdict" report))
                                  (gethash "text" (elt (gethash "content" report) 0)))
                              (ok (equal framework (gethash "framework" report)))
                              (ok (= 1 (gethash "passed" report))))))
                     (scaffold from)
                     (check-smoke from)
                     (let* ((original (alexandria:read-file-into-string test-path))
                            (replacement (scaffold to :overwrite t))
                            (backup (getf replacement :leftover-backup)))
                       (ok (and backup
                                (string= original
                                         (alexandria:read-file-into-string
                                          (merge-pathnames "tests/main-test.lisp" backup))))
                           "the original test source is preserved in the backup")
                       (check-smoke to))
                     (break-the-generated-smoke-test root name)
                     (let ((edited (alexandria:read-file-into-string test-path)))
                       (ok (signals (scaffold from :overwrite t)
                                    'cl-mcp/src/project-scaffold-core:invalid-argument-error))
                       (ok (string= edited (alexandria:read-file-into-string test-path))
                           "a rejected overwrite preserves the edited file")))
                (let ((suite (find-symbol (string-upcase name) :keyword)))
                  (when suite (forget-fiveam-toplevel-suite suite)))
                (dolist (suffix '("/tests/main-test" "/tests" "/src/main" ""))
                  (asdf:clear-system (concatenate 'string name suffix)))))))))))

(defvar *scaffold-invocations* nil)

(defun write-rove-sibling (root name sibling direct indirect)
  "Extend a generated project and return its ASD. Count bodies independently of Rove."
  (let* ((dir (merge-pathnames (format nil "scaffolds/~A/" name) root))
         (asd (merge-pathnames (format nil "~A.asd" name) dir))
         (package (format nil "~A/tests/~A" name sibling)))
    (flet ((insert-before (path marker addition)
             (let* ((source (uiop:read-file-string path))
                    (pos (or (search marker source) (error "Missing ~A" marker))))
               (with-open-file (out path :direction :output :if-exists :supersede)
                 (write-string source out :end pos)
                 (write-line addition out)
                 (write-string source out :start pos))))
           (write-package (suffix tag)
             (let ((file (merge-pathnames (format nil "~A.lisp" suffix) dir)))
               (with-open-file (out file :direction :output :if-exists :supersede)
                 (format out "(uiop:define-package #:~A/~A (:use #:cl #:rove))~%" name suffix)
                 (format out "(in-package #:~A/~A)~%" name suffix)
                 (when tag
                   (format out "(deftest deliberate-red~%  (push ~S ~
                                cl-mcp/tests/project-scaffold-test::*scaffold-invocations*)~%  ~
                                (ok (= 2 3)))~%" tag))))))
      (write-package (format nil "tests/~A" sibling) :extra)
      (write-package "tests/helper" nil)
      (write-package "src/support" :unrelated)
      (when direct
        (insert-before asd (format nil "~S" (format nil "~A/tests/main-test" name))
                       (format nil "~S" package)))
      (insert-before (merge-pathnames "tests/main-test.lisp" dir) "(:use #:cl #:rove)"
                     (format nil "(:import-from #:~A/tests/helper)~%  ~
                                  (:import-from #:~A/src/support)~@[~%  (:import-from #:~A)~]"
                             name name (and indirect package))))
    asd))

(defun check-rove-interactive-registration (system sibling test)
  ;; Replace a real test at the REPL without changing the suite membership.
  (let* ((*package* (find-package (string-upcase (format nil "~A/~A" system sibling))))
         (name (find-symbol "DELIBERATE-RED" *package*))
         (original (rove/core/suite/package:get-test name))
         (suites (make-hash-table))
         (ran (make-hash-table)))
    (setf (gethash *package* suites) (rove/core/suite/package:find-suite *package*))
    (flet ((missing ()
             (cl-mcp/src/test-runner/rove::%unreached-rove-tests system suites ran)))
      (ok (equal (list test) (missing)))
      (unwind-protect
           (progn
             (rove/core/suite/package:set-test name (compile nil '(lambda () nil)))
             (ok (member name (rove/core/suite/package:suite-tests (gethash *package* suites))))
             (ok (null (missing))))
        (rove/core/suite/package:set-test name original)))))

(defun check-rove-sibling (sibling direct indirect
                           &optional (name (format nil "rove-sibling-~D" (random #xffffffff))))
  (with-temp-project-root (root)
    (let* ((system (concatenate 'string name "/tests"))
           (test (format nil "~:@(~A/~A::deliberate-red~)" system sibling))
           (omitted (and (not direct) (equal sibling "other-test")))
           (asdf/session:*asdf-session* nil)
           (*scaffold-invocations* nil))
      (cl-mcp/src/project-scaffold:write-scaffold
       :name name :description "d" :author "a" :license "MIT" :destination "scaffolds")
      (unwind-protect
           (progn
             (asdf:load-asd (write-rove-sibling root name sibling direct indirect))
             (let ((failure
                     (handler-case
                         (let ((*standard-output* (make-broadcast-stream))
                               (*error-output* (make-broadcast-stream)))
                           (with-compilation-unit (:override t)
                             (with-nested-rove-run (asdf:test-system name)))
                           nil)
                       (error (e) (princ-to-string e)))))
               (ok (if omitted (null failure)
                       (and failure (search "test suite reported failures" failure)))
                   (or failure "test-op returned normally"))
               (ok (equal (unless omitted '(:extra)) *scaffold-invocations*)))
             (dolist (selection (list nil test nil))
               (setf *scaffold-invocations* nil)
               (let* ((report (with-nested-rove-run
                                (build-run-tests-response
                                 (cl-mcp/src/test-runner:run-tests system :test selection))))
                      (text (gethash "text" (elt (gethash "content" report) 0)))
                      (missing (and omitted (not selection))))
                 (ok (equal (if missing "pass-incomplete" "fail") (gethash "verdict" report))
                     text)
                 (ok (= (if selection 0 1) (gethash "passed" report)))
                 (ok (= (if missing 0 1) (gethash "failed" report)))
                 (ok (equal (unless missing '(:extra)) *scaffold-invocations*))
                 (ok (equal (when missing (list test))
                            (coerce (gethash "unreached_tests" report) 'list)))
                 (when missing
                   (ok (search test text))
                   (ok (search "Rove loaded these tests" text))
                   (ok (search ":depends-on" text)))))
             (when omitted
               (check-rove-interactive-registration system sibling test)))
        (dolist (suffix (list (format nil "/tests/~A" sibling) "/tests/helper"
                              "/tests/main-test" "/src/support" "/src/main" "/tests" ""))
          (asdf:clear-system (concatenate 'string name suffix)))))))

(deftest scaffold-rove-follows-indirect-suite-to-new-root
  ;; Rove follows MAIN-TEST's dependency because the system names share a prefix.
  (let ((name (format nil "rove-moved-~D" (random #xffffffff))))
    (loop repeat 2 do (check-rove-sibling "main-test-second" nil t name))))

(deftest scaffold-rove-runs-each-added-suite-once
  (dolist (sibling '("other-test" "main-test-second"))
    (testing (format nil "sibling ~A" sibling)
      (check-rove-sibling sibling t nil)
      (check-rove-sibling sibling nil t)
      (check-rove-sibling sibling t t))))

(deftest scaffold-rove-test-op-signals-when-the-suite-fails
  ;; The runner's return value is the only evidence ASDF gets that a suite
  ;; went red. Discard it and test-op completes normally, so `asdf:test-system`
  ;; -- the command the generated README tells the user to run -- reports
  ;; success over a failing suite, and so does any CI built on it.
  (with-temp-project-root (root)
    (cl-mcp/src/project-scaffold:write-scaffold
     :name "rove-red" :description "d" :author "a" :license "MIT"
     :destination "scaffolds")
    (break-the-generated-smoke-test root "rove-red")
    (let ((asd-path (merge-pathnames "scaffolds/rove-red/rove-red.asd" root)))
      (unwind-protect
           (progn
             (asdf:load-asd asd-path)
             (testing "test-op signals rather than reporting success"
               (ok (handler-case
                       (let ((*standard-output* (make-broadcast-stream))
                             (*error-output* (make-broadcast-stream)))
                         ;; Own compilation unit: ASDF signals from inside one,
                         ;; and a deliberate failure here would otherwise be
                         ;; tallied into the whole suite's closing summary as
                         ;; "caught N fatal ERROR conditions".
                         (with-compilation-unit (:override t)
                           (with-nested-rove-run (asdf:test-system "rove-red")))
                         nil)
                     (error () t)))))
        (ignore-errors (asdf:clear-system "rove-red/tests/main-test"))
        (ignore-errors (asdf:clear-system "rove-red/tests"))
        (ignore-errors (asdf:clear-system "rove-red"))))))

(deftest scaffold-fiveam-test-op-signals-when-the-suite-fails
  ;; Same contract as the Rove case: fiveam:run! reports the failure to the
  ;; console and returns false, and a test-op that drops that value turns a red
  ;; suite into a green build.
  (when-fiveam-available
    (with-temp-project-root (root)
      (cl-mcp/src/project-scaffold:write-scaffold
       :name "fiveam-red" :description "d" :author "a" :license "MIT"
       :destination "scaffolds" :framework "fiveam")
      (break-the-generated-smoke-test root "fiveam-red")
      (let ((asd-path (merge-pathnames "scaffolds/fiveam-red/fiveam-red.asd"
                                       root)))
        (unwind-protect
             (progn
               (asdf:load-asd asd-path)
               (testing "test-op signals rather than reporting success"
                 (ok (handler-case
                         (let ((*standard-output* (make-broadcast-stream))
                               (*error-output* (make-broadcast-stream)))
                           ;; See the Rove twin for why this gets its own
                           ;; compilation unit.
                           (with-compilation-unit (:override t)
                             (asdf:test-system "fiveam-red"))
                           nil)
                       (error () t)))))
          (forget-fiveam-toplevel-suite :fiveam-red)
          (ignore-errors (asdf:clear-system "fiveam-red/tests/main-test"))
          (ignore-errors (asdf:clear-system "fiveam-red/tests"))
          (ignore-errors (asdf:clear-system "fiveam-red")))))))

(deftest scaffold-tool-accepts-framework-argument
  (with-temp-project-root (root)
    (let ((handler (%scaffold-tool-handler))
          (args (make-hash-table :test #'equal)))
      (setf (gethash "name" args) "fa-tool-demo")
      (setf (gethash "destination" args) "scaffolds")
      (setf (gethash "framework" args) "fiveam")
      (let* ((response (funcall handler nil 11 args))
             (result (gethash "result" response)))
        (testing "generation succeeds and echoes the resolved framework"
          (ok (eq t (gethash "created" result)))
          (ok (equal "fiveam" (gethash "framework" result))))
        (testing "the generated .asd is a FiveAM one"
          (let ((asd (alexandria:read-file-into-string
                      (uiop:merge-pathnames*
                       "scaffolds/fa-tool-demo/fa-tool-demo.asd" root))))
            (ok (search "\"fiveam\"" asd))
            (ok (null (search "\"rove\"" asd)))))))))

(deftest scaffold-tool-rejects-unknown-framework
  (with-temp-project-root (root)
    (let ((handler (%scaffold-tool-handler))
          (args (make-hash-table :test #'equal)))
      (setf (gethash "name" args) "bad-fw")
      (setf (gethash "destination" args) "scaffolds")
      (setf (gethash "framework" args) "prove")
      (let* ((response (funcall handler nil 12 args))
             (result (gethash "result" response)))
        (testing "the call is rejected with a diagnostic naming the field"
          (ok (eq 'yason:false (gethash "created" result)))
          (ok (search "framework" (gethash "error" result))))
        (testing "and nothing is written for the rejected call"
          (ok (null (uiop:directory-exists-p
                     (uiop:merge-pathnames* "scaffolds/bad-fw/" root)))))))))

(defun scaffold-request (name language &optional (framework "rove"))
  (let ((args (make-hash-table :test #'equal)))
    (setf (gethash "name" args) name
          (gethash "language" args) language
          (gethash "framework" args) framework)
    (gethash "result" (funcall (get-tool-handler "project-scaffold") nil 1 args))))

(deftest scaffold-coalton-language-gates
  (with-temp-project-root (root)
    (let ((cl-mcp/src/tools/registry::*default-tool-groups* nil))
      (dolist (case '((("SCAFFOLD") "coalton") (("SCAFFOLD" "COALTON") "unknown")))
        (let ((*enabled-tool-groups* (first case)))
          (let ((result (scaffold-request "unavailable" (second case))))
            (ok (eq 'yason:false (gethash "created" result)))
            (ok (search "language" (or (gethash "error" result) "")))
            (ok (null (uiop:directory-exists-p (merge-pathnames "scaffolds/" root))))))))))

(deftest scaffold-rejects-invalid-coalton-project-names-before-creating-files
  (let ((*enabled-tool-groups* '("SCAFFOLD" "COALTON")))
    (dolist (case (list '("coalton" "rove") '("coalton-asdf" "fiveam")
                        '("coalton-compiler" "rove") '("rove" "rove") '("fiveam" "fiveam")
                        (list (format nil "demo~%") "rove")))
      (with-temp-project-root (root)
        (let ((result (scaffold-request (first case) "coalton" (second case))))
          (ok (eq 'yason:false (gethash "created" result)))
          (ok (search "name" (or (gethash "error" result) "")))
          (ok (null (uiop:directory-exists-p (merge-pathnames "scaffolds/" root)))))))
    (with-temp-project-root (root)
      (ok (cl-mcp/src/project-scaffold:write-scaffold :name "coalton" :destination "scaffolds")
          "Common Lisp scaffolds keep their original naming rules"))))

(deftest scaffold-coalton-language-discovery
  (let ((cl-mcp/src/tools/registry::*default-tool-groups* nil))
    (dolist (groups '(("SCAFFOLD") ("SCAFFOLD" "COALTON") ("SCAFFOLD")))
      (let* ((*enabled-tool-groups* groups)
             (descriptor (find "project-scaffold"
                               (cl-mcp/src/tools/registry:get-all-tool-descriptors)
                               :test #'equal :key (lambda (tool) (gethash "name" tool))))
             (schema (gethash "inputSchema" descriptor))
             (language (gethash "language" (gethash "properties" schema))))
        (if (member "COALTON" groups :test #'equal)
            (ok (and language (equalp #("coalton") (gethash "enum" language))))
            (ok (null language)))))))

(deftest scaffold-coalton-project
  (with-temp-project-root (root)
    (let ((*enabled-tool-groups* '("SCAFFOLD" "COALTON")))
      (dolist (framework '("rove" "fiveam"))
        (let* ((name (format nil "coalton-scaffold-~A" framework))
               (result (scaffold-request name "coalton" framework))
               (target (merge-pathnames (format nil "scaffolds/~A/" name) root))
               (manifest (merge-pathnames ".cl-mcp/coalton.json" target)))
          (ok (eq t (gethash "created" result)))
          (ok (find "src/main.ct" (gethash "files" result) :test #'equal))
          (ok (not (search "## Fixing a regression"
                           (uiop:read-file-string (merge-pathnames "CLAUDE.md" target)))))
          (ok (probe-file manifest))
          (when (probe-file manifest)
            (let ((profile (yason:parse (uiop:read-file-string manifest))))
              (ok (eql 1 (gethash "version" profile)))
              (ok (equal (list name) (coerce (gethash "systems" profile) 'list))))
            (ok (%scaffold-owned-p target))
            ;; Check generated files on every run. Loading them compiles Coalton
            ;; and belongs to the explicitly enabled tier, even if ASDF knows it.
            (when (equal (uiop:getenv "CL_MCP_TEST_COALTON") "1")
              (asdf:load-system framework)
              (unwind-protect
                   (progn
                     (asdf:load-asd (merge-pathnames (format nil "~A.asd" name) target))
                     (ok (asdf:load-system name))
                     (ok (= 42 (uiop:symbol-call (string-upcase (format nil "~A/src/main" name))
                                                 '#:increment 41)))
                     (let* ((asdf/session:*asdf-session* nil)
                            (system (concatenate 'string name "/tests"))
                            (report
                             (with-nested-rove-run
                               (build-run-tests-response
                                (cl-mcp/src/test-runner:run-tests system)))))
                       (ok (equal "pass" (gethash "verdict" report)))
                       (ok (equal framework (gethash "framework" report)))
                       (ok (eql 1 (gethash "passed" report)))))
                (when (equal framework "fiveam")
                  (forget-fiveam-toplevel-suite :coalton-scaffold-fiveam))
                (dolist (suffix '("/tests/main-test" "/tests" ""))
                  (asdf:clear-system (concatenate 'string name suffix)))))))))))

(deftest scaffold-works-under-a-destination-whose-name-holds-brackets
  (testing "the scaffold lands on disk and reports a path a caller can reuse"
    ;; Two reader round trips met here.  %ABSOLUTE-SCAFFOLD-PATHS read the
    ;; caller's destination with the pathname reader, making "demo[old]" a wild
    ;; pathname rather than a directory of that name; and the reported
    ;; relative-path came from ENOUGH-NAMESTRING, which escapes the brackets
    ;; again for that same reader, so the tool's "path" and next_steps named
    ;; something fs-write-file would resolve elsewhere.
    (let* ((original-root cl-mcp/src/project-root:*project-root*)
           (base (uiop:ensure-directory-pathname
                  (asdf:system-source-directory :cl-mcp)))
           (dir (uiop:parse-native-namestring
                 (format nil "~Atests/tmp/scaf[br]/" (uiop:native-namestring base))
                 :ensure-directory t)))
      (ensure-directories-exist dir)
      (unwind-protect
           (progn
             (setf cl-mcp/src/project-root:*project-root* base)
             (let* ((plist (cl-mcp/src/project-scaffold:write-scaffold
                            :name "scafproj" :description "d" :author "a"
                            :license "MIT" :destination "tests/tmp/scaf[br]"))
                    (relative (getf plist :relative-path)))
               (ok (uiop:directory-exists-p (getf plist :target-dir))
                   "the project is really written to the bracketed destination")
               (ok (search "scaf[br]" relative)
                   (format nil "the reported path keeps its brackets, got ~S" relative))
               (ok (not (find #\\ relative))
                   (format nil "and is not escaped for the reader, got ~S" relative))
               (ok (uiop:directory-exists-p (merge-pathnames
                                             (uiop:parse-native-namestring relative)
                                             base))
                   "the reported path resolves back to the directory just created")))
        (setf cl-mcp/src/project-root:*project-root* original-root)
        (ignore-errors (uiop:delete-directory-tree dir :validate t))))))
