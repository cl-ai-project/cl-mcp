(defpackage #:cl-mcp/tests/clgrep-utils-test
  (:use #:cl)
    (:import-from #:rove
                #:deftest
                #:testing
                #:ok
                #:signals)
  (:import-from #:cl-mcp/src/utils/clgrep
                #:grep-file
                #:extract-toplevel-form
                #:glob-to-regex
                #:collect-target-files
                #:target-file-p
                #:path-ignored-p
                #:extract-package-for-line
                #:semantic-grep
                #:extract-form-type-and-name
                #:extract-form-signature
                #:scan-toplevel-forms
                #:toplevel-form-end-pos
                #:toplevel-form-start-line
                #:toplevel-form-end-line
                #:toplevel-form-unterminated-p)
  (:import-from #:cl-mcp/src/utils/project-files
                #:project-file-predicate))

(in-package #:cl-mcp/tests/clgrep-utils-test)

;;; Test data content for grep-file tests
(defparameter *test-data-content*
  "This is a test file
Hello world
Some other content
More lines here
Hello again
Testing patterns
Testing 123
Final line
")

(defmacro with-test-file ((var) &body body)
  "Create a temporary test file, bind its path to VAR, execute BODY, then clean up."
  `(let ((,var (merge-pathnames
                (format nil "clgrep-test-~A.txt" (get-universal-time))
                (uiop:temporary-directory))))
     (unwind-protect
         (progn
           (with-open-file (out ,var :direction :output :if-exists :supersede)
             (write-string *test-data-content* out))
           ,@body)
       (when (probe-file ,var)
         (delete-file ,var)))))

(deftest test-grep-file-basic-match
  (testing "should match simple string patterns"
    (with-test-file (test-file)
      (let ((result (with-output-to-string (*standard-output*)
                      (grep-file "Hello" (namestring test-file)))))
        (ok (search "Hello world" result))
        (ok (search "Hello again" result))
        (ok (search ":2:" result))
        (ok (search ":5:" result))))))

(deftest test-grep-file-regex-pattern
  (testing "should match regex patterns"
    (with-test-file (test-file)
      (let ((result (with-output-to-string (*standard-output*)
                      (grep-file "test.*file" (namestring test-file)))))
        (ok (search "This is a test file" result))
        (ok (search ":1:" result))))))

(deftest test-grep-file-digit-pattern
  (testing "should match digit patterns"
    (with-test-file (test-file)
      (let ((result (with-output-to-string (*standard-output*)
                      (grep-file "\\d+" (namestring test-file)))))
        (ok (search "Testing 123" result))
        (ok (search ":7:" result))))))

(deftest test-grep-file-match-count
  (testing "should return correct match count"
    (with-test-file (test-file)
      (ok (= 2 (grep-file "Hello" (namestring test-file))))
      (ok (= 2 (grep-file "Testing" (namestring test-file))))
      (ok (= 1 (grep-file "\\d+" (namestring test-file)))))))

(deftest test-grep-file-no-match
  (testing "should return 0 when no matches found"
    (with-test-file (test-file)
      (ok (= 0 (grep-file "NOMATCH" (namestring test-file)))))))

(deftest test-grep-file-nonexistent-file
  (testing "should raise file-error for nonexistent file"
    (ok (signals (grep-file "pattern" "/nonexistent/file.txt")
                 'file-error))))

(deftest test-extract-toplevel-form-basic
  (testing "should extract simple top-level forms with location info"
    (let ((content "(defun foo ()
  \"A simple function\"
  (+ 1 2))

(defun bar (x)
  ;; This is a comment
  (* x 2))"))
      (let ((result1 (extract-toplevel-form content 2))
            (result2 (extract-toplevel-form content 6)))
        ;; Check text content
        (ok (string= "(defun foo ()
  \"A simple function\"
  (+ 1 2))"
                     (cdr (assoc :text result1))))
        (ok (string= "(defun bar (x)
  ;; This is a comment
  (* x 2))"
                     (cdr (assoc :text result2))))
        ;; Check location info for first form
        (ok (= 1 (cdr (assoc :start-line result1))))
        (ok (= 3 (cdr (assoc :end-line result1))))
        (ok (= 0 (cdr (assoc :start-byte result1))))
        ;; Check location info for second form
        (ok (= 5 (cdr (assoc :start-line result2))))
        (ok (= 7 (cdr (assoc :end-line result2))))))))

(deftest test-extract-toplevel-form-with-strings
  (testing "should handle strings with escaped quotes"
    (let ((content "(defvar *config*
  '(:key \"value with \\\" quote\"
    :another-key 123))"))
      (let* ((result (extract-toplevel-form content 2))
             (text (cdr (assoc :text result))))
        (ok (search "value with \\\" quote" text))
        (ok (search "*config*" text))
        ;; Check location info
        (ok (= 1 (cdr (assoc :start-line result))))
        (ok (= 3 (cdr (assoc :end-line result))))))))

(deftest test-extract-toplevel-form-truncation
  (testing "should truncate long forms and keep context around target line"
    (let* ((long-lines (loop for i from 1 to 100
                            collect (format nil "  (line-~D \"data-~D\")" i i)))
           (long-form (format nil "(defun huge-function ()~%~{~A~%~})" long-lines))
           (result (extract-toplevel-form long-form 50))
           (text (cdr (assoc :text result))))
      ;; Should be truncated
      (ok (< (length text) (length long-form)))
      ;; Should contain the target line area
      (ok (search "line-50" text))
      ;; Should contain ellipsis markers
      (ok (search "..." text))
      ;; Should have location info
      (ok (= 1 (cdr (assoc :start-line result))))
      (ok (= 102 (cdr (assoc :end-line result)))))))

(deftest test-extract-toplevel-form-not-found
  (testing "should return NIL when target line is outside any form"
    (let ((content "(defun foo ()
  (+ 1 2))

(defun bar ()
  (* 3 4))"))
      ;; Line 3 is the empty line between the two forms
      (ok (null (extract-toplevel-form content 3))))))

(deftest test-glob-to-regex
  ;; Judged by what a pattern leaves out, as git does, not by the regex text.
  (flet ((ignored-p (pattern path)
           (path-ignored-p (merge-pathnames path #P"/project/") #P"/project/"
                           (list (glob-to-regex pattern)))))
    (testing "a name matches whole path components, at any depth"
      (ok (ignored-p "log" "log"))
      (ok (ignored-p "log" "log/app.txt"))
      (ok (ignored-p "log" "api/log/app.txt"))
      (ok (not (ignored-p "log" "src/catalog.lisp")))
      (ok (not (ignored-p "out" "src/routes.lisp")))
      (ok (not (ignored-p "build" "src/builder.lisp"))))
    (testing "a wildcard stays within one component"
      (ok (ignored-p "*.o" "test.o"))
      (ok (ignored-p "*.o" "src/test.o"))
      (ok (not (ignored-p "*.o" "src/test.org"))))
    (testing "a trailing slash matches a directory and what is in it"
      (ok (ignored-p ".qlot/" ".qlot/"))
      (ok (ignored-p ".qlot/" ".qlot/dists/dep/dep.lisp"))
      (ok (ignored-p ".git/" "sub/.git/config"))
      (ok (not (ignored-p ".qlot/" "src/my.qlot/x.lisp"))))
    (testing "a slash at the start or in the middle anchors to the root"
      (ok (ignored-p "/root-only.txt" "root-only.txt"))
      (ok (not (ignored-p "/root-only.txt" "sub/root-only.txt")))
      (ok (ignored-p "log/*" "log/app.txt"))
      (ok (not (ignored-p "log/*" "api/log/app.txt"))))
    (testing "**/ matches at any depth"
      (ok (ignored-p "**/*.log" "app.log"))
      (ok (ignored-p "**/*.log" "logs/app.log")))))

(deftest glob-to-regex-reads-classes-escapes-and-a-lone-star-as-git-does
  ;; Pathnames parsed natively: a namestring would read [ and * as wildcards.
  (flet ((ignored-p (pattern path)
           (path-ignored-p (uiop:parse-native-namestring
                            (concatenate 'string "/project/" path))
                           #P"/project/"
                           (list (glob-to-regex pattern)))))
    (testing "[...] is a character class"
      (ok (ignored-p "[ab]x.lisp" "ax.lisp"))
      (ok (ignored-p "[ab]x.lisp" "bx.lisp"))
      (ok (not (ignored-p "[ab]x.lisp" "cx.lisp")))
      (ok (ignored-p "[a-c]x.lisp" "cx.lisp"))
      (ok (ignored-p "[!a]x.lisp" "bx.lisp"))
      (ok (not (ignored-p "[!a]x.lisp" "ax.lisp"))))
    (testing "a backslash makes the next character literal"
      (ok (ignored-p "\\#hash.lisp" "#hash.lisp"))
      (ok (ignored-p "\\*star.lisp" "*star.lisp"))
      (ok (not (ignored-p "\\*star.lisp" "xstar.lisp"))))
    (testing "a backslash inside a class escapes the member after it, as git reads it"
      ;; Checked with git check-ignore: [a\-c] is a, - or c, not the range \..c.
      (ok (ignored-p "[a\\-c].lisp" "-.lisp"))
      (ok (ignored-p "[a\\-c].lisp" "c.lisp"))
      (ok (not (ignored-p "[a\\-c].lisp" "b.lisp")))
      (ok (not (ignored-p "[a\\-c].lisp" "\\.lisp")))
      ;; [\]q] holds ] and q; the escaped ] does not close it.
      (ok (ignored-p "[\\]q]x.lisp" "]x.lisp"))
      (ok (ignored-p "[\\]q]x.lisp" "qx.lisp"))
      (ok (not (ignored-p "[\\]q]x.lisp" "\\x.lisp"))))
    (testing "a POSIX class inside a class, as git reads it"
      ;; Checked with git check-ignore.  Its ] does not close the class.
      (ok (ignored-p "[[:digit:]].lisp" "5.lisp"))
      (ok (not (ignored-p "[[:digit:]].lisp" "d].lisp")))
      (ok (not (ignored-p "[[:digit:]].lisp" "t].lisp")))
      (ok (ignored-p "[[:alpha:]x].lisp" "A.lisp"))
      (ok (not (ignored-p "[[:alpha:]x].lisp" "5.lisp")))
      (ok (ignored-p "[![:digit:]].lisp" "d.lisp"))
      (ok (not (ignored-p "[![:digit:]].lisp" "5.lisp")))
      (ok (ignored-p "[[:upper:][:digit:]].lisp" "A.lisp"))
      (ok (not (ignored-p "[[:upper:][:digit:]].lisp" "a.lisp")))
      (ok (ignored-p "[a[:digit:]].lisp" "a.lisp"))
      ;; An unknown class name: git's pattern then matches nothing.
      (ok (not (ignored-p "[[:foo:]].lisp" "f.lisp")))
      (ok (not (ignored-p "[[:foo:]].lisp" "].lisp")))
      ;; The first ] after [: ends it: [[:a]b:]] is the class [, :, a, then b:]].
      (ok (ignored-p "[[:a]b:]].lisp" "ab:]].lisp"))
      ;; git's isspace has no form feed.
      (ok (not (ignored-p "[[:space:]].lisp" (format nil "~C.lisp" #\Page)))))
    (testing "an unclosed [ is literal"
      (ok (ignored-p "odd[name.lisp" "odd[name.lisp")))
    (testing "dir/* matches what is in the directory, not the directory itself"
      ;; git never ignores gen/ for gen/*: a re-include under it stays reachable.
      (ok (ignored-p "gen/*" "gen/x.lisp"))
      (ok (not (ignored-p "gen/*" "gen/"))))
    (testing "a - first in a class is a member, negated or not"
      ;; git: [!-a] is anything but - and a; the / in front of it made a range.
      (ok (ignored-p "[!-a].lisp" "Z.lisp"))
      (ok (ignored-p "[!-a].lisp" "_.lisp"))
      (ok (not (ignored-p "[!-a].lisp" "-.lisp")))
      (ok (ignored-p "[-a].lisp" "-.lisp")))
    (testing "a class never matches the slash, as git's does not"
      ;; Checked with git check-ignore: a/b.lisp is kept for both.
      (ok (not (ignored-p "a[[:punct:]]b.lisp" "a/b.lisp")))
      (ok (ignored-p "a[[:punct:]]b.lisp" "a.b.lisp"))
      (ok (not (ignored-p "a[/x]b.lisp" "a/b.lisp")))
      (ok (ignored-p "a[/x]b.lisp" "axb.lisp")))
    (testing "** not after a slash is a plain *: it matches nothing too"
      ;; git: file.lisp** leaves out file.lisp itself.
      (ok (ignored-p "file.lisp**" "file.lisp"))
      (ok (ignored-p "file.lisp**" "file.lispX"))
      (ok (ignored-p "a**b.lisp" "ab.lisp")))
    (testing "dir/** likewise: everything inside, not the directory"
      (ok (ignored-p "gen/**" "gen/x.lisp"))
      (ok (ignored-p "gen/**" "gen/sub/x.lisp"))
      (ok (not (ignored-p "gen/**" "gen/"))))))

(defun %call-with-gitignore-tree (gitignore files thunk)
  "Write GITIGNORE as the .gitignore of a fresh directory holding FILES (paths
relative to it, each given a one-line Lisp body), call THUNK with the directory,
and delete it."
  (let ((root (uiop:ensure-directory-pathname
               (uiop:merge-pathnames*
                (format nil "cl-mcp-gitignore-~36R/" (random most-positive-fixnum
                                                            (make-random-state t)))
                (uiop:temporary-directory)))))
    (unwind-protect
         (progn
           (ensure-directories-exist root)
           (with-open-file (out (merge-pathnames ".gitignore" root)
                                :direction :output :if-exists :supersede)
             (write-string gitignore out))
           (dolist (file files)
             (let ((path (merge-pathnames file root)))
               (ensure-directories-exist path)
               (with-open-file (out path :direction :output :if-exists :supersede)
                 (format out "(defun probe () ~S)~%" file))))
           (funcall thunk (truename root)))
      (uiop:delete-directory-tree root :validate (lambda (path)
                                                   (search "cl-mcp-gitignore-"
                                                           (namestring path)))))))

(deftest collect-target-files-honours-negation-as-git-does
  ;; What git check-ignore said of the same tree (issue #244): a ! pattern
  ;; re-includes, the last matching pattern decides, and a file under a
  ;; directory left out stays out whatever comes after.
  (%call-with-gitignore-tree
   (format nil "*.tmp~%!keep.tmp~%*-tmp.lisp~%!keep-tmp.lisp~%gen/*~%!gen/keep.lisp~%~
                scratch/~%!scratch/keep.lisp~%[ab]x.lisp~%\\#hash.lisp~%")
   '("keep.tmp/b.lisp" "drop.tmp/c.lisp" "keep-tmp.lisp" "drop-tmp.lisp"
     "gen/keep.lisp" "gen/drop.lisp" "scratch/keep.lisp" "ax.lisp" "cx.lisp"
     "#hash.lisp" "src/main.lisp")
   (lambda (root)
     (let ((found (mapcar (lambda (path) (enough-namestring path root))
                          (collect-target-files root)))
           (project-p (project-file-predicate root)))
       (dolist (kept '("keep.tmp/b.lisp" "keep-tmp.lisp" "gen/keep.lisp" "cx.lisp"
                       "src/main.lisp"))
         (ok (member kept found :test #'string=) (format nil "~A is searched" kept))
         (ok (funcall project-p (merge-pathnames kept root))
             (format nil "~A is the project's" kept)))
       (dolist (left-out '("drop.tmp/c.lisp" "drop-tmp.lisp" "gen/drop.lisp"
                           "scratch/keep.lisp" "ax.lisp" "#hash.lisp"))
         (ok (not (member left-out found :test #'string=))
             (format nil "~A is left out" left-out))
         (ok (not (funcall project-p (merge-pathnames left-out root)))
             (format nil "~A is not the project's" left-out)))))))

(deftest collect-target-files-inherits-local-ignore-rules
  (%call-with-gitignore-tree
   (format nil "*.bak.lisp~%!keep.lisp~%")
   '(".worktrees/copy/main.lisp" ".worktrees/ok.bak.lisp" "copy/main.lisp"
     "local.lisp" "keep.lisp")
   (lambda (root)
     (labels ((rules (file text)
                (let ((path (merge-pathnames file root)))
                  (ensure-directories-exist path)
                  (with-open-file (out path :direction :output :if-exists :supersede)
                    (write-string text out)))))
       (uiop:run-program (list "git" "init" "-q" (namestring root)))
       (rules ".git/info/exclude" (format nil "/local.lisp~%/keep.lisp~%"))
       (rules ".worktrees/.gitignore" (format nil "/copy/~%!ok.bak.lisp~%"))
       (let ((files (mapcar (lambda (p) (enough-namestring p root)) (collect-target-files root))))
         (ok (equal '(".worktrees/ok.bak.lisp" "copy/main.lisp" "keep.lisp")
                    (sort files #'string<))))
       (dolist (explicit '(".worktrees/copy/" ".worktrees/copy/main.lisp"))
         (ok (= 1 (length (collect-target-files (merge-pathnames explicit root))))))))))

(deftest collect-target-files-reads-native-ignore-paths
  (%call-with-gitignore-tree
   "" '("checkout/keep.lisp" "checkout/drop.lisp")
   (lambda (root)
     (let ((old (merge-pathnames "checkout/" root))
           (dir (merge-pathnames (uiop:parse-unix-namestring "project[old]/") root)))
       (rename-file old dir)
       (with-open-file (stream (merge-pathnames ".gitignore" dir) :direction :output)
         (write-line "drop.lisp" stream))
       (ok (equal (list (merge-pathnames "keep.lisp" dir)) (collect-target-files dir)))))))

(deftest collect-target-files-skips-symlinked-working-tree-rules
  (%call-with-gitignore-tree
   "hidden.lisp" '("src/hidden.lisp" "src/keep.lisp")
   (lambda (root)
     (rename-file (merge-pathnames ".gitignore" root) (merge-pathnames "rules" root))
     (uiop:run-program (list "ln" "-s" "../rules"
                             (uiop:native-namestring (merge-pathnames "src/.gitignore" root))))
     (ok (= 2 (length (collect-target-files root)))))))

(defun %check-against-git (gitignore kept left-out)
  "Write a tree of KEPT and LEFT-OUT files under GITIGNORE and check that both
the walk and the project-file predicate keep exactly KEPT, as git check-ignore
said of the same tree."
  (%call-with-gitignore-tree
   gitignore (append kept left-out)
   (lambda (root)
     (let ((found (mapcar (lambda (path) (enough-namestring path root))
                          (collect-target-files root)))
           (project-p (project-file-predicate root)))
       (dolist (file kept)
         (ok (and (member file found :test #'string=)
                  (funcall project-p (merge-pathnames file root)))
             (format nil "~S keeps ~A" gitignore file)))
       (dolist (file left-out)
         (ok (not (or (member file found :test #'string=)
                      (funcall project-p (merge-pathnames file root))))
             (format nil "~S leaves out ~A" gitignore file)))))))

(deftest a-re-included-directory-does-not-re-include-what-a-pattern-leaves-out
  ;; A pattern matched its path's descendants too, harmless while every pattern
  ;; excluded; once a later ! decides, !dir/ took back everything under dir,
  ;; even files a pattern of their own left out.  git matches a pattern against
  ;; the path itself and leaves containment to the directories above it.
  (testing "the whitelist idiom"
    (%check-against-git (format nil "*~%!*/~%!*.lisp~%")
                        '("a.lisp" "src/b.lisp" "src/deep/c.lisp")
                        '("src/foo.asd" "src/deep/x.ros")))
  (testing "a directory re-included under a file pattern"
    (%check-against-git (format nil "*.ros~%!scripts/~%")
                        '("scripts/a.lisp")
                        '("scripts/a.ros"))
    (%check-against-git (format nil "*.lisp~%!src~%")
                        '("src/main.asd")
                        '("src/main.lisp")))
  (testing "build/* then !build/"
    (%check-against-git (format nil "build/*~%!build/~%")
                        '("other/x.lisp")
                        '("build/x.lisp" "build/sub/y.lisp")))
  (testing "gen/** then !gen/keep.lisp"
    (%check-against-git (format nil "gen/**~%!gen/keep.lisp~%")
                        '("gen/keep.lisp")
                        '("gen/drop.lisp")))
  (testing "a line that is no regular expression costs only itself"
    ;; [z-a] made CL-PPCRE signal, which dropped every pattern of the file.
    (%check-against-git (format nil "[z-a]x.lisp~%*.tmp~%")
                        '("ax.lisp")
                        '("drop.tmp/a.lisp")))
  (testing "a line that is only ! takes nothing back"
    (%check-against-git (format nil "build/~%!~%")
                        '("src/a.lisp")
                        '("build/x.lisp"))))

(deftest test-collect-target-files
  (testing "should collect .lisp, .asd, and .ros files from project"
    (let ((files (collect-target-files
                  (asdf:system-source-directory :cl-mcp))))
      ;; Should find at least the main source files
      (ok (>= (length files) 2))
      ;; All files should have target extensions
      (ok (every (lambda (f)
                   (member (pathname-type f) '("lisp" "asd" "ros")
                           :test #'string-equal))
                 files))
      ;; Should not include .git directory files
      (ok (notany (lambda (f)
                    (search ".git" (namestring f)))
                  files)))))

(deftest test-target-file-p
  (testing "should identify target file extensions"
    (ok (target-file-p #P"/path/to/file.lisp"))
    (ok (target-file-p #P"/path/to/system.asd"))
    (ok (target-file-p #P"/path/to/script.ros"))
    (ok (not (target-file-p #P"/path/to/file.txt")))
    (ok (not (target-file-p #P"/path/to/file.fasl")))
    (ok (not (target-file-p #P"/path/to/file")))))

(deftest test-path-ignored-p
  (testing "should match paths against ignore patterns"
    (let ((patterns (list "[^/]*\\.o"           ; *.o
                         "\\.git/.*"            ; .git/
                         "(?:.*/|)[^/]*\\.log"))) ; **/*.log
      (ok (path-ignored-p #P"/project/test.o" #P"/project/" patterns))
      (ok (path-ignored-p #P"/project/.git/config" #P"/project/" patterns))
      (ok (path-ignored-p #P"/project/logs/app.log" #P"/project/" patterns))
      (ok (not (path-ignored-p #P"/project/src/main.lisp" #P"/project/" patterns))))))

(deftest test-extract-package-for-line
  (testing "should extract package name from in-package forms"
    (let ((content "(uiop:define-package test
  (:use #:cl))
(in-package #:test)

(defun foo ()
  (+ 1 2))

(in-package :another-package)

(defun bar ()
  (* 3 4))"))
      (ok (string= "TEST" (extract-package-for-line content 5)))
      (ok (string= "ANOTHER-PACKAGE" (extract-package-for-line content 10)))
      ;; Before any in-package declaration
      (ok (null (extract-package-for-line content 1))))))

(deftest test-semantic-grep
  (testing "should search across project files and return structured results"
    (let ((results (semantic-grep
                    (asdf:system-source-directory :cl-mcp)
                    "defun grep-file")))
      ;; Should find at least the grep-file function
      (ok (>= (length results) 1))
      ;; Each result should have the required keys
      (let ((result (first results)))
        (ok (assoc :file result))
        (ok (assoc :line result))
        (ok (assoc :match result))
        (ok (assoc :package result))
        (ok (assoc :form result))
        ;; New location fields
        (ok (assoc :form-start-line result))
        (ok (assoc :form-end-line result))
        (ok (assoc :form-start-byte result))
        (ok (assoc :form-end-byte result))
        ;; Package should be CL-MCP/SRC/UTILS/CLGREP
        (ok (string= "CL-MCP/SRC/UTILS/CLGREP" (cdr (assoc :package result))))
        ;; Form should contain the function definition
        (ok (search "defun grep-file" (cdr (assoc :form result))))
        ;; Location sanity checks
        (ok (<= (cdr (assoc :form-start-line result))
                (cdr (assoc :line result))))
        (ok (>= (cdr (assoc :form-end-line result))
                (cdr (assoc :line result))))
        (ok (< (cdr (assoc :form-start-byte result))
               (cdr (assoc :form-end-byte result))))
        ;; Form type and name fields
        (ok (assoc :form-type result))
        (ok (assoc :form-name result))
        (ok (string= "defun" (cdr (assoc :form-type result))))
        (ok (string= "grep-file" (cdr (assoc :form-name result))))))))

(deftest test-extract-form-type-and-name
  (testing "should extract form type and name from various form types"
    ;; defun
    (let ((result (extract-form-type-and-name "(defun foo (x) (+ x 1))")))
      (ok (string= "defun" (cdr (assoc :type result))))
      (ok (string= "foo" (cdr (assoc :name result)))))
    ;; defmethod with specializers
    (let ((result (extract-form-type-and-name "(defmethod bar ((x string)) x)")))
      (ok (string= "defmethod" (cdr (assoc :type result))))
      (ok (string= "bar" (cdr (assoc :name result)))))
    ;; defvar
    (let ((result (extract-form-type-and-name "(defvar *my-var* 42)")))
      (ok (string= "defvar" (cdr (assoc :type result))))
      (ok (string= "*my-var*" (cdr (assoc :name result)))))
    ;; defclass
    (let ((result (extract-form-type-and-name "(defclass my-class () ())")))
      (ok (string= "defclass" (cdr (assoc :type result))))
      (ok (string= "my-class" (cdr (assoc :name result)))))
    ;; Any other head with a symbol after it is named by it, untyped (#322)
    (let ((result (extract-form-type-and-name "(my-custom-form foo)")))
      (ok (string= "my-custom-form" (cdr (assoc :type result))))
      (ok (string= "foo" (cdr (assoc :name result))))
      (ok (cdr (assoc :untyped result))))
    ;; Non-form string
    (ok (null (extract-form-type-and-name "just some text"))))
  (testing "should classify user-defined defining macros by DEF/DEFINE- prefix"
    ;; A DSL macro that is not, and should not need to be, whitelisted.
    (let ((result (extract-form-type-and-name
                   "(define-rule non-empty (s) \"doc\" (plusp (length s)))")))
      (ok (string= "define-rule" (cdr (assoc :type result))))
      (ok (string= "non-empty" (cdr (assoc :name result)))))
    ;; Bare DEF prefix, no hyphen.
    (let ((result (extract-form-type-and-name "(defthing foo 1)")))
      (ok (string= "defthing" (cdr (assoc :type result))))
      (ok (string= "foo" (cdr (assoc :name result)))))
    ;; in-package is the whitelist entry no prefix rule would ever catch.
    (let ((result (extract-form-type-and-name "(in-package #:foo)")))
      (ok (string= "in-package" (cdr (assoc :type result))))
      (ok (string= "#:foo" (cdr (assoc :name result)))))
    ;; A wrapper is no definition: no name, marked so its children are
    ;; looked into (#322).
    (let ((result (extract-form-type-and-name "(let ((x 1)) x)")))
      (ok (null (cdr (assoc :name result))))
      (ok (cdr (assoc :wrapper result)))))
  (testing "should classify package-qualified defining macro heads"
    ;; A DSL macro reached through its package. The qualifier is dropped so the
    ;; type equals what a caller filters on and what %DEFINITION-NAMES reports
    ;; for the same form -- it reads the head as a symbol, so it only ever sees
    ;; the SYMBOL-NAME.
    (let ((result (extract-form-type-and-name
                   "(routes:define-rule non-empty (s) \"doc\" (plusp (length s)))")))
      (ok (string= "define-rule" (cdr (assoc :type result))))
      (ok (string= "non-empty" (cdr (assoc :name result)))))
    ;; Internal symbol, double colon.
    (let ((result (extract-form-type-and-name "(routes::defthing foo 1)")))
      (ok (string= "defthing" (cdr (assoc :type result))))
      (ok (string= "foo" (cdr (assoc :name result)))))
    ;; This repository's own .asd files use a qualified head.
    (let ((result (extract-form-type-and-name
                   "(asdf:defsystem \"cl-mcp\" :class :package-inferred-system)")))
      (ok (string= "defsystem" (cdr (assoc :type result))))
      (ok (string= "\"cl-mcp\"" (cdr (assoc :name result)))))
    ;; A whitelist entry reached through its package classifies too.
    (let ((result (extract-form-type-and-name "(cl:defun foo (x) x)")))
      (ok (string= "defun" (cdr (assoc :type result))))
      (ok (string= "foo" (cdr (assoc :name result)))))
    ;; Package names routinely carry slashes -- this repository is a
    ;; package-inferred system, so every one of its own packages does -- and
    ;; dots are just as legal a constituent character.
    (let ((result (extract-form-type-and-name
                   "(cl-mcp/src/dsl:define-rule foo (x) x)")))
      (ok (string= "define-rule" (cdr (assoc :type result))))
      (ok (string= "foo" (cdr (assoc :name result)))))
    (let ((result (extract-form-type-and-name "(my.dsl::defthing foo 1)")))
      (ok (string= "defthing" (cdr (assoc :type result))))
      (ok (string= "foo" (cdr (assoc :name result)))))
    ;; A qualified head that is not a definition is untyped, its qualifier
    ;; dropped as for a definer (#322).
    (dolist (text '("(routes:apply-rules x)" "(cl-mcp/src/dsl:apply-rules x)"))
      (let ((result (extract-form-type-and-name text)))
        (ok (string= "apply-rules" (cdr (assoc :type result))) text)
        (ok (cdr (assoc :untyped result)) text)))
    ;; A keyword head is not a package qualifier: .asd component forms such as
    ;; (:file \"main\") must keep parsing as non-definitions.
    (ok (null (extract-form-type-and-name "(:file \"main\")")))))

(deftest test-semantic-grep-form-type-filter
  (testing "should filter results by form type"
    ;; Search for all forms containing "defun" - should find defun forms
    (let ((results (semantic-grep
                    (asdf:system-source-directory :cl-mcp)
                    "grep-file"
                    :form-types '("defun"))))
      (ok (>= (length results) 1))
      ;; All results should be defun forms
      (ok (every (lambda (r) (string= "defun" (cdr (assoc :form-type r))))
                 results)))
    ;; Search with non-matching form type should return empty
    (let ((results (semantic-grep
                    (asdf:system-source-directory :cl-mcp)
                    "grep-file"
                    :form-types '("defclass"))))
      (ok (= 0 (length results))))))

(defparameter *dsl-file-content*
  "(in-package #:clgrep-dsl-demo)

(define-rule non-empty (s)
  \"value must be a non-empty string\"
  (probe-value s))

(defun probe-value (s)
  (and (stringp s) (plusp (length s))))
"
  "A DSL-style source file whose top-level forms use a user-defined
   defining macro that is not in *KNOWN-FORM-TYPES*.")

(defmacro with-temp-dsl-project ((var &optional (content '*dsl-file-content*))
                                 &body body)
  "Create a temp directory holding CONTENT as one DSL source file.
   Binds the directory pathname to VAR, executes BODY, then cleans up."
  `(let ((,var (uiop:ensure-directory-pathname
                (merge-pathnames
                 (format nil "clgrep-dsl-~A-~A/"
                         (get-universal-time) (random 1000000))
                 (uiop:temporary-directory)))))
     (unwind-protect
         (progn
           (ensure-directories-exist ,var)
           (with-open-file (out (merge-pathnames "rules.lisp" ,var)
                                :direction :output :if-exists :supersede)
             (write-string ,content out))
           ,@body)
       (when (uiop:directory-exists-p ,var)
         (uiop:delete-directory-tree ,var :validate t)))))

(deftest test-semantic-grep-user-defined-form-type
  (with-temp-dsl-project (dir)
    (testing "user-defined defining macros are classified, not reported as NIL"
      (let ((results (semantic-grep dir "probe-value" :include-form nil)))
        (ok (= 2 (length results)))
        (ok (every (lambda (r) (cdr (assoc :form-type r))) results)
            "no result has a NIL form-type")
        (let ((rule (find "define-rule" results
                          :key (lambda (r) (cdr (assoc :form-type r)))
                          :test #'equal)))
          (ok rule "the define-rule form is classified")
          (ok (string= "non-empty" (cdr (assoc :form-name rule)))))))
    (testing "form-types filters on a user-defined type"
      (let ((results (semantic-grep dir "probe-value"
                                    :form-types '("define-rule")
                                    :include-form nil)))
        (ok (= 1 (length results)))
        (ok (string= "define-rule" (cdr (assoc :form-type (first results)))))
        (ok (string= "non-empty" (cdr (assoc :form-name (first results)))))))
    (testing "form-types still excludes the rows of other types"
      (let ((results (semantic-grep dir "probe-value"
                                    :form-types '("defun")
                                    :include-form nil)))
        (ok (= 1 (length results)))
        (ok (string= "probe-value" (cdr (assoc :form-name (first results)))))))
    (testing "form-types with an absent type returns nothing"
      (ok (null (semantic-grep dir "probe-value"
                               :form-types '("define-endpoint")
                               :include-form nil))))))

(deftest search-respects-symbol-escapes-and-dispatch-boundaries
  (dolist (token '("foo#|bar|" "|left( ; #|suffix" "a\\(" "a\\ #|x)|" "|a\\|(|"))
    (let* ((first (format nil "(defun before () '~A)" token))
           (text (format nil "~A~C~%#| #| ( |# ) |#~C~%(defun after () 2)"
                         first #\Return #\Return))
           (forms (scan-toplevel-forms text)))
      (ok (equal '(1 3) (mapcar #'toplevel-form-start-line forms)) token)
      (ok (eql (length first) (toplevel-form-end-pos (first forms))))
      (ok (notany #'toplevel-form-unterminated-p forms))))
  (with-temp-dsl-project (dir (format nil "(defun before () 'foo#|bar|)~%(defun after () 2)"))
    (let ((results (semantic-grep dir "after" :include-form nil)))
      (ok (= 1 (length results)))
      (ok (equal "after" (cdr (assoc :form-name (first results)))))
      (ok (null (assoc :unterminated (first results)))))))

(deftest test-scan-toplevel-forms-keeps-unterminated-form
  (testing "a form still open at EOF is returned, flagged, and spans to the end"
    (let* ((content (format nil "(defun a ()~%  (list 1))~%~%(defun b ()~%  (list 2)~%~%~
                                 (defun c ()~%  (list 3))~%"))
           (forms (scan-toplevel-forms content)))
      (ok (= 2 (length forms)) "a closes; b swallows c, so two forms")
      (let ((a (first forms))
            (b (second forms)))
        (ok (null (toplevel-form-unterminated-p a)))
        (ok (= 1 (toplevel-form-start-line a)))
        (ok (toplevel-form-unterminated-p b))
        (ok (= 4 (toplevel-form-start-line b)))
        (ok (= (length content) (toplevel-form-end-pos b))
            "an unterminated form ends where the input ends")
        (ok (= 8 (toplevel-form-end-line b))
            "and its line range ends on the swallowed definition's last line"))))
  (testing "EOF inside a string still yields the enclosing form, flagged"
    (let ((forms (scan-toplevel-forms
                  (format nil "(defun a ()~%  \"never closed~%(defun b () 1)~%"))))
      (ok (= 1 (length forms)))
      (ok (toplevel-form-unterminated-p (first forms)))))
  (testing "EOF inside a block comment does the same"
    (let ((forms (scan-toplevel-forms
                  (format nil "(defun a ()~%  #| never closed~%(defun b () 1)~%"))))
      (ok (= 1 (length forms)))
      (ok (toplevel-form-unterminated-p (first forms)))))
  (testing "without a trailing newline the end line is still the last content line"
    (let ((forms (scan-toplevel-forms "(defun a ()")))
      (ok (= 1 (length forms)))
      (ok (toplevel-form-unterminated-p (first forms)))
      (ok (= 1 (toplevel-form-end-line (first forms))))))
  (testing "a balanced input flags nothing"
    (let ((forms (scan-toplevel-forms (format nil "(defun a () 1)~%(defun b () 2)~%"))))
      (ok (= 2 (length forms)))
      (ok (notany #'toplevel-form-unterminated-p forms)))))

(defparameter *broken-dsl-file-content* "(in-package #:clgrep-dsl-demo)

(defun before-break (s)
  (probe-value s))

(defun swallowing (s)
  (probe-value s)

(defun after-break (s)
  (probe-value s))
"
  "The ) closing SWALLOWING's body (line 7) is missing, so it swallows AFTER-BREAK.")

(deftest test-semantic-grep-reports-matches-inside-an-unterminated-form
  (with-temp-dsl-project (dir *broken-dsl-file-content*)
    (let ((results (semantic-grep dir "probe-value" :include-form nil)))
      (testing "the match below the breakage is not dropped"
        (ok (= 3 (length results)))
        (ok (member 10 (mapcar (lambda (r) (cdr (assoc :line r))) results))
            "line 10 sits inside the swallowed definition"))
      (testing "matches inside the unterminated form are flagged, the one before it is not"
        (let ((before (find 4 results :key (lambda (r) (cdr (assoc :line r)))))
              (inside (find 10 results :key (lambda (r) (cdr (assoc :line r))))))
          (ok (null (assoc :unterminated before)) "healthy results carry no key at all")
          (ok (eq t (cdr (assoc :unterminated inside))))
          (ok (string= "swallowing" (cdr (assoc :form-name inside)))
              "attributed to the form that swallowed it, by design"))))))

(defparameter *qualified-dsl-file-content*
  "(in-package #:clgrep-dsl-demo)

(routes:define-rule non-empty (s)
  \"value must be a non-empty string\"
  (probe-value s))

(routes::define-endpoint probe (s)
  (probe-value s))

(cl-mcp/src/dsl:define-guard slashy (s)
  (probe-value s))

(cl:defun helper (s)
  (probe-value s))

(defun probe-value (s)
  (and (stringp s) (plusp (length s))))
"
  "A DSL-style source file whose defining macros are reached through their
   package, the way a caller outside the DSL's package must write them.
   Covers a plain package name, a double-colon head, a slash-delimited
   package name, and a standard defining macro that is itself qualified.")

(deftest test-semantic-grep-package-qualified-form-type
  (with-temp-dsl-project (dir *qualified-dsl-file-content*)
    (testing "package-qualified defining macros are classified, not NIL"
      (let ((results (semantic-grep dir "probe-value" :include-form nil)))
        (ok (= 5 (length results)))
        (ok (every (lambda (r) (cdr (assoc :form-type r))) results)
            "no result has a NIL form-type")
        (ok (every (lambda (r) (cdr (assoc :signature r))) results)
            "a row a form-types filter admits must carry a signature")))
    (testing "form-types matches the unqualified type name"
      ;; The caller filters on DEFINE-RULE, not ROUTES:DEFINE-RULE: the
      ;; qualifier is a property of the call site, not of the form's type.
      (let ((results (semantic-grep dir "probe-value"
                                    :form-types '("define-rule")
                                    :include-form nil)))
        (ok (= 1 (length results)))
        (ok (string= "define-rule" (cdr (assoc :form-type (first results)))))
        (ok (string= "non-empty" (cdr (assoc :form-name (first results)))))))
    (testing "a double-colon head classifies the same way"
      (let ((results (semantic-grep dir "probe-value"
                                    :form-types '("define-endpoint")
                                    :include-form nil)))
        (ok (= 1 (length results)))
        (ok (string= "probe" (cdr (assoc :form-name (first results)))))))
    (testing "a slash-delimited package name classifies the same way"
      ;; Every package in this repository is slash-delimited, so this is the
      ;; shape a caller here would actually write.
      (let ((results (semantic-grep dir "probe-value"
                                    :form-types '("define-guard")
                                    :include-form nil)))
        (ok (= 1 (length results)))
        (ok (string= "slashy" (cdr (assoc :form-name (first results)))))))
    (testing "a qualified and a bare head share one type"
      (let* ((results (semantic-grep dir "probe-value"
                                     :form-types '("defun")
                                     :include-form nil))
             (names (sort (mapcar (lambda (r) (cdr (assoc :form-name r)))
                                  results)
                          #'string<)))
        (ok (= 2 (length results)))
        (ok (equal '("helper" "probe-value") names))
        (ok (every (lambda (r) (cdr (assoc :signature r))) results)
            "the qualified defun keeps its signature")))))

(deftest test-extract-form-signature
  (testing "should extract signatures from various form types"
    ;; defun with parameters
    (ok (string= "(foo x y &key z)"
                 (extract-form-signature "(defun foo (x y &key z) (+ x y z))")))
    ;; defun with no parameters
    (ok (string= "(bar)"
                 (extract-form-signature "(defun bar () nil)")))
    ;; defmethod with specializers
    (ok (string= "(emit (logger json-logger) event &key stream)"
                 (extract-form-signature "(defmethod emit ((logger json-logger) event &key stream) body)")))
    ;; defvar
    (ok (string= "*my-var*"
                 (extract-form-signature "(defvar *my-var* 42)")))
    ;; defclass with superclass
    (ok (string= "(my-class parent-class)"
                 (extract-form-signature "(defclass my-class (parent-class) ())")))
    ;; defclass without superclass
    (ok (string= "empty-class"
                 (extract-form-signature "(defclass empty-class () ())")))
    ;; defstruct
    (ok (string= "my-struct"
                 (extract-form-signature "(defstruct my-struct field1 field2)")))
    ;; Non-recognized form
    (ok (null (extract-form-signature "(my-custom-form foo)"))))
  (testing "a deftest has no lambda list, so its signature is its name (issue #260)"
    ;; DEFTEST was listed with the definers that take a lambda list, so the
    ;; first body form was printed as one: a test wrapped in one LET* or
    ;; TESTING block came back whole as its "signature".
    (ok (string= "find-total-topup-limit"
                 (extract-form-signature
                  (format nil "(deftest find-total-topup-limit~%  ~
                               (let* ((money (make-money))~%         ~
                               (limit (make-limit money)))~%    ~
                               (ok (eq limit (find-limit money)))))"))))
    (ok (string= "create-limit"
                 (extract-form-signature
                  (format nil "(deftest create-limit~%  ~
                               (testing \"entire period\"~%    (ok t))~%  ~
                               (testing \"range\"~%    (ok t)))"))))
    (ok (string= "empty-test" (extract-form-signature "(deftest empty-test)"))
        "a deftest with no body at all"))
  (testing "should extract signatures from package-qualified heads"
    ;; EXTRACT-FORM-TYPE-AND-NAME reports DEFUN for (CL:DEFUN ...), so the
    ;; signature scan has to look past the qualifier it dropped. Otherwise a row
    ;; that a form_types filter admits carries no signature at all.
    (ok (string= "(foo x y)"
                 (extract-form-signature "(cl:defun foo (x y) x)")))
    ;; (ROVE:DEFTEST ...) is the everyday case: rove is commonly qualified
    ;; rather than :USEd into the test package.  It has no lambda list, so
    ;; once recognized through its qualifier it is named alone (issue #260).
    (ok (string= "my-test"
                 (extract-form-signature "(rove:deftest my-test (ok t))")))
    (ok (string= "(emit (l json) e)"
                 (extract-form-signature "(cl:defmethod emit ((l json) e) e)")))
    ;; defclass takes a separate branch and needs the same treatment.
    (ok (string= "(k p)" (extract-form-signature "(cl:defclass k (p) ())")))
    ;; A package name with a dot or a slash reaches the same path.
    (ok (string= "(mac a b)"
                 (extract-form-signature "(my.lib::defmacro mac (a b) a)")))
    ;; Types outside those two branches already returned the bare name.
    (ok (string= "foo"
                 (extract-form-signature "(routes:define-rule foo (x) x)"))))
  (testing "should extract signatures whatever the case of the head"
    ;; EXTRACT-FORM-TYPE-AND-NAME downcases the type it reports, so a scan
    ;; anchored on that type has to ignore case or it cannot find the head in a
    ;; source that spells it any other way.
    (ok (string= "(foo x y)"
                 (extract-form-signature "(CL:DEFUN foo (x y) x)")))
    (ok (string= "(foo x y)"
                 (extract-form-signature "(DEFUN foo (x y) x)")))
    (ok (string= "(foo x)" (extract-form-signature "(Defun foo (x) x)")))
    (ok (string= "(k p)" (extract-form-signature "(CL:DEFCLASS k (p) ())")))
    (ok (string= "my-test"
                 (extract-form-signature "(ROVE:DEFTEST my-test (ok t))")))
    ;; Only the head is matched case-insensitively: the name is reported with
    ;; the case the source used.
    (ok (string= "(FOO X Y)"
                 (extract-form-signature "(DEFUN FOO (X Y) X)")))))

(deftest test-semantic-grep-signature-field
  (testing "should include signature in results"
    (let ((results (semantic-grep
                    (asdf:system-source-directory :cl-mcp)
                    "defun grep-file"
                    :form-types '("defun"))))
      (ok (>= (length results) 1))
      (let ((result (first results)))
        ;; Should have signature field
        (ok (assoc :signature result))
        ;; Signature should contain function name and parameters
        (ok (search "grep-file" (cdr (assoc :signature result))))))))

(deftest test-semantic-grep-include-form
  (testing "should omit form when :include-form is nil"
    (let ((results (semantic-grep
                    (asdf:system-source-directory :cl-mcp)
                    "defun grep-file"
                    :form-types '("defun")
                    :include-form nil)))
      (ok (>= (length results) 1))
      (let ((result (first results)))
        ;; Should NOT have :form field
        (ok (null (assoc :form result)))
        ;; Should still have signature
        (ok (assoc :signature result)))))
  (testing "should include form when :include-form is t (default)"
    (let ((results (semantic-grep
                    (asdf:system-source-directory :cl-mcp)
                    "defun grep-file"
                    :form-types '("defun")
                    :include-form t)))
      (ok (>= (length results) 1))
      (let ((result (first results)))
        ;; Should have :form field
        (ok (assoc :form result))
        ;; Should also have signature
        (ok (assoc :signature result))))))
