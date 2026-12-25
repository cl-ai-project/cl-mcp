;;;; tests/utils/paths-test.lisp
;;;;
;;;; Tests for cl-mcp/src/utils/paths — the project-root access control layer.
;;;; These functions are the security boundary for every file-touching tool, so
;;;; the suite focuses on:
;;;;   - rejecting paths outside *project-root*
;;;;   - rejecting symlink-based traversal
;;;;   - rejecting overly-broad project roots (/, /tmp/, /home/)

(defpackage #:cl-mcp/tests/utils/paths-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/project-root
                #:*project-root*)
  (:import-from #:cl-mcp/src/utils/sanitize #:sanitize-error-message)
  (:import-from #:cl-mcp/src/utils/paths
                #:path-inside-p
                #:canonical-path
                #:allowed-read-path
                #:*session-source-directories*
                #:worker-asd-directory
                #:ensure-write-path
                #:resolve-path-in-project
                #:resolve-readable-path
                #:resolve-readable-tree
                #:broad-root-p
                #:discover-asd-in-project
                #:native-path-namestring
                #:normalize-path-for-display))

(in-package #:cl-mcp/tests/utils/paths-test)

(defun call-with-temp-project-root (thunk)
  "Bind *project-root* to a fresh temp directory for the duration of THUNK."
  (let* ((dir (uiop:ensure-directory-pathname
               (format nil "/tmp/cl-mcp-paths-test-~A/" (random 1000000))))
         (real-dir (progn (ensure-directories-exist dir) (truename dir))))
    (unwind-protect
         (let ((*project-root* real-dir))
           (funcall thunk real-dir))
      (uiop:delete-directory-tree real-dir :validate t :if-does-not-exist :ignore))))

(deftest path-inside-p-basic
 (testing "path-inside-p returns T for child paths"
  (ok (path-inside-p #P"/tmp/foo/bar" #P"/tmp/"))
  (ok (path-inside-p #P"/tmp/foo/bar/baz.txt" #P"/tmp/foo/")))
 (testing "path-inside-p returns NIL for sibling/outside paths"
  (ok (not (path-inside-p #P"/etc/passwd" #P"/tmp/")))
  (ok (not (path-inside-p #P"/tmp-other/x" #P"/tmp/"))))
 (testing "path-inside-p tolerates NIL inputs without erroring"
  (ok (not (path-inside-p nil #P"/tmp/")))
  (ok (not (path-inside-p #P"/tmp/foo" nil)))))

(deftest canonical-path-merges-relative
 (testing "relative paths are merged against *project-root*"
  (call-with-temp-project-root
   (lambda (root)
     (let ((abs (canonical-path "subdir/file.txt")))
       (ok (uiop:absolute-pathname-p abs))
       (ok (path-inside-p abs root)))))))

(deftest canonical-path-honors-relative-to
 (testing "relative-to overrides *project-root* base"
  (call-with-temp-project-root
   (lambda (root)
     (declare (ignore root))
     (let* ((alt-base #P"/var/tmp/")
            (abs (canonical-path "x" :relative-to alt-base)))
       (ok (path-inside-p abs alt-base)))))))

(deftest missing-search-root-reports-the-path
  (call-with-temp-project-root
   (lambda (root)
     (let ((*project-root* (merge-pathnames "gone/" root)))
       (let ((message (handler-case (progn (resolve-readable-tree nil) nil)
                        (error (e) (princ-to-string e)))))
         (ok (and message (search "Path does not exist" message)))
         (ok (and message (search "gone" message))))))))

(deftest allowed-read-path-accepts-project-files
 (testing "files inside the project root are allowed"
  (call-with-temp-project-root
   (lambda (root)
     (let ((target (merge-pathnames "ok.txt" root)))
       (with-open-file (s target :direction :output :if-exists :supersede)
         (write-string "hi" s))
       (ok (allowed-read-path target)))))))

(deftest allowed-read-path-rejects-outside
 (testing "paths outside project root and ASDF dirs return NIL"
  (call-with-temp-project-root
   (lambda (root)
     (declare (ignore root))
     (ok (null (allowed-read-path #P"/etc/passwd")))))))

(deftest worker-asd-directory-needs-a-physical-definition
  (call-with-temp-project-root
   (lambda (root)
     (let* ((dir (merge-pathnames (uiop:parse-unix-namestring "日本語 [1]/") root))
            (definition (merge-pathnames "example.asd" dir))
            (alias (merge-pathnames "alias.asd" dir))
            (other (merge-pathnames "example.lisp" dir)))
       (flet ((checked (path)
                (worker-asd-directory (native-path-namestring path)
                                      (native-path-namestring dir))))
         (ensure-directories-exist definition)
         (dolist (file (list definition other))
           (with-open-file (out file :direction :output :if-exists :error)
             (write-line "(error \"This file must not be evaluated\")" out)))
         (sb-posix:symlink (native-path-namestring definition) (native-path-namestring alias))
         (ok (equal (truename dir) (checked definition)))
         ;; JSON decoders can return a string with a fill pointer.
         (let* ((text (native-path-namestring definition))
                (json (make-array (length text) :element-type 'character
                                                :fill-pointer t :initial-contents text)))
           (ok (equal (truename dir) (worker-asd-directory json (native-path-namestring dir))))
           (ok (null (worker-asd-directory json (native-path-namestring root))))
           (ok (null (worker-asd-directory json nil))))
         (ok (null (checked #P"example.asd")))
         (ok (null (checked other)))
         (ok (null (checked alias)))
         (ok (null (checked (merge-pathnames "missing.asd" dir))))
         (delete-file definition)
         (ok (null (checked alias))))))))

(deftest session-source-directory-cannot-be-redirected
  (call-with-temp-project-root
   (lambda (base)
     (let* ((*project-root* (merge-pathnames "app/" base))
            (source (merge-pathnames "lib/" base))
            (link (native-path-namestring (merge-pathnames "lib" base)))
            (other (merge-pathnames "other/" base))
            (file (merge-pathnames "private.lisp" other)))
       (ensure-directories-exist *project-root*)
       (ensure-directories-exist source)
       (ensure-directories-exist file)
       (with-open-file (out file :direction :output :if-exists :error)
         (write-line ";; not a dependency" out))
       (let ((*session-source-directories* (list (truename source))))
         (ok (equal source (resolve-readable-tree source)))
         (uiop:delete-empty-directory source)
         (sb-posix:symlink (native-path-namestring other) link)
         (unwind-protect
              (let ((redirected (merge-pathnames "private.lisp" source)))
                (ok (equal file (truename redirected)))
                (ok (null (allowed-read-path redirected)))
                (ok (handler-case (progn (resolve-readable-tree source) nil)
                      (error (e) (search "outside project root" (princ-to-string e))))))
           (sb-posix:unlink link)))))))

(deftest read-check-leaves-asdf-load-state-alone
  (call-with-temp-project-root
   (lambda (base)
     (let* ((*project-root* (merge-pathnames "project/" base))
            (local (merge-pathnames "local.lisp" *project-root*))
            (outside (merge-pathnames "other.lisp" base))
            (definition (asdf:system-source-file (asdf:registered-system "cl-mcp")))
            (target (asdf:registered-system "cl-mcp/src/utils/paths")))
       (ensure-directories-exist local)
       (dolist (path (list local outside))
         (with-open-file (stream path :direction :output :if-exists :error)
           (write-line ";; fixture" stream)))
       (flet ((load-state ()
                (multiple-value-list (asdf/action:component-operation-time 'asdf:load-op target)))
              (check (path expected)
                (let* ((searches 0)
                       (asdf:*system-definition-search-functions*
                         (cons (lambda (name) (declare (ignore name)) (incf searches) nil)
                               asdf:*system-definition-search-functions*)))
                  (asdf/session:with-asdf-session (:override t :override-cache t)
                    (ok (equal expected (allowed-read-path path))))
                  (ok (zerop searches) (format nil "no ASDF searches for ~A" path)))))
         (let ((before (load-state)))
           (ok (second before) "the paths system started loaded")
           (check local (truename local))
           (check definition (truename definition))
           (check outside nil)
           (ok (equal before (load-state)))))))))

(deftest ensure-write-path-rejects-outside-project
 (testing "ensure-write-path signals when target escapes project root"
  (call-with-temp-project-root
   (lambda (root)
     (declare (ignore root))
     (ok (handler-case
             (progn (ensure-write-path "/etc/cl-mcp-evil") nil)
           (error () t))
      "absolute path outside project must error")))))

(deftest ensure-write-path-accepts-relative
 (testing "relative path under project root resolves and is returned absolute"
  (call-with-temp-project-root
   (lambda (root)
     (let ((abs (ensure-write-path "newfile.txt")))
       (ok (uiop:absolute-pathname-p abs))
       (ok (path-inside-p abs root)))))))

(deftest resolve-path-in-project-empty-returns-root
 (testing "empty or NIL path resolves to the project root itself"
  (call-with-temp-project-root
   (lambda (root)
     (let ((res-nil (resolve-path-in-project nil))
           (res-empty (resolve-path-in-project "")))
       (ok (path-inside-p res-nil root))
       (ok (path-inside-p res-empty root)))))))

(deftest resolve-path-in-project-rejects-outside
 (testing "absolute path outside the project root signals error"
  (call-with-temp-project-root
   (lambda (root)
     (declare (ignore root))
     (ok (handler-case
             (progn (resolve-path-in-project "/etc/passwd") nil)
           (error () t)))))))

(deftest resolve-path-in-project-must-exist
 (testing "must-exist signals on missing target"
  (call-with-temp-project-root
   (lambda (root)
     (declare (ignore root))
     (ok (handler-case
             (progn (resolve-path-in-project "no-such-file" :must-exist t) nil)
           (error () t)))))))

(deftest resolve-readable-path-follows-the-read-policy
 (testing "empty or NIL path resolves to the project root itself"
  (call-with-temp-project-root
   (lambda (root)
     (ok (path-inside-p (resolve-readable-path nil) root))
     (ok (path-inside-p (resolve-readable-path "") root)))))
 (testing "a registered ASDF system source directory outside the root is allowed"
  (call-with-temp-project-root
   (lambda (root)
     (let ((system-dir (asdf:system-source-directory :alexandria)))
       (ok (not (path-inside-p system-dir root)))
       (ok (resolve-readable-path (namestring system-dir) :must-exist t))))))
 (testing "a path outside both the root and every registered system signals by name"
  (call-with-temp-project-root
   (lambda (root)
     (declare (ignore root))
     (let ((message (handler-case (progn (resolve-readable-path "/etc/passwd") nil)
                      (error (e) (princ-to-string e)))))
       (ok message)
       (ok (search "/etc/passwd" message))))))
 (testing "must-exist signals on a missing target"
  (call-with-temp-project-root
   (lambda (root)
     (declare (ignore root))
     (ok (handler-case
             (progn (resolve-readable-path "no-such-file" :must-exist t) nil)
           (error () t)))))))

(deftest broad-root-p-blocks-overly-broad-roots
 (testing "broad-root-p flags top-level directories that are unsuitable"
  (ok (broad-root-p "/"))
  (ok (broad-root-p "/tmp/"))
  (ok (broad-root-p "/home/")))
 (testing "broad-root-p accepts a normal nested directory"
  (ok (not (broad-root-p "/tmp/cl-mcp-some-project/")))))

(deftest broad-root-p-rejects-system-directories-and-home
  (testing "system directories are too broad with or without a trailing slash"
    (dolist (name '("/etc" "/usr" "/var" "/root" "/proc"))
      (ok (broad-root-p name) name)
      (ok (broad-root-p (uiop:ensure-directory-pathname name)) name)))
  (testing "HOME and all its ancestors are too broad, including aliases"
    (let ((home (uiop:getenvp "HOME")))
      (when (and home (uiop:absolute-pathname-p home))
        (let ((dir (uiop:parse-unix-namestring home :ensure-directory t)))
          (loop for parent = dir then (uiop:pathname-parent-directory-pathname parent)
                do (ok (broad-root-p parent) (namestring parent))
                until (equal parent #P"/"))
          (ok (not (broad-root-p (merge-pathnames "app-309/" dir))))
          (when (uiop:directory-exists-p dir)
            (call-with-temp-project-root
             (lambda (tmp)
               (let ((alias (uiop:native-namestring (merge-pathnames "alias" tmp))))
                 (unwind-protect
                      (progn
                        (sb-posix:symlink home alias)
                        (ok (broad-root-p alias)))
                   (sb-posix:unlink alias)))))))))))

(deftest home-ancestors-include-intermediate-link-targets
  ;; alias/tree/home resolves through lexical/tree, then into actual/home.
  ;; Exercise the policy with this HOME without changing the process environment.
  (call-with-temp-project-root
   (lambda (tmp)
     (flet ((dir (name) (merge-pathnames name tmp)))
       (ensure-directories-exist (dir "lexical/tree/"))
       (ensure-directories-exist (dir "actual/home/project/"))
       (unwind-protect
            (progn
              (sb-posix:symlink "lexical" (uiop:native-namestring (dir "alias")))
              (sb-posix:symlink "../../actual/home"
                                (uiop:native-namestring (dir "lexical/tree/home")))
              (sb-posix:symlink "lexical/tree" (uiop:native-namestring (dir "other")))
              (flet ((ancestor-p (name)
                       (let ((path (dir name)))
                         (cl-mcp/src/utils/paths::%home-ancestor-p
                          path (truename path) (dir "alias/tree/home/")))))
                (dolist (name '("alias/tree/" "lexical/tree/" "other/" "actual/" "actual/home/"))
                  (ok (ancestor-p name) name))
                (ok (not (ancestor-p "actual/home/project/")))))
         (dolist (name '("other" "lexical/tree/home" "alias"))
           (ignore-errors (sb-posix:unlink (uiop:native-namestring (dir name))))))))))

(deftest discovery-judges-files-and-directories-by-truename
  (call-with-temp-project-root
   (lambda (tmp)
     (let* ((project (merge-pathnames "project/" tmp))
            (outside (merge-pathnames "project-other/" tmp))
            (alias (merge-pathnames "alias" tmp))
            (via-dir (merge-pathnames "link" project))
            (via-file (merge-pathnames "file.asd" project))
            (dangling (merge-pathnames "dangling.asd" project))
            (loop-link (merge-pathnames "back" project))
            (local-link (merge-pathnames "inside.asd" project))
            (local (merge-pathnames "src/lib/decoy.asd" project))
            (shallow (merge-pathnames "src/decoy.asd" project))
            (external (merge-pathnames "decoy.asd" outside)))
       (flet ((touch (path)
                (ensure-directories-exist path)
                (with-open-file (s path :direction :output) (write-line "; fixture" s))))
         (ensure-directories-exist project)
         (touch external)
         (unwind-protect
              (progn
                (sb-posix:symlink "project" (uiop:native-namestring alias))
                (sb-posix:symlink "../project-other" (uiop:native-namestring via-dir))
                (sb-posix:symlink "../project-other/decoy.asd" (uiop:native-namestring via-file))
                (sb-posix:symlink "missing" (uiop:native-namestring dangling))
                (sb-posix:symlink "." (uiop:native-namestring loop-link))
                (sb-posix:symlink "src/lib/decoy.asd" (uiop:native-namestring local-link))
                (let ((*project-root* (uiop:ensure-directory-pathname alias)))
                  (ok (null (discover-asd-in-project "decoy")))
                  (ok (null (discover-asd-in-project "file")))
                  (ok (null (discover-asd-in-project "dangling")))
                  (touch local)
                  (ok (equal (truename local) (discover-asd-in-project "inside")))
                  (ok (equal (truename local) (discover-asd-in-project "decoy/tests")))
                  (touch shallow)
                  (ok (equal (truename shallow) (discover-asd-in-project "DECOY")))))
           (dolist (link (list local-link loop-link dangling via-file via-dir alias))
             (ignore-errors (sb-posix:unlink (uiop:native-namestring link))))))))))

(deftest discovery-preserves-order-between-equally-deep-systems
  (call-with-temp-project-root
   (lambda (root)
     (dolist (name '("b/lib.asd" "a/lib.asd" "z/lib.asd"))
       (let ((file (merge-pathnames name root)))
         (ensure-directories-exist file)
         (with-open-file (s file :direction :output) (write-line "; test" s))))
     (ok (equal (merge-pathnames "a/lib.asd" root) (discover-asd-in-project "lib")))
     (ok (null (discover-asd-in-project :lib))))))

(deftest normalize-path-for-display-untranslatable-logical-pathname
  (testing "a logical pathname with no matching translation rule returns NIL, not an error"
    ;; SBCL cross-references can contain logical paths without a matching
    ;; translation. Use a private host with one rule for a different directory.
    ;; Defining the host first lets MAKE-PATHNAME construct the test path.
    (setf (logical-pathname-translations "CLMCPPATHTEST")
          '(("SRC;**;*.*.*" "/tmp/")))
    (let* ((pn (make-pathname :host "CLMCPPATHTEST" :directory '(:absolute "OBJ")
                              :name "X" :type "LISP"))
           (signaled nil)
           (result (handler-case (normalize-path-for-display pn)
                     (condition (c) (setf signaled c) :signaled))))
      (ok (not signaled)
          (format nil "must not signal a condition; got ~A"
                  (and signaled (list (type-of signaled) signaled))))
      (ok (null result) "must return NIL for an untranslatable logical pathname"))))

(deftest native-path-namestring-does-not-escape-for-the-pathname-reader
  (testing "a path holding the reader's wild characters comes back usable"
    ;; NAMESTRING escapes [ and ] so its result round-trips through the
    ;; pathname READER; what a caller needs is a path that opens.  The escaped
    ;; form names nothing on disk, and cl-mcp printed it, compared against it
    ;; and tried to read it.
    (let ((pn (uiop:parse-native-namestring "/tmp/demo[old]/x.lisp")))
      (ok (search "demo[old]" (native-path-namestring pn))
          "the brackets survive unescaped")
      (ok (not (find #\\ (native-path-namestring pn)))
          "and nothing was escaped into the path")))
  (testing "NIL in, NIL out"
    (ok (null (native-path-namestring nil))))
  (testing "a genuinely wild pathname falls back instead of signalling"
    ;; It has no native form at all, and a function whose job is to describe a
    ;; path should not turn that into an error.
    (let ((wild (make-pathname :name :wild :type "lisp" :directory '(:absolute "tmp"))))
      (ok (stringp (native-path-namestring wild))))))

(deftest normalize-path-for-display-returns-a-path-that-can-be-read-back
  (testing "the displayed path is one the read policy accepts"
    ;; Bind the project root explicitly so the read policy checks the
    ;; displayed path against this suite's project.
    (let* ((*project-root* (asdf:system-source-directory :cl-mcp))
           ;; Built natively on purpose: MERGE-PATHNAMES on a string with
           ;; brackets parses them as wild, the same confusion under test.
           (dir (uiop:parse-native-namestring
                 (format nil "~Atests/tmp/disp[br]/"
                         (native-path-namestring *project-root*))
                 :ensure-directory t))
           (file (merge-pathnames (uiop:parse-native-namestring "x.lisp") dir)))
      (ensure-directories-exist dir)
      (unwind-protect
           (progn
             (with-open-file (out file :direction :output :if-exists :supersede)
               (write-string "(defun x () 1)" out))
             (let ((shown (normalize-path-for-display (truename file))))
               (ok (search "disp[br]" shown) "the brackets are shown as they are")
               (ok (allowed-read-path shown)
                   "and the shown path is accepted by the read policy")))
        (ignore-errors (delete-file file))
        (ignore-errors (uiop:delete-empty-directory dir))))))

(deftest normalize-path-for-display-is-absolute-outside-the-root
  (let* ((cl-mcp-dir (asdf:system-source-directory :cl-mcp))
         (file (merge-pathnames "src/fs.lisp" cl-mcp-dir)))
    (testing "a path under the root is relative to it"
      (let ((*project-root* cl-mcp-dir))
        (ok (equal "src/fs.lisp" (normalize-path-for-display file)))))
    (testing "a path outside the root is absolute, whatever the server's directory (#325)"
      ;; The root is a sibling of the file's tree, so neither the server's
      ;; working directory nor cl-mcp's own source directory may be used to
      ;; shorten the path: the tools resolve a relative path against the root.
      (let ((*project-root* (merge-pathnames "tests/" cl-mcp-dir)))
        (ok (equal (native-path-namestring file) (normalize-path-for-display file)))
        (ok (uiop:absolute-pathname-p
             (uiop:parse-native-namestring (normalize-path-for-display file))))))
    (testing "a root spelled through a symlink still covers the truenames under it"
      (let ((link (merge-pathnames "tests/tmp/display-root-link" cl-mcp-dir)))
        (ensure-directories-exist link)
        (ignore-errors (sb-posix:unlink (native-path-namestring link)))
        (sb-posix:symlink (native-path-namestring cl-mcp-dir) (native-path-namestring link))
        (unwind-protect
             (let ((*project-root* (uiop:ensure-directory-pathname link)))
               (ok (equal "src/fs.lisp" (normalize-path-for-display (truename file)))))
          (ignore-errors (sb-posix:unlink (native-path-namestring link))))))
    (testing "with no root at all the path is absolute"
      (let ((*project-root* nil))
        (ok (equal (native-path-namestring file) (normalize-path-for-display file)))))))

(deftest root-not-set-advice-survives-the-client-cut
  (testing "the reconnect advice is not lost to the 500-character cut"
    ;; The tool adds a prefix before SANITIZE-ERROR-MESSAGE applies the
    ;; 500-character limit. The reconnect advice needs to fit inside it.
    (let* ((*project-root* nil)
           (message (handler-case (progn (cl-mcp/src/utils/paths:ensure-project-root) nil)
                      (error (e) (princ-to-string e))))
           (shown (sanitize-error-message
                   (format nil "Internal error during fs-get-project-info: ~A" message))))
      (ok (search "Project root is not set" shown))
      (ok (search "fs-set-project-root" shown))
      (ok (search "reconnect" shown) shown)
      (ok (search "MCP_PROJECT_ROOT" shown) shown))))
