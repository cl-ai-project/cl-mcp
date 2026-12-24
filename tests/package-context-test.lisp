;;;; tests/package-context-test.lisp
;;;;
;;;; Unit tests for the parent-side package-context synthesis layer.
;;;; These functions reconstruct enough package metadata from source files to
;;;; activate package-local nicknames in the parent process while the worker
;;;; remains isolated. The suite covers:
;;;;   - text-level IN-PACKAGE extraction (various designator forms)
;;;;   - DISCOVER-PACKAGE-SPEC walking source files via *project-root*
;;;;   - CALL-WITH-PACKAGE-CONTEXT binding *package* and cleaning up synthesized
;;;;     packages on exit (both normal and non-local)

(defpackage #:cl-mcp/tests/package-context-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:eclector.reader)
  (:import-from #:cl-mcp/src/lisp-read-file #:lisp-read-file)
  (:import-from #:cl-mcp/src/lisp-edit-form #:lisp-edit-form)
  (:import-from #:cl-mcp/src/lisp-patch-form #:lisp-patch-form)
  (:import-from #:cl-mcp/src/code-refs-scan #:scan-text)
  (:import-from #:cl-mcp/src/code-refs-core #:resolve-scan-forms)
  (:import-from #:cl-mcp/src/project-root
                #:*project-root*)
  (:import-from #:cl-mcp/src/package-context
                #:*package-spec-discovery-cache*
                #:extract-in-package-name-from-text
                #:discover-package-spec
                #:call-with-package-context
                #:call-with-file-package-context
                #:package-spec-name
                #:package-spec-nicknames
                #:package-spec-use
                #:package-spec-local-nicknames
                #:package-spec-source-path))

(in-package #:cl-mcp/tests/package-context-test)

(defun call-with-temp-project (thunk)
  "Bind *project-root* to a fresh temp dir and pass it to THUNK."
  (let ((dir (uiop:ensure-directory-pathname
              (format nil "/tmp/cl-mcp-pkgctx-~A/" (random 1000000)))))
    (ensure-directories-exist dir)
    (let ((real-dir (truename dir)))
      (unwind-protect
           (let ((*project-root* real-dir))
             (funcall thunk real-dir))
        (uiop:delete-directory-tree real-dir
                                    :validate t
                                    :if-does-not-exist :ignore)))))

(defun write-source (root rel-path content)
  "Write CONTENT to ROOT/REL-PATH and return the absolute pathname."
  (let ((path (merge-pathnames rel-path root)))
    (ensure-directories-exist path)
    (with-open-file (s path :direction :output :if-exists :supersede)
      (write-string content s))
    path))

(deftest extract-in-package-keyword
 (testing "extracts the symbol name from a keyword IN-PACKAGE form"
  (let ((name (extract-in-package-name-from-text
               "(in-package :my-app)~%(defun foo () 1)")))
    (ok (and (stringp name) (string-equal name "MY-APP"))))))

(deftest extract-in-package-string
 (testing "extracts from a string IN-PACKAGE form"
  (let ((name (extract-in-package-name-from-text
               "(in-package \"my-app/sub\")")))
    (ok (and (stringp name) (string-equal name "MY-APP/SUB"))))))

(deftest extract-in-package-uninterned-symbol
 (testing "extracts from a #: uninterned symbol designator"
  (let ((name (extract-in-package-name-from-text
               "(in-package #:my-app)")))
    (ok (and (stringp name) (string-equal name "MY-APP"))))))

(deftest extract-in-package-missing
 (testing "returns NIL when no IN-PACKAGE form is present"
  (ok (null (extract-in-package-name-from-text
             ";; just a comment~%(defun foo () 1)")))))

(deftest discover-package-spec-finds-defpackage
 (testing "discover-package-spec walks project sources to find a defpackage"
  (call-with-temp-project
   (lambda (root)
     (write-source root "src/foo.lisp"
                   "(defpackage #:my-discover-pkg
  (:use #:cl)
  (:local-nicknames (#:a #:alexandria)))
(in-package #:my-discover-pkg)")
     (let ((spec (discover-package-spec "MY-DISCOVER-PKG")))
       (ok spec "spec found")
       (when spec
         (ok (string-equal (package-spec-name spec) "MY-DISCOVER-PKG"))
         (ok (consp (package-spec-local-nicknames spec))
          "local nicknames preserved")))))))

(deftest discover-package-spec-returns-nil-when-absent
 (testing "discover-package-spec returns NIL when no defpackage matches"
  (call-with-temp-project
   (lambda (root)
     (write-source root "src/empty.lisp" "(defun foo () 1)")
     (ok (null (discover-package-spec "NOT-DEFINED-ANYWHERE-PKG")))))))

(defun %spec-summary (spec)
  "Return SPEC's name, nicknames, use list, local nicknames and source path, or NIL.
The source form is left out: it holds uninterned symbols, fresh on every read."
  (and spec
       (list (package-spec-name spec)
             (package-spec-nicknames spec)
             (package-spec-use spec)
             (package-spec-local-nicknames spec)
             (namestring (package-spec-source-path spec)))))

(deftest discover-package-spec-memoizes-its-walk-when-the-cache-is-bound
  (testing "cached results equal uncached ones, and a repeat lookup reads no file again"
    (call-with-temp-project
     (lambda (root)
       (let* ((defining (write-source root "src/package.lisp"
                                      "(defpackage #:cl-mcp-test-cached-pkg
  (:use #:cl)
  (:nicknames #:cl-mcp-test-cached-nick)
  (:local-nicknames (#:a #:alexandria)))"))
              (user-a (write-source root "src/a.lisp"
                                    "(in-package #:cl-mcp-test-cached-pkg)
(defun a () 1)"))
              (user-b (write-source root "src/b.lisp"
                                    "(in-package #:cl-mcp-test-cached-pkg)
(defun b () 2)"))
              (uncached (discover-package-spec "CL-MCP-TEST-CACHED-PKG" :source-path user-a))
              (cache (make-hash-table :test #'equal)))
         (ok uncached "the package is found without the cache")
         (let ((*package-spec-discovery-cache* cache))
           (let ((cached (discover-package-spec "CL-MCP-TEST-CACHED-PKG" :source-path user-a)))
             (ok (equal (%spec-summary uncached) (%spec-summary cached))
                 "the cached lookup finds what the uncached one does")
             (ok (null (discover-package-spec "CL-MCP-TEST-MISSING-PKG" :source-path user-a))
                 "a package defined nowhere is still NIL")
             (ok (= 2 (hash-table-count cache)) "the found spec and the miss are both kept")
             ;; With the defining file gone, only a lookup that skips the walk
             ;; can still return the spec; with a definition added, only one
             ;; that skips the walk can still miss it.
             (delete-file defining)
             (write-source root "src/late.lisp" "(defpackage #:cl-mcp-test-missing-pkg)")
             (ok (eq cached (discover-package-spec "CL-MCP-TEST-CACHED-PKG" :source-path user-b))
                 "another file of the same package reuses the walk's result")
             (ok (null (discover-package-spec "CL-MCP-TEST-MISSING-PKG" :source-path user-b))
                 "a miss is reused too")
             (call-with-temp-project
              (lambda (other-root)
                (write-source other-root "src/package.lisp"
                              "(defpackage #:cl-mcp-test-cached-pkg (:use #:cl))")
                (let ((elsewhere (discover-package-spec "CL-MCP-TEST-CACHED-PKG")))
                  (ok (and elsewhere (not (eq cached elsewhere)))
                      "a different project root walks its own sources")
                  (ok (and elsewhere (null (package-spec-local-nicknames elsewhere)))
                      "and finds its own definition"))))))
         (ok (null (discover-package-spec "CL-MCP-TEST-CACHED-PKG" :source-path user-b))
             "without the cache the walk sees the defining file is gone")
         (ok (discover-package-spec "CL-MCP-TEST-MISSING-PKG" :source-path user-b)
             "without the cache the walk sees the added definition"))))))

(defun %set-write-date (path universal-time)
  "Set PATH's access and modification times to UNIVERSAL-TIME."
  (let ((unix (- universal-time (encode-universal-time 0 0 0 1 1 1970 0))))
    (uiop:symbol-call :sb-posix :utimes (namestring path) unix unix)))

(defun %counting-header-reads (thunk)
  "Call THUNK and return (values ITS-VALUE READS), READS being how many times
it read a file's package definitions (%PACKAGE-SPECS-IN-FILE)."
  (let ((reads 0)
        (name 'cl-mcp/src/package-context::%package-specs-in-file))
    (sb-int:encapsulate name 'count-header-reads
                        (lambda (function &rest arguments)
                          (incf reads)
                          (apply function arguments)))
    (unwind-protect (values (funcall thunk) reads)
      (sb-int:unencapsulate name 'count-header-reads))))

(defun %calling-with-clock-ahead (seconds thunk)
  "Call THUNK with the cache's clock (%UNIX-NOW) SECONDS ahead, as if they had
passed since the files THUNK finds were written: their entries are trusted
without the test waiting out the one-second margin."
  (let ((name 'cl-mcp/src/package-context::%unix-now))
    (sb-int:encapsulate name 'clock-ahead
                        (lambda (function) (+ (funcall function) seconds)))
    (unwind-protect (funcall thunk)
      (sb-int:unencapsulate name 'clock-ahead))))

(deftest discover-package-spec-sees-a-file-replaced-under-the-same-write-date
  ;; A copy that keeps the modification time (cp -p, rsync -t, tar), or a
  ;; second edit in the second of the first, leaves the write date where it
  ;; was; the inode change time still moves.
  (call-with-temp-project
   (lambda (root)
     (let ((defining (write-source root "src/package.lisp"
                                   "(defpackage #:cl-mcp-test-same-date-x)"))
           (user (write-source root "src/a.lisp" "(in-package #:cl-mcp-test-same-date-x)"))
           (date (- (get-universal-time) 30)))
       (%set-write-date defining date)
       (%calling-with-clock-ahead
        10
        (lambda ()
          (ok (discover-package-spec "CL-MCP-TEST-SAME-DATE-X" :source-path user)
              "the first definition is found")
          ;; The clock is only faked for the cache: a change made in the very
          ;; second of the read would rightly not be trusted yet.
          (sleep 1.1)
          (write-source root "src/package.lisp" "(defpackage #:cl-mcp-test-same-date-y)")
          (%set-write-date defining date)
          (ok (discover-package-spec "CL-MCP-TEST-SAME-DATE-Y" :source-path user)
              "the same-length replacement with the old write date is read")))))))

(deftest discover-package-spec-reads-again-a-file-it-could-not-read
  ;; A failed read (a permission, a policy refusal, no descriptor left) says
  ;; nothing about the file's packages and is not kept.
  (if (zerop (sb-posix:getuid))
      (ok t "skipped: root reads a file of mode 000")
      (call-with-temp-project
       (lambda (root)
         (let ((defining (write-source root "src/package.lisp"
                                       "(defpackage #:cl-mcp-test-unreadable-pkg)"))
               (user (write-source root "src/a.lisp"
                                   "(in-package #:cl-mcp-test-unreadable-pkg)")))
           (%calling-with-clock-ahead
            10
            (lambda ()
              (sb-posix:chmod (namestring defining) #o000)
              (unwind-protect
                   (multiple-value-bind (spec reads)
                       (%counting-header-reads
                        (lambda ()
                          (discover-package-spec "CL-MCP-TEST-UNREADABLE-PKG"
                                                 :source-path user)
                          (discover-package-spec "CL-MCP-TEST-UNREADABLE-PKG"
                                                 :source-path user)))
                     (ok (null spec) "an unreadable file defines nothing found")
                     (ok (= 4 reads) "and is tried again on the next lookup"))
                (sb-posix:chmod (namestring defining) #o644))
              (ok (discover-package-spec "CL-MCP-TEST-UNREADABLE-PKG" :source-path user)
                  "once readable, its package is found"))))))))

(deftest discover-package-spec-reads-only-files-that-changed
  ;; Reuse cached headers for files with unchanged timestamps in the past.
  ;; A second edit within the current second can leave the timestamp unchanged.
  (call-with-temp-project
   (lambda (root)
     (let ((defining (write-source root "src/package.lisp"
                                   "(defpackage #:cl-mcp-test-reread-pkg (:use #:cl))"))
           (user (write-source root "src/a.lisp"
                               "(in-package #:cl-mcp-test-reread-pkg)")))
       (write-source root "src/other.lisp" "(defun other () 1)")
       (flet ((lookup (name)
                (%counting-header-reads
                 (lambda () (discover-package-spec name :source-path user)))))
         (%calling-with-clock-ahead
          10
          (lambda ()
            (multiple-value-bind (spec reads) (lookup "CL-MCP-TEST-MISSING-PKG")
              (ok (null spec) "a package defined nowhere is not found")
              (ok (= 3 reads) "the first walk reads the looked-up file and the other two"))
            (multiple-value-bind (spec reads) (lookup "CL-MCP-TEST-MISSING-PKG")
              (ok (null spec) "nor the second time")
              (ok (= 1 reads) "the second walk reads only the looked-up file itself"))
            (multiple-value-bind (spec reads) (lookup "CL-MCP-TEST-REREAD-PKG")
              (ok (and spec (null (package-spec-nicknames spec))) "the defining file is found")
              (ok (= 1 reads) "from what the first walk read"))
            (write-source root "src/package.lisp"
                          "(defpackage #:cl-mcp-test-reread-pkg (:use #:cl)
  (:nicknames #:cl-mcp-test-reread-nick))")
            (multiple-value-bind (spec reads) (lookup "CL-MCP-TEST-REREAD-NICK")
              (ok (and spec (equal "CL-MCP-TEST-REREAD-PKG" (package-spec-name spec)))
                  "an edited file is read again: its new nickname is found")
              (ok (= 2 reads) "it and the looked-up file are all that is read"))
            ;; Times not before the second of the read: the file could be
            ;; written again without them moving, so it is never trusted.
            (%set-write-date defining (+ (get-universal-time) 60))
            (multiple-value-bind (spec reads) (lookup "CL-MCP-TEST-REREAD-PKG")
              (declare (ignore spec))
              (ok (= 2 reads) "a file dated after its read is read"))
            (multiple-value-bind (spec reads) (lookup "CL-MCP-TEST-REREAD-PKG")
              (declare (ignore spec))
              (ok (= 2 reads) "and read again on the next lookup"))
            ;; A real second between a directory's listing and its change:
            ;; the faked clock trusts the listing, the stamp must then move.
            (sleep 1.1)
            (write-source root "src/late.lisp" "(defpackage #:cl-mcp-test-missing-pkg)")
            (ok (lookup "CL-MCP-TEST-MISSING-PKG") "a file added since is read and found")
            (sleep 1.1)
            (delete-file defining)
            (ok (null (lookup "CL-MCP-TEST-REREAD-PKG"))
                "a defining file deleted since is no longer found"))))))))

(deftest discover-package-spec-lists-only-directories-that-changed
  ;; The walk's other cost: listing every directory of the tree, which on a
  ;; thousand files took longer than the cached reads.
  (call-with-temp-project
   (lambda (root)
     (let ((user (write-source root "src/a.lisp" "(in-package #:cl-mcp-test-listed-pkg)")))
       (write-source root "src/deep/b.lisp" "(defun b () 2)")
       (flet ((listings ()
                (let ((count 0))
                  (sb-int:encapsulate 'uiop:directory-files 'count-listings
                                      (lambda (function &rest arguments)
                                        (incf count)
                                        (apply function arguments)))
                  (unwind-protect
                       (discover-package-spec "CL-MCP-TEST-LISTED-PKG" :source-path user)
                    (sb-int:unencapsulate 'uiop:directory-files 'count-listings))
                  count)))
         (%calling-with-clock-ahead
          10
          (lambda ()
            (ok (= 3 (listings)) "the first walk lists the root, src/ and src/deep/")
            (ok (= 0 (listings)) "the second lists none of them")
            ;; A real second, so the change moves the directory's stamp.
            (sleep 1.1)
            (write-source root "src/deep/c.lisp" "(defpackage #:cl-mcp-test-listed-pkg)")
            (ok (= 1 (listings)) "a directory an entry was added to is listed again, alone")
            (ok (discover-package-spec "CL-MCP-TEST-LISTED-PKG" :source-path user)
                "and the file added there is found"))))))))

(deftest call-with-package-context-existing-package
 (testing "binds *package* when target package already exists"
  (let ((seen-package nil))
    (call-with-package-context "CL-USER"
                               (lambda ()
                                 (setf seen-package *package*)))
    (ok (eq seen-package (find-package :cl-user))))))

(deftest call-with-package-context-cleans-synthesized
 (testing "synthesized packages are deleted after the body returns"
  (call-with-temp-project
   (lambda (root)
     (write-source root "src/synth.lisp"
                   "(defpackage #:cl-mcp-test-synth-pkg (:use #:cl))
(in-package #:cl-mcp-test-synth-pkg)")
     (let ((before-pkg (find-package "CL-MCP-TEST-SYNTH-PKG")))
       (when before-pkg (delete-package before-pkg)))
     (call-with-package-context "CL-MCP-TEST-SYNTH-PKG"
                                (lambda ()
                                  (ok (find-package "CL-MCP-TEST-SYNTH-PKG")
                                   "package exists during body")))
     (ok (null (find-package "CL-MCP-TEST-SYNTH-PKG"))
      "package deleted after exit")))))

(deftest call-with-package-context-cleans-on-non-local-exit
 (testing "synthesized packages are still cleaned when the body unwinds"
  (call-with-temp-project
   (lambda (root)
     (write-source root "src/synth2.lisp"
                   "(defpackage #:cl-mcp-test-synth-unwind (:use #:cl))
(in-package #:cl-mcp-test-synth-unwind)")
     (let ((before-pkg (find-package "CL-MCP-TEST-SYNTH-UNWIND")))
       (when before-pkg (delete-package before-pkg)))
     (handler-case
         (call-with-package-context "CL-MCP-TEST-SYNTH-UNWIND"
                                    (lambda ()
                                      (error "intentional")))
       (error () nil))
     (ok (null (find-package "CL-MCP-TEST-SYNTH-UNWIND"))
      "package deleted after non-local exit")))))

(deftest used-nickname-respects-symbol-identity
  (call-with-temp-project
   (lambda (root)
     (write-source root "fees.lisp"
                   "(defpackage #:cl-mcp-528-fees (:use #:cl) (:export #:fee))")
     (dolist (shadow-p '(nil t))
       (let ((source (write-source
                      root "blend.lisp"
                      (format nil "(defpackage #:cl-mcp-528-blend
  (:use #:cl #:cl-mcp-528-fees)
  ~:[~;(:shadow #:fee)~]
  (:local-nicknames (#:af #:cl-mcp-528-fees)))
(in-package #:cl-mcp-528-blend)" shadow-p))))
         (dolist (reader (list #'read-from-string #'eclector.reader:read-from-string))
           (dolist (form '("(fee af:fee)" "(af:fee fee)"
                           "(fee cl-mcp-528-fees:fee)" "(cl-mcp-528-fees:fee fee)"))
             (call-with-file-package-context
              source
              (lambda ()
                (destructuring-bind (first second) (funcall reader form)
                  (ok (eq (not shadow-p) (eq first second))
                      (format nil "~A, shadow ~S" form shadow-p)))))
             (ok (not (find-package "CL-MCP-528-BLEND")))
             (ok (not (find-package "CL-MCP-528-FEES"))))))))))

(deftest used-nicknames-still-conflict-and-unwind
  (call-with-temp-project
   (lambda (root)
     (let ((file (write-source root "blend.lisp"
                               "(defpackage #:cl-mcp-528-blend
  (:use #:cl #:cl-mcp-528-fees #:cl-mcp-528-other)
  (:local-nicknames (#:af #:cl-mcp-528-fees) (#:ao #:cl-mcp-528-other)))
(in-package #:cl-mcp-528-blend)")))
       (dolist (form '("(fee af:fee ao:fee)" "(af:fee ao:fee)" "(af:car)"))
         (ok (handler-case
                 (progn
                   (call-with-file-package-context
                    file (lambda () (eclector.reader:read-from-string form)))
                   nil)
               (package-error () t))
             "a second provider or an inherited CL symbol still conflicts")
         (dolist (name '("CL-MCP-528-BLEND" "CL-MCP-528-FEES" "CL-MCP-528-OTHER"))
           (ok (not (find-package name)))))))))

(deftest shadowing-import-from-selects-the-named-provider
  (call-with-temp-project
   (lambda (root)
     (let ((file (write-source root "select.lisp"
                               "(defpackage #:cl-mcp-528-select
  (:use #:cl #:cl-mcp-528-fees #:cl-mcp-528-other)
  (:shadowing-import-from #:cl-mcp-528-other #:fee)
  (:local-nicknames (#:af #:cl-mcp-528-fees) (#:ao #:cl-mcp-528-other)))
(in-package #:cl-mcp-528-select)")))
       (dolist (reader (list #'read-from-string #'eclector.reader:read-from-string))
         (dolist (form '("(fee af:fee ao:fee)" "(ao:fee af:fee fee)"))
           (call-with-file-package-context
            file
            (lambda ()
              (destructuring-bind (left other right) (funcall reader form)
                (ok (eq left right))
                (ok (not (eq left other)))
                (ok (eq left (find-symbol "FEE" "AO"))))))
           (dolist (name '("CL-MCP-528-SELECT" "CL-MCP-528-FEES" "CL-MCP-528-OTHER"))
             (ok (not (find-package name))))))))))

(deftest nickname-setup-respects-loaded-packages
  (call-with-temp-project
   (lambda (root)
     (assert (notany #'find-package '("CL-MCP-528-USER" "CL-MCP-528-STUB")))
     (let ((provider (make-package "CL-MCP-528-REAL" :use nil))
           (own-car (make-symbol "CAR")))
       (unwind-protect
            (progn
              (import own-car provider)
              (export own-car provider)
              (dolist (mode '(:conflict :shadow :import))
                (let ((file (write-source
                             root "real.lisp"
                             (format nil "(defpackage #:cl-mcp-528-user
  (:use #:cl #:cl-mcp-528-real)
  ~A
  (:local-nicknames (#:af #:cl-mcp-528-stub) (#:ar #:cl-mcp-528-real)))
(in-package #:cl-mcp-528-user)"
                                     (ecase mode
                                       (:conflict "")
                                       (:shadow "(:shadow #:car)")
                                       (:import
                                        "(:shadowing-import-from #:cl-mcp-528-real #:car)"))))))
                  (flet ((check ()
                           (ok (eq provider (find-package "AR")))
                           (ok (eq own-car (find-symbol "CAR" "AR")))
                           (ok (eq (if (eq mode :import) provider *package*)
                                   (symbol-package (find-symbol "CAR"))))
                           (ok (handler-case (progn (read-from-string "ar:absent") nil)
                                 (reader-error () t)))
                           (ok (null (find-symbol "ABSENT" provider)))))
                    (if (not (eq mode :conflict))
                        (call-with-file-package-context file #'check)
                        (ok (handler-case
                                (progn (call-with-file-package-context file #'check) nil)
                              (package-error () t))
                            "conflicting uses without a shadow are refused")))
                  (ok (not (find-package "CL-MCP-528-USER")))
                  (ok (not (find-package "CL-MCP-528-STUB")))
                  (ok (eq provider (find-package "CL-MCP-528-REAL")))
                  (ok (eq own-car (find-symbol "CAR" provider)))
                  (ok (null (package-used-by-list provider))))))
         (dolist (name '("CL-MCP-528-USER" "CL-MCP-528-STUB"))
           (when (find-package name) (delete-package name)))
         (delete-package provider))))))

(defun check-nickname-tools (path text)
  "Check both source tools and return the scan to resolve in a loaded image."
  (let* ((view (lisp-read-file (namestring path)))
         (replacement "(defun mix () (+ (fee 3) (af:fee 4)))")
         (edit (lisp-edit-form :file-path (namestring path) :form-type "defun"
                               :form-name "mix" :operation "replace" :dry-run t
                               :content replacement)))
    (ok (search "(defun mix () ...)" (gethash "content" view)))
    (ok (gethash "would_change" edit))
    (ok (equal replacement (gethash "preview_form" edit)))
    (ok (equal text (uiop:read-file-string path))))
  (scan-text text "FEE" :path "blend.lisp" :abs-path (namestring path)))

(defun check-nickname-call-sites (scan target &optional (lines '(6 7)))
  "Check the two calls in MIX against TARGET as a worker would."
  (multiple-value-bind (forms unresolved) (resolve-scan-forms scan target)
    (ok (not unresolved))
    (ok (equal lines
               (loop for form in forms
                     append (loop for site in (getf form :sites)
                                  when (equal "call" (getf site :kind))
                                    collect (getf site :line)))))))

(defun check-nickname-project (root fees clause first second)
  "Scan a file before its packages exist, then resolve that scan and an inline one."
  (let* ((text (format nil "(defpackage #:cl-mcp-528-blend
  ~A
  (:local-nicknames (#:af #:cl-mcp-528-fees)))
(in-package #:cl-mcp-528-blend)
(defun mix ()
  (+ (~A 1)
     (~A 2)))~%"
                       clause first second))
         (path (write-source root "blend.lisp" text))
         (cold (check-nickname-tools path text)))
    (assert (not (find-package "CL-MCP-528-BLEND")))
    (assert (not (find-package "CL-MCP-528-FEES")))
    (unwind-protect
         (progn
           (load fees)
           (load path)
           (let ((target (find-symbol "FEE" "CL-MCP-528-FEES")))
             (ok (= 23 (uiop:symbol-call "CL-MCP-528-BLEND" "MIX")))
             (check-nickname-call-sites cold target)
             (check-nickname-call-sites (check-nickname-tools path text) target)))
      (dolist (name '("CL-MCP-528-BLEND" "CL-MCP-528-FEES"))
        (when (find-package name) (delete-package name))))))

(deftest used-nickname-source-tools-before-and-after-load
  (call-with-temp-project
   (lambda (root)
     (let ((fees (write-source root "fees.lisp"
                               "(defpackage #:cl-mcp-528-fees (:use #:cl) (:export #:fee))
(in-package #:cl-mcp-528-fees)
(defun fee (x) (+ x 10))
")))
       (dolist (clause '("(:use #:cl #:cl-mcp-528-fees)"
                         "(:use #:cl) (:import-from #:cl-mcp-528-fees #:fee)"))
         (dolist (qualified '("af:fee" "cl-mcp-528-fees:fee"))
           (check-nickname-project root fees clause "fee" qualified)
           (check-nickname-project root fees clause qualified "fee")))))))

(deftest self-nickname-survives-repeated-source-operations
  (call-with-temp-project
   (lambda (root)
     (let* ((source "(defpackage #:cl-mcp-528-self
  (:use #:cl) (:local-nicknames (#:me #:cl-mcp-528-self)))
(in-package #:cl-mcp-528-self)
(defun helper (a b) (+ a b))
(defun target (a b) (me::helper a b))
")
            (path (namestring (write-source root "self.lisp" source))))
       (assert (not (find-package "CL-MCP-528-SELF")))
       (ok (search "(defun target (a b) ...)" (gethash "content" (lisp-read-file path))))
       (ok (not (find-package "CL-MCP-528-SELF")))
       (let ((edit (lisp-edit-form :file-path path :form-type "defun" :form-name "target"
                                   :operation "replace" :dry-run t
                                   :content "(defun target (a b) (me::helper b a))")))
         (ok (gethash "would_change" edit)))
       (let ((patch (lisp-patch-form :file-path path :form-type "defun" :form-name "target"
                                     :old-text "helper a b" :new-text "helper b a"
                                     :dry-run t)))
         (ok (gethash "would_change" patch))
         (ok (search "(me::helper b a)" (gethash "preview" patch))))
       (ok (equal source (uiop:read-file-string path)))
       (let ((scan (scan-text source "HELPER" :path "self.lisp" :abs-path path)))
         (assert (not (find-package "CL-MCP-528-SELF")))
         (unwind-protect
              (progn
                (load path)
                (ok (= 42 (uiop:symbol-call "CL-MCP-528-SELF" "TARGET" 20 22)))
                (check-nickname-call-sites scan (find-symbol "HELPER" "CL-MCP-528-SELF") '(5)))
           (when (find-package "CL-MCP-528-SELF")
             (delete-package "CL-MCP-528-SELF"))))))))

(deftest discovery-survives-unreadable-vendored-file
 (testing "discovery does not abort when a vendored file signals a plain error on read"
  (call-with-temp-project
   (lambda (root)
     ;; The poison file must live OUTSIDE *PACKAGE-CONTEXT-SKIP-DIRECTORIES*,
     ;; or the walk never reads it and this test passes with the catch-all
     ;; clause deleted. `vendor/` is a real vendoring convention that the
     ;; skip list deliberately does not enumerate -- the point of the
     ;; catch-all is that the list cannot enumerate them all.
     ;;
     ;; No matching defpackage exists anywhere in this project either, so
     ;; DISCOVER-PACKAGE-SPEC's FIND-IF cannot short-circuit before reaching
     ;; the poison file.
     (write-source root "vendor/fake-lib/impl-allegro.lisp"
                   "#+(version>= 9) (defun guarded () nil)")
     (ok (null (discover-package-spec "FD010-NOT-DEFINED-ANYWHERE-PKG"))
      "returns NIL instead of signaling on the poisoned vendored file")))))

(deftest package-specs-in-file-tolerates-feature-expr-error
 (testing "%package-specs-in-file returns NIL instead of signaling on a bad feature expr"
  (call-with-temp-project
   (lambda (root)
     (let ((path (write-source root ".bundle-libs/software/fake-lib/impl-allegro.lisp"
                                "#+(version>= 9) (defun guarded () nil)")))
       (ok (null (cl-mcp/src/package-context::%package-specs-in-file path))
        "poison file yields NIL, no signal"))))))

(deftest call-with-file-package-context-uses-text
 (testing "infers package context from inline text without re-reading disk"
  (call-with-temp-project
   (lambda (root)
     (declare (ignore root))
     (let ((seen nil))
       (call-with-file-package-context "/nonexistent/foo.lisp"
                                       (lambda () (setf seen *package*))
                                       :text "(in-package :cl-user)")
       (ok (eq seen (find-package :cl-user))))))))

(defun %extract-within (seconds text)
  "Return EXTRACT-IN-PACKAGE-NAME-FROM-TEXT of TEXT, or :TIMEOUT when it has
not answered within SECONDS; the thread doing it is destroyed on the way out
whenever it is still running."
  (let* ((result nil)
         (thread (bordeaux-threads:make-thread
                  (lambda ()
                    (setf result (handler-case (extract-in-package-name-from-text text)
                                   (serious-condition (c) c))))
                  :name "package-context-test-extract-within")))
    (unwind-protect
         (progn
           (loop repeat (round (* seconds 100))
                 while (bordeaux-threads:thread-alive-p thread)
                 do (sleep 0.01d0))
           (if (bordeaux-threads:thread-alive-p thread) :timeout result))
      (when (bordeaux-threads:thread-alive-p thread)
        (ignore-errors (bordeaux-threads:destroy-thread thread))))))

(deftest extract-in-package-skips-a-circular-backquote-template
  ;; Issue #285: SBCL's reader never returns from `(a . #1=(b . #1#)) -- its
  ;; backquote reader walks the list to its last cons -- and the header scan
  ;; read every form of a file with that reader.
  (dolist (text (list (format nil "(defmacro q () `(a . #1=(b . #1#)))~%~
                                   (in-package :my-app)")
                      (format nil "(in-package :my-app)~%~
                                   (defmacro q () `(a . #1=(b . #1#)))")
                      (format nil "#+sbcl (defmacro q () `(a . #1=(b . #1#)))~%~
                                   (in-package :my-app)")
                      (format nil "#-sbcl (defmacro q () `(a . #1=(b . #1#)))~%~
                                   (in-package :my-app)")))
    (let ((name (%extract-within 2 text)))
      (ok (and (stringp name) (string-equal name "MY-APP"))
          (format nil "answered ~S for ~S" name text)))))

(deftest extract-in-package-still-finds-headers-written-other-ways
  (testing "headers behind comments, qualified, quoted or conditional still count"
    (dolist (case (list (format nil ";; header~%#| block #| nested |# |#~%~
                                     (cl:in-package :my-app)")
                        "#| c |#(in-package :my-app)"
                        "#||#(in-package :my-app)"
                        (format nil "(;c~% in-package :my-app)")
                        "(#|c|# in-package :my-app)"
                        "(|IN-PACKAGE| :my-app)"
                        (format nil "(defpackage :my-app (:use :cl))~%~
                                     (in-package :my-app)")
                        (format nil "#+sbcl (in-package :my-app)~%(defun f () 1)")
                        (format nil "#+(or) (in-package :other)~%(in-package :my-app)")))
      (let ((name (%extract-within 2 case)))
        (ok (and (stringp name) (string-equal name "MY-APP"))
            (format nil "answered ~S for ~S" name case)))))
  (testing "a form the reader would reject before the header no longer hides it"
    ;; Forms that are not headers are skipped without being read, so an
    ;; unknown package prefix in one no longer ends the scan.
    (let ((name (%extract-within 2 (format nil "(defun f () (nopkg:bar))~%~
                                                (in-package :my-app)"))))
      (ok (and (stringp name) (string-equal name "MY-APP"))
          (format nil "answered ~S" name)))))

(deftest extract-in-package-judges-feature-expressions
  (testing "nested conditionals are judged as the reader would"
    (dolist (case (list (format nil "#+sbcl #-sbcl (foo) (in-package :my-app)")
                        (format nil "#-sbcl #+sbcl (in-package :other) (in-package :my-app)")
                        "#+(and sbcl (not windows)) (in-package :my-app)"
                        "#+sb-thread (in-package :my-app)"
                        ;; In a place that takes one object: after a quote.
                        (format nil "(defun f () (foo '#+sbcl a #-sbcl b))~%~
                                     (in-package :my-app)")
                        (format nil "(defun f () (list #'#+sbcl a #-sbcl b))~%~
                                     (in-package :my-app)")))
      (let ((name (%extract-within 2 case)))
        (ok (and (stringp name) (string-equal name "MY-APP"))
            (format nil "answered ~S for ~S" name case)))))
  (testing "a feature expression FEATUREP rejects is no header and no failure"
    (dolist (pair (list (cons (format nil "#+(version>= 9) (defun g ())~%~
                                           (in-package :my-app)")
                              ;; Skipped like any form the reader would reject
                              ;; before a header, so the header is found.
                              "MY-APP")
                        (cons (format nil "(in-package :my-app)~%~
                                           #+(version>= 9) (defun g ())")
                              "MY-APP")
                        ;; Inside a form whether it yields an object decides
                        ;; where the form ends, so the scan stops there, as
                        ;; the reader would.
                        (cons (format nil "(defun f () #+(version>= 9) 1)~%~
                                           (in-package :my-app)")
                              nil)
                        (cons "#+(and . sbcl) (in-package :my-app)" nil)
                        (cons "#+" nil)))
      (let ((name (%extract-within 2 (car pair))))
        (ok (if (cdr pair)
                (and (stringp name) (string-equal name (cdr pair)))
                (null name))
            (format nil "answered ~S for ~S" name (car pair))))))
  (testing "a backquote template in a feature expression does not hang the scan"
    ;; At top level, and inside a form that is skipped: there SBCL's #+ reads
    ;; its feature expression with *READ-SUPPRESS* off.  At top level the
    ;; conditional and its object end where they end whether it holds or not;
    ;; inside a form they may not, so the scan stops.
    (dolist (pair (list (cons (format nil "#+`(a . #1=(b . #1#)) (defun f ())~%~
                                           (in-package :my-app)")
                              "MY-APP")
                        (cons (format nil "#-`(a . #1=(b . #1#)) (in-package :other)~%~
                                           (in-package :my-app)")
                              "MY-APP")
                        (cons (format nil "(defun f () #+`(a . #1=(b . #1#)) 1)~%~
                                           (in-package :my-app)")
                              nil)
                        (cons (format nil "#+sbcl (defun f () #-`(a . #1=(b . #1#)) 1)~%~
                                           (in-package :my-app)")
                              nil)))
      (let ((name (%extract-within 2 (car pair))))
        (ok (if (cdr pair)
                (and (stringp name) (string-equal name (cdr pair)))
                (null name))
            (format nil "answered ~S for ~S" name (car pair)))))))

(deftest package-specs-in-file-survives-a-feature-expression-featurep-rejects
  (testing "a bad conditional after the header keeps the package's spec"
    (call-with-temp-project
     (lambda (root)
       (let* ((file (write-source root "probe.lisp"
                                  (format nil "(defpackage :probe-pkg (:use :cl)~%  ~
                                                 (:local-nicknames (:a :alexandria)))~%~
                                               (in-package :probe-pkg)~%~
                                               #+(version>= 8 2)~%(defun g () 1)~%")))
              (specs (cl-mcp/src/package-context::%package-specs-in-file file)))
         (ok (find "PROBE-PKG" specs
                   :key #'cl-mcp/src/package-context::package-spec-name
                   :test #'string-equal)
             (format nil "the defpackage's spec is kept: ~S" specs)))))))

(deftest header-scan-refuses-circular-or-backquoted-header-forms
  (testing "a header form whose read would walk a cycle is no header and no hang"
    ;; Labels are an error in what the scan reads for real, so neither the
    ;; backquote reader nor #+, #( or #C ever meets a cycle.
    (dolist (pair '(("(in-package `(a . #1=(b . #1#)))" . nil)
                    ("(in-package #+(and . #1=(sbcl . #1#)) :p)" . nil)
                    ;; The feature expression is X or Y as the inner #+
                    ;; holds or not: no boundary can be trusted after it.
                    ("#+#+(and . #1=(sbcl . #1#)) x y (in-package :p)" . nil)
                    ("(defpackage :p (:use #+(or . #1=(nope . #1#)) :cl))" . nil)
                    ("(in-package #(a . #1=(b . #1#)))" . nil)
                    ("(in-package #C#1=(1 2 . #1#))" . nil)))
      (let ((name (%extract-within 2 (car pair))))
        (ok (if (cdr pair)
                (and (stringp name) (string-equal name (cdr pair)))
                (null name))
            (format nil "answered ~S for ~S" name (car pair))))))
  (testing "a circular header form is not walked for its package spec"
    (call-with-temp-project
     (lambda (root)
       (let* ((file (write-source root "circular-clauses.lisp"
                                  (format nil "(defpackage :p3 . #1=((:use :cl) . #1#))~%~
                                               (in-package :p3)~%")))
              (specs :timeout)
              (read-p nil)
              (thread (bordeaux-threads:make-thread
                       (lambda ()
                         (let ((*project-root* root))
                           (multiple-value-setq (specs read-p)
                             (cl-mcp/src/package-context::%package-specs-in-file file))))
                       :name "package-context-test-circular-clauses")))
         (unwind-protect
              (loop repeat 200
                    while (bordeaux-threads:thread-alive-p thread)
                    do (sleep 0.01d0))
           (when (bordeaux-threads:thread-alive-p thread)
             (ignore-errors (bordeaux-threads:destroy-thread thread))))
         (ok read-p "the scanner read the circular header")
         (ok (null specs) (format nil "no spec, promptly: ~S" specs)))))))

(defun %header-heads (text)
  "Return the heads of the header forms the scan reads from TEXT, as strings,
or :TIMEOUT."
  (let ((forms :timeout)
        (thread nil))
    (unwind-protect
         (progn
           (setf thread (bordeaux-threads:make-thread
                         (lambda ()
                           (setf forms (cl-mcp/src/package-context::%read-header-forms-from-text
                                        text)))
                         :name "package-context-test-header-heads"))
           (loop repeat 200
                 while (bordeaux-threads:thread-alive-p thread)
                 do (sleep 0.01d0)))
      (when (and thread (bordeaux-threads:thread-alive-p thread))
        (ignore-errors (bordeaux-threads:destroy-thread thread))))
    (if (listp forms)
        (mapcar (lambda (form) (string-downcase (symbol-name (car form)))) forms)
        forms)))

(deftest header-scan-keeps-headers-real-libraries-write
  ;; Shapes from Quicklisp libraries the rewritten scan lost and main found.
  (testing "a top-level conditional that does not hold is passed over"
    (dolist (pair (list
                   ;; drakma.asd
                   (cons (format nil "(in-package :cl-user)~%~
                                      #+:lispworks (unless (find-symbol \"X\") (y))~%~
                                      (defpackage :drakma-asd (:use :cl :asdf))~%~
                                      (in-package :drakma-asd)")
                         '("in-package" "defpackage" "in-package"))
                   ;; cl+ssl's src/package.lisp
                   (cons (format nil "(in-package :cl-user)~%~
                                      #+(or) (in-package #:cl+ssl)~%~
                                      (defpackage :cl+ssl (:use :cl))")
                         '("in-package" "defpackage"))
                   ;; moptilities.lisp
                   (cons (format nil "(defpackage :m (:use :cl))~%~
                                      #+Ignore (eval-when (:compile-toplevel) (x))~%~
                                      (in-package :m)")
                         '("defpackage" "in-package"))))
      (ok (equal (%header-heads (car pair)) (cdr pair))
          (format nil "~S for ~S" (%header-heads (car pair)) (car pair)))))
  (testing "a defpackage that shares a clause through a label is read"
    ;; Eclector's code/base/package.lisp.
    (let ((text (format nil "(defpackage :e (:use :cl)~%  ~
                              (:shadow . #1=(#:end-of-file #:read-char))~%  ~
                              (:export . #1#))~%(in-package :e)")))
      (ok (equal (%header-heads text) '("defpackage" "in-package"))
          (format nil "~S" (%header-heads text)))))
  (testing "a suppressed branch of a header form may hold any dispatch"
    (dolist (branch '("(:export #.(x) #'y)" "(:export #(x y))" "(:export #())"
                      "(:export #3(x))" "(:export #* )" "(:export `(x ,y))"))
      (let* ((text (format nil "(defpackage :p (:use :cl) #-sbcl ~A (:nicknames :q))~%~
                                (in-package :p)"
                           branch))
             (forms (cl-mcp/src/package-context::%read-header-forms-from-text text)))
        (ok (and (= 2 (length forms))
                 (find '(:nicknames :q) (first forms) :test #'equal))
            (format nil "~S for ~A" forms branch))))))

(deftest header-scan-judges-shared-feature-expressions-quickly
  (testing "a feature expression built of shared labels is not walked exponentially"
    ;; #30=(and #29# #29#) and so on down: thirty labels, 2^30 paths.
    (let ((dag (let ((text "#1=(and)"))
                 (loop for k from 2 to 30
                       do (setf text (format nil "#~D=(and ~A #~D#)" k text (1- k))))
                 text)))
      (dolist (pair (list (cons (format nil "#+~A (in-package :q)~%(in-package :p)" dag)
                                "P")
                          (cons (format nil "(in-package #+~A :q :p)" dag) nil)))
        (let ((name (%extract-within 2 (car pair))))
          (ok (if (cdr pair)
                  (and (stringp name) (string-equal name (cdr pair)))
                  (null name))
              (format nil "answered ~S" name))))))
  (testing "a doubly false conditional in a header form reads as the reader does"
    (let ((forms (cl-mcp/src/package-context::%read-header-forms-from-text
                  "(defpackage :p #-sbcl #-sbcl (:use :a) (:use :b))")))
      (ok (equal forms '((defpackage :p))) (format nil "~S" forms)))))

(deftest header-scan-keeps-the-readers-form-boundaries
  ;; A #+/#- that does not hold yields no object, so in a place that takes
  ;; one object -- after a quote, say -- the reader takes the next one.
  (testing "a skipped form ends where the reader ends it"
    (dolist (pair (list
                   ;; The quote takes the in-package: no header in the file.
                   (cons (format nil "'#-sbcl ignored (in-package #:keyword)~%~
                                      (defun pr314-foo () 1)")
                         nil)
                   (cons (format nil "'#-sbcl #-sbcl a b (in-package #:keyword)~%~
                                      (defun pr314-foo () 1)")
                         nil)
                   (cons (format nil "(defun f () '#-sbcl x (in-package :other))~%~
                                      (in-package :my-app)")
                         "MY-APP")
                   (cons (format nil "'#+sbcl x~%(in-package :my-app)") "MY-APP")))
      (let ((name (%extract-within 2 (car pair))))
        (ok (if (cdr pair)
                (and (stringp name) (string-equal name (cdr pair)))
                (null name))
            (format nil "answered ~S for ~S" name (car pair))))))
  (testing "a chain of top-level conditionals takes what the reader takes"
    (dolist (pair (list
                   ;; #+sbcl holds; #-sbcl a yields nothing, so it takes the in-package.
                   (cons "#+sbcl #-sbcl a (in-package :my-app)" "MY-APP")
                   ;; The outer #-sbcl takes #-sbcl a (in-package :other).
                   (cons (format nil "#-sbcl #-sbcl a (in-package :other)~%~
                                      (in-package :my-app)")
                         "MY-APP")
                   (cons (format nil "#+sbcl #+sbcl (in-package :my-app)") "MY-APP")
                   ;; SBCL ignores a numeric argument to #+ and #|.
                   (cons "#1+sbcl (in-package :my-app) (in-package :other)" "MY-APP")
                   (cons "#1| c |# (in-package :my-app) (in-package :other)" "MY-APP")))
      (let ((name (%extract-within 2 (car pair))))
        (ok (and (stringp name) (string-equal name (cdr pair)))
            (format nil "answered ~S for ~S" name (car pair))))))
  (testing "a conditional inside a skipped form that cannot be judged ends the scan"
    ;; Whether it yields an object decides where the form ends.
    (dolist (case (list (format nil "'#+(version>= 9) a (in-package #:keyword)~%~
                                     (in-package :my-app)")
                        (format nil "(defun f () '#-(and . #1=(sbcl . #1#)) a)~%~
                                     (in-package :my-app)")))
      (let ((name (%extract-within 2 case)))
        (ok (null name) (format nil "answered ~S for ~S" name case))))))

(deftest header-scan-reads-radix-integers
  (testing "a defpackage holding #x, #b, #o or #r integers is a header"
    (let ((text (format nil "(defpackage #:pr314-size~%  ~
                             (:use #:cl)~%  ~
                             (:size #x20)~%  ~
                             (:local-nicknames (#:a #:alexandria)))~%~%~
                             (in-package #:pr314-size)~%~%~
                             (defun pr314-ensure (x)~%  (a:ensure-list x))~%"))
          (radixes (format nil "(defpackage :p (:size #X20) (:size #b101) (:size #O17) ~
                                (:size #3r12))~%(in-package :p)")))
      (ok (equal "PR314-SIZE" (%extract-within 2 text))
          (format nil "the in-package after it is found: ~S" (%extract-within 2 text)))
      (let ((forms (cl-mcp/src/package-context::%read-header-forms-from-text text)))
        (ok (find '(:size 32) (first forms) :test #'equal)
            (format nil "the size is read as an integer: ~S" (first forms)))
        (ok (equal '(("A" . "ALEXANDRIA"))
                   (cl-mcp/src/package-context::package-spec-local-nicknames
                    (cl-mcp/src/package-context::%extract-package-spec (first forms) nil)))
            "its local nickname is kept"))
      (let ((forms (cl-mcp/src/package-context::%read-header-forms-from-text radixes)))
        (ok (equal '(defpackage :p (:size 32) (:size 5) (:size 15) (:size 5))
                   (first forms))
            (format nil "every radix: ~S" forms))))))

(defun %chain-of (n piece)
  "Return PIECE written N times."
  (with-output-to-string (out)
    (dotimes (i n)
      (write-string piece out))))

(deftest header-scan-labels-do-not-walk-what-they-label
  (testing "a long labelled clause is read without recursing along it"
    ;; SBCL's #n= walks the labelled object along its cdrs, even with no
    ;; #n# in it: 200000 elements exhausted the stack.
    (dolist (pair (list (cons (format nil "(defpackage :p #1=(:export ~A))~%(in-package :p)"
                                      (%chain-of 200000 "a "))
                              "P")
                        ;; The reference inside the labelled object would make
                        ;; the form circular: no header.
                        (cons (format nil "(defpackage :p #1=(:nicknames ~A#1#))~%~
                                           (in-package :p)"
                                      (%chain-of 200000 "a "))
                              nil)))
      (let ((name (%extract-within 5 (car pair))))
        (ok (equal name (cdr pair))
            (format nil "answered ~S, expected ~S" name (cdr pair))))))
  (testing "a shared clause still reads, and a bad label is no header"
    (let ((forms (cl-mcp/src/package-context::%read-header-forms-from-text
                  (format nil "(defpackage :e (:shadow . #1=(#:a #:b)) (:export . #1#))~%~
                               (in-package :e)"))))
      (ok (= 2 (length forms)) (format nil "~S" forms))
      (ok (eq (cdr (third (first forms))) (cdr (fourth (first forms))))
          "the two clauses share their tail, as the text says"))
    (dolist (text (list "(in-package #1#)" "(in-package #1=a #1=b)"
                        (format nil "(defpackage :p (:use . #1=(:cl . #1#)))~%~
                                     (in-package :p)")))
      (ok (null (%extract-within 2 text)) (format nil "no header in ~S" text))))
  (testing "a suppressed #n= yields nothing, as SBCL's does"
    (let ((name (%extract-within 2 (format nil "(defpackage :p #-sbcl (a #1=) (:use :x))~%~
                                                (in-package :p)"))))
      (ok (equal "P" name) (format nil "answered ~S" name)))))
