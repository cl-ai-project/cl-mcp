;;;; tests/clgrep-test.lisp

(defpackage #:cl-mcp/tests/clgrep-test
  (:use #:cl)
    (:import-from #:rove
                #:deftest
                #:testing
                #:ok
                #:signals)
  (:import-from #:cl-mcp/src/fs
                #:*project-root*)
  (:import-from #:cl-mcp/src/utils/paths
                #:native-path-namestring)
  (:import-from #:cl-mcp/src/clgrep
                #:clgrep-search)
  ;; Loaded for the session binding and the cancel notification the
  ;; cancellation test sends.
  (:import-from #:cl-mcp/src/protocol)
  (:import-from #:cl-mcp/src/utils/deadline))

(in-package #:cl-mcp/tests/clgrep-test)

(deftest clgrep-search-returns-results
  (testing "clgrep-search returns list of alists with expected keys (default: no form)"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (let ((results (clgrep-search "defun" :path "src/" :recursive nil)))
        (ok (listp results))
        (ok (> (length results) 0))
        ;; Check that results have expected keys (no :form by default)
        (let ((first-result (first results)))
          (ok (assoc :file first-result))
          (ok (assoc :line first-result))
          (ok (assoc :match first-result))
          (ok (assoc :signature first-result))
          ;; :form should NOT be present by default
          (ok (null (assoc :form first-result)))))))
  (testing "clgrep-search with include-form returns :form key"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (let ((results (clgrep-search "defun" :path "src/" :recursive nil :include-form t)))
        (ok (listp results))
        (ok (> (length results) 0))
        ;; Check that results have :form when include-form is true
        (let ((first-result (first results)))
          (ok (assoc :file first-result))
          (ok (assoc :signature first-result))
          (ok (assoc :form first-result)))))))

(deftest clgrep-search-filters-by-form-type
  (testing "clgrep-search filters results by form-types"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (let ((results (clgrep-search "." :path "src/"
                                    :recursive nil
                                    :form-types '("defparameter"))))
        (ok (listp results))
        ;; All results should be defparameter forms
        (dolist (r results)
          (let ((form-type (cdr (assoc :form-type r))))
            (ok (or (null form-type)
                    (string-equal form-type "defparameter")))))))))

(deftest clgrep-search-names-wrapped-and-untyped-forms
  ;; Issue #322: a defclass inside an eval-when was found by no form_types
  ;; filter, and a FiveAM test came back as [NIL] NIL without its line.
  (let* ((root (asdf:system-source-directory :cl-mcp))
         (file (merge-pathnames "tests/tmp/clgrep-wrapped.lisp" root)))
    (ensure-directories-exist file)
    (with-open-file (out file :direction :output :if-exists :supersede)
      (format out "(in-package :cl-user)~%~%~
                   (eval-when (:compile-toplevel :load-toplevel :execute)~%~
                   ~2@T(defclass wrapped-322 () ())~%~
                   ~2@T(defun wrapped-322-helper (x) x))~%~%~
                   (test untyped-322~%~2@T(is (= 1 1)))~%~%~
                   (defcfun \"int size_of(int type)\" :int)~%~%~
                   (with-upgradability ()~%~2@T(defun wu-fn-322 (x) x))~%~%~
                   (progn (test nested-test-322 (is t)))~%~%~
                   (eval-when (:compile-toplevel) (defclass one-line-322 () ()))~%"))
    (unwind-protect
         (let ((*project-root* root))
           (testing "form_types finds a definition inside a wrapper"
             (let ((results (clgrep-search "wrapped-322" :path "tests/tmp/clgrep-wrapped.lisp"
                                           :form-types '("defclass"))))
               (ok (= 1 (length results)))
               (ok (equal "wrapped-322" (cdr (assoc :form-name (first results)))))
               (ok (= 4 (cdr (assoc :form-start-line (first results)))))))
           (testing "a match inside a wrapped defun is attributed to the defun"
             (let ((result (first (clgrep-search "helper" :path "tests/tmp/clgrep-wrapped.lisp"))))
               (ok (equal "defun" (cdr (assoc :form-type result))))
               (ok (equal "(wrapped-322-helper x)" (cdr (assoc :signature result))))))
           (testing "an untyped form is named by its second element and has no signature"
             (let ((result (first (clgrep-search "is \\(" :path "tests/tmp/clgrep-wrapped.lisp"))))
               (ok (equal "test" (cdr (assoc :form-type result))))
               (ok (equal "untyped-322" (cdr (assoc :form-name result))))
               (ok (null (cdr (assoc :signature result))))))
           (testing "a wrapper with () after its head, an untyped child, a one-line wrapper"
             (flet ((type-of-hit (pattern)
                      (cdr (assoc :form-type
                                  (first (clgrep-search pattern
                                                        :path "tests/tmp/clgrep-wrapped.lisp"))))))
               (ok (equal "defun" (type-of-hit "wu-fn-322")) "with-upgradability ()")
               (ok (equal "test" (type-of-hit "nested-test-322")) "a test inside progn")
               (ok (equal "defclass" (type-of-hit "one-line-322")) "one line")))
           (testing "a string name is read whole"
             (let ((result (first (clgrep-search "size_of" :path "tests/tmp/clgrep-wrapped.lisp"))))
               (ok (equal "\"int size_of(int type)\"" (cdr (assoc :form-name result)))))))
      (ignore-errors (delete-file file)))))

(deftest clgrep-search-filters-by-form-type-vector
  (testing "clgrep-search filters by form-types when passed as vector (JSON array)"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      ;; Pass form-types as a vector (simulating JSON array from MCP client)
      (let ((results (clgrep-search "." :path "src/"
                                    :recursive nil
                                    :form-types #("defparameter"))))
        (ok (listp results))
        (ok (> (length results) 0) "Should find at least one defparameter")
        ;; All results should be defparameter forms only
        (dolist (r results)
          (let ((form-type (cdr (assoc :form-type r))))
            (ok (string-equal form-type "defparameter")
                (format nil "Expected defparameter but got ~A" form-type)))))))
  (testing "clgrep-search with vector form-types filters rare form types correctly"
    ;; Match every line to isolate the effect of the form-type filter.
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (let ((results (clgrep-search "." :path "."
                                    :recursive t
                                    :form-types #("defmethod")))
            ;; The same search unfiltered.  Showing it spans several form
            ;; types is what makes the single-form-type result below evidence
            ;; that the filter ran, rather than an accident of what the
            ;; pattern happened to hit.  Deliberately sampled from src/ rather
            ;; than a directory this suite's own subject matter lives in: the
            ;; evidence should not come from a file the change under test
            ;; happens to add.
            (unfiltered (clgrep-search "." :path "src/"
                                       :recursive nil
                                       :limit 50)))
        (ok (listp results))
        (ok (> (length results) 0) "Should find at least one defmethod")
        (ok (> (length (remove-duplicates
                        (mapcar (lambda (r) (cdr (assoc :form-type r)))
                                unfiltered)
                        :test #'equal))
               1)
            "unfiltered, the same pattern spans several form types")
        ;; All results must be defmethod
        (dolist (r results)
          (let ((form-type (cdr (assoc :form-type r))))
            (ok (string-equal form-type "defmethod")
                (format nil "Expected defmethod but got ~A" form-type))))))))

(deftest clgrep-search-empty-pattern-rejected
  (testing "clgrep-search signals error for empty pattern"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (ok (signals (clgrep-search "" :path "src/")))))
  (testing "clgrep-search signals error for whitespace-only pattern"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (ok (signals (clgrep-search "   " :path "src/"))))))

(deftest clgrep-search-default-limit
  (testing "clgrep-search applies default limit of 200 when limit is not specified"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      ;; Search for "." which matches everything — should be capped at 200
      (let ((results (clgrep-search "." :path "." :recursive t)))
        (ok (listp results))
        (ok (<= (length results) 200)
            (format nil "Expected at most 200 results without explicit limit, got ~A"
                    (length results))))))
  (testing "clgrep-search explicit limit overrides default"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (let ((results (clgrep-search "defun" :path "src/" :recursive nil :limit 3)))
        (ok (listp results))
        (ok (<= (length results) 3)
            (format nil "Expected at most 3 results with explicit limit, got ~A"
                    (length results)))))))

(deftest clgrep-search-case-insensitive
  (testing "clgrep-search with case-insensitive flag"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      ;; Search for "DEFUN" with case-insensitive should find defun forms
      (let ((results (clgrep-search "DEFUN" :path "src/"
                                    :recursive nil
                                    :case-insensitive t)))
        (ok (listp results))
        (ok (> (length results) 0))))))


(deftest clgrep-search-path-parameter
  (testing "clgrep-search with single file path returns only results from that file"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (let ((results (clgrep-search "defun" :path "src/http.lisp")))
        (ok (listp results))
        (ok (> (length results) 0) "Should find defun in http.lisp")
        ;; All results must be from http.lisp only
        (dolist (r results)
          (let ((file (cdr (assoc :file r))))
            (ok (search "http.lisp" file)
                (format nil "Expected http.lisp but got ~A" file)))))))
  (testing "clgrep-search with directory path returns results from multiple files"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (let* ((results (clgrep-search "defun" :path "src/" :recursive nil :limit 50))
             (files (remove-duplicates
                     (mapcar (lambda (r) (cdr (assoc :file r))) results)
                     :test #'string=)))
        (ok (listp results))
        (ok (> (length results) 0) "Should find defun in src/")
        ;; Should have results from multiple files
        (ok (> (length files) 1)
            (format nil "Expected multiple files but got ~A" files)))))
  (testing "clgrep-search single file vs directory returns different result counts"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (let ((single-file-results (clgrep-search "defparameter"
                                                :path "src/fs.lisp"
                                                :form-types '("defparameter")))
            (dir-results (clgrep-search "defparameter"
                                        :path "src/"
                                        :recursive nil
                                        :form-types '("defparameter"))))
        (ok (listp single-file-results))
        (ok (listp dir-results))
        ;; Directory search should find more or equal results
        (ok (>= (length dir-results) (length single-file-results))
            (format nil "Directory (~A) should have >= single file (~A) results"
                    (length dir-results) (length single-file-results)))
        ;; Single file results should all be from fs.lisp
        (dolist (r single-file-results)
          (ok (search "fs.lisp" (cdr (assoc :file r)))))))))

(deftest clgrep-search-accepts-registered-asdf-system-directory
  (testing "an absolute path inside a registered ASDF system outside the project root is searched"
    ;; clgrep-search is read-only, so it uses the same policy as the read tools
    ;; (lisp-read-file / fs-read-file): project root OR a registered system's
    ;; source directory. Without this, discovery on a dependency was blocked
    ;; while reading the very same files was allowed.
    (let ((*project-root* (asdf:system-source-directory :cl-mcp))
          (system-dir (asdf:system-source-directory :alexandria)))
      (ok (not (uiop:subpathp system-dir *project-root*))
          "alexandria must live outside the project root for this test to mean anything")
      (let ((results (clgrep-search "defun" :path (namestring system-dir)
                                    :recursive t :limit 5
                                    :form-types '("defun"))))
        (ok (listp results))
        (ok (> (length results) 0)
            "should find defun forms in the dependency's sources")
        (dolist (r results)
          (ok (string-equal "defun" (cdr (assoc :form-type r))))
          ;; Issue #325: a file outside the root is printed absolute, the path
          ;; lisp-read-file can be given back.
          (ok (uiop:absolute-pathname-p
               (uiop:parse-native-namestring (cdr (assoc :file r))))
              (format nil "~A is absolute" (cdr (assoc :file r)))))))))

(deftest clgrep-search-rejects-path-outside-every-allowed-root
  (testing "a path in neither the project root nor a registered system still signals"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (let ((message (handler-case (progn (clgrep-search "defun" :path "/etc") nil)
                       (error (e) (princ-to-string e)))))
        (ok message "/etc must be rejected")
        (ok (search "/etc" message)
            (format nil "the error must name the rejected path, got: ~A" message))))))

(deftest clgrep-search-path-default-and-relative-unchanged
  (testing "omitting path searches the project root"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (let ((results (clgrep-search "clgrep-search" :recursive t :limit 10)))
        (ok (listp results))
        (ok (> (length results) 0)
            "should find clgrep-search somewhere under the project root"))))
  (testing "a relative path under the project root still resolves"
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (let ((results (clgrep-search "defun" :path "src/" :recursive nil :limit 5)))
        (ok (listp results))
        (ok (> (length results) 0) "should find defun under src/")))))

(defparameter *broken-source*
  (format nil "~{~A~%~}"
          (list "(in-package #:cl-user)"
                ""
                "(defun openerp (ch)"
                "  (list ch))"
                ""
                "(defun matching-closer (ch)"
                "  (list ch)"
                ""
                "(defmacro tokenize (text)"
                "  (list text))"))
  "MATCHING-CLOSER (line 6) is missing its closing ), so it swallows TOKENIZE (line 9).")

(defparameter *healthy-source*
  (format nil "~{~A~%~}"
          (list "(defun healthy-one ()"
                "  (list :alpha)"
                "  (list :alpha))"
                ""
                "(defun healthy-two () :beta)"))
  "Balanced; HEALTHY-ONE matches \"alpha\" and \"list\" on two lines each.")

(defmacro with-broken-fixture ((relative-dir) &body body)
  "Create RELATIVE-DIR under the cl-mcp project root holding broken.lisp and
healthy.lisp, bind *project-root* to that root, run BODY, delete the directory."
  `(let* ((*project-root* (asdf:system-source-directory :cl-mcp))
          (dir (uiop:ensure-directory-pathname
                (merge-pathnames ,relative-dir *project-root*))))
     (ensure-directories-exist dir)
     (unwind-protect
          (progn
            (with-open-file (out (merge-pathnames "broken.lisp" dir)
                                 :direction :output :if-exists :supersede)
              (write-string *broken-source* out))
            (with-open-file (out (merge-pathnames "healthy.lisp" dir)
                                 :direction :output :if-exists :supersede)
              (write-string *healthy-source* out))
            ,@body)
       (uiop:delete-directory-tree dir :validate t))))

(defun %call-clgrep (pattern &rest kvs)
  "Call the clgrep-search tool handler with PATTERN plus KVS argument pairs and
return (VALUES text payload): the rendered summary and the result hash."
  (let* ((args (apply #'cl-mcp/src/tools/helpers:make-ht "pattern" pattern kvs))
         (response (cl-mcp/src/clgrep::clgrep-search-handler
                    (cl-mcp/src/state:make-state) 1 args))
         (payload (gethash "result" response))
         (content (and payload (gethash "content" payload))))
    (values (and content (plusp (length content)) (gethash "text" (aref content 0)))
            payload)))

(deftest clgrep-discovers-files-before-starting-the-search-timer
  (with-broken-fixture ("tests/tmp/clgrep-discovery/")
    (let ((deadlines nil))
      (cl-mcp/src/utils/clgrep:semantic-grep
       dir "alpha" :timeout-seconds 5
       :resolve-path (lambda (entry parent)
                       (ok (equal parent (truename dir)))
                       (ok (not sb-sys:*interrupts-enabled*))
                       (ok (not sb-sys:*allow-with-interrupts*))
                       (push cl-mcp/src/utils/clgrep:*search-deadline* deadlines)
                       entry))
      (ok (equal '(nil nil) deadlines)))))

(deftest clgrep-reuses-the-permission-of-a-resolved-directory
  ;; Model a directory admitted by ASDF at the start of the search. Its
  ;; descendants must stay searchable without consulting the registry again.
  (uiop:with-temporary-file (:pathname file :type "lisp")
    (let* ((*project-root* (asdf:system-source-directory :cl-mcp))
           (target (truename file))
           (directory (uiop:pathname-directory-pathname target)))
      (ok (not (cl-mcp/src/utils/paths:allowed-read-path target)))
      (ok (equal target (cl-mcp/src/clgrep::%readable-search-target file directory nil))))))

(defclass counted-source-system (asdf:system)
  ((reads :initform 0 :accessor source-reads)
   (interruptible :accessor source-read-interruptible-p)))

(defmethod asdf:system-source-file :before ((system counted-source-system))
  (setf (source-read-interruptible-p system)
        (or sb-sys:*interrupts-enabled* sb-sys:*allow-with-interrupts*))
  (incf (source-reads system)))

(deftest clgrep-reads-registered-roots-once-per-search
  (let* ((base (uiop:ensure-directory-pathname
                (sb-posix:mkdtemp
                 (uiop:native-namestring (merge-pathnames "links-XXXXXX"
                                                          (uiop:temporary-directory))))))
         (*project-root* (merge-pathnames "project/" base))
         (dependency (merge-pathnames "lib/" base))
         (name (format nil "clgrep-linked-~D" (random 1000000000)))
         (system (make-instance 'counted-source-system :name name
                                :source-file (merge-pathnames (format nil "~A.asd" name)
                                                              dependency))))
    (unwind-protect
         (progn
           (ensure-directories-exist *project-root*)
           (ensure-directories-exist dependency)
           (asdf/system-registry:register-system system)
           (dotimes (i 12)
             (let* ((file (format nil "target-~D.lisp" i))
                    (target (merge-pathnames file (if (evenp i) dependency base)))
                    (link (merge-pathnames (format nil "link-~D.lisp" i) *project-root*)))
               (with-open-file (out target :direction :output)
                 (write-line "(defun linked () :probe)" out))
               (sb-posix:symlink (namestring target) (namestring link))))
           (setf (source-reads system) 0)
           (multiple-value-bind (hits timed-out skipped) (clgrep-search ":probe" :recursive t)
             (ok (= 1 (source-reads system)))
             (ok (not timed-out))
             (ok (not (source-read-interruptible-p system)))
             (ok (= 6 skipped))
             (ok (= 6 (length hits)))
             (ok (every (lambda (hit)
                          (uiop:string-prefix-p (uiop:native-namestring (truename dependency))
                                                (cdr (assoc :file hit))))
                        hits)))
           ;; An external starting path shares the snapshot with its descendants.
           (setf (source-reads system) 0)
           (ok (= 6 (length (clgrep-search ":probe" :path dependency :recursive t))))
           (ok (= 1 (source-reads system)))
           (asdf:clear-system name)
           (multiple-value-bind (hits timed-out skipped) (clgrep-search ":probe" :recursive t)
             (ok (not timed-out))
             (ok (null hits))
             (ok (= 12 skipped))))
      (when (eq system (asdf:registered-system name)) (asdf:clear-system name))
      (uiop:delete-directory-tree base :validate t))))

(deftest clgrep-prefers-direct-directory-ignore-rules
  (with-broken-fixture ("tests/tmp/clgrep-direct/")
    (labels ((write-source (name)
               (let ((path (merge-pathnames name dir)))
                 (ensure-directories-exist path)
                 (with-open-file (out path :direction :output)
                   (write-line "(defun direct () :direct-probe)" out))))
             (ignore-lines (name &rest rules)
               (let ((path (merge-pathnames name dir)))
                 (ensure-directories-exist path)
                 (with-open-file (out path :direction :output)
                   (dolist (rule rules) (write-line rule out)))))
             (link (name target)
               (sb-posix:symlink target (namestring (merge-pathnames name dir))))
             (check (expected)
               (multiple-value-bind (hits timed-out skipped)
                   (clgrep-search ":direct-probe" :path dir :recursive t)
                 (ok (not timed-out))
                 (ok (zerop skipped))
                 (ok (equal (mapcar (lambda (name)
                                      (concatenate 'string "tests/tmp/clgrep-direct/" name))
                                    expected)
                            (sort (mapcar (lambda (hit) (cdr (assoc :file hit))) hits)
                                  #'string<))))))
      (write-source "src/source.lisp")
      (testing "an ignored route to src cannot hide the direct source, in either order"
        (dolist (parent '("docs/" "zdocs/"))
          (let ((alias (concatenate 'string parent "src")))
            (ignore-lines (concatenate 'string parent ".gitignore") "*.lisp")
            (link alias "../src")
            (unwind-protect (check '("src/source.lisp"))
              (sb-posix:unlink (namestring (merge-pathnames alias dir)))))))
      (testing "direct exclusions and inclusions win over conflicting aliases"
        (dolist (path '("real/hidden.lisp" "real/sec.lisp" "t/a.lisp" "t/b.lisp" "t/c.lisp"))
          (write-source path))
        (ignore-lines ".gitignore" "alink/hidden.lisp" "/real/sec.lisp" "l1/a.lisp" "l2/b.lisp")
        (link "alink" "real")
        (link "blink" "real")
        (link "l1" "t")
        (link "l2" "t")
        (check '("real/hidden.lisp" "src/source.lisp" "t/a.lisp" "t/b.lisp" "t/c.lisp"))))))

(deftest clgrep-uses-link-names-for-inherited-ignore-rules
  (with-broken-fixture ("tests/tmp/clgrep-ignore-link/")
    (let ((real (merge-pathnames "real/" dir))
          (link (merge-pathnames "link" dir)))
      (ensure-directories-exist real)
      (with-open-file (out (merge-pathnames ".gitignore" dir) :direction :output)
        (format out "real/~%link/hidden.lisp~%"))
      (with-open-file (out (merge-pathnames ".gitignore" real) :direction :output)
        (write-line "local.lisp" out))
      (dolist (name '("hidden" "local" "visible"))
        (with-open-file (out (merge-pathnames (format nil "~A.lisp" name) real)
                             :direction :output)
          (format out "(defun ~A () :link-probe)" name)))
      (sb-posix:symlink "real" (namestring link))
      (unwind-protect
           (let ((hits (clgrep-search ":link-probe" :path dir :recursive t)))
             (ok (equal '("tests/tmp/clgrep-ignore-link/real/visible.lisp")
                        (mapcar (lambda (hit) (cdr (assoc :file hit))) hits))))
        (sb-posix:unlink (namestring link))))))

(deftest clgrep-checks-linked-files-and-directories
  (let* ((base (uiop:ensure-directory-pathname
                (sb-posix:mkdtemp
                 (uiop:native-namestring (merge-pathnames "grep-XXXXXX"
                                                          (uiop:temporary-directory))))))
         (*project-root* (merge-pathnames "project/" base))
         (outside (merge-pathnames "other/" base))
         (links '("out" "alias.lisp" "back" "dup.lisp" "broken.lisp")))
    (unwind-protect
         (progn
           (dolist (dir (list *project-root* outside))
             (ensure-directories-exist dir)
             (with-open-file (s (merge-pathnames "sample.lisp" dir) :direction :output)
               (format s "(defun ~A () :probe)" (if (eq dir outside) "private" "local"))))
           (loop for name in links
                 for target in '("../other" "../other/sample.lisp" "." "sample.lisp" "missing")
                 do (sb-posix:symlink target (namestring (merge-pathnames name *project-root*))))
           (multiple-value-bind (text payload)
               (%call-clgrep ":probe" "recursive" t "include_form" t)
             (ok (= 1 (gethash "count" payload)))
             (ok (search "local" text))
             (let ((hit (elt (gethash "matches" payload) 0)))
               (ok (= 1 (length (gethash "match_lines" hit)))))
             (ok (not (search "private" (with-output-to-string (s) (yason:encode payload s)))))
             (ok (eql 2 (gethash "skipped_paths" payload)))
             (ok (search "Skipped 2" text))))
      (dolist (link links)
        (ignore-errors (sb-posix:unlink (namestring (merge-pathnames link *project-root*)))))
      (uiop:delete-directory-tree base :validate t))))

(deftest clgrep-keeps-searching-after-invalid-utf8
  (uiop:with-temporary-file (:pathname file :type "lisp" :stream out
                             :element-type '(unsigned-byte 8))
    (write-sequence (sb-ext:string-to-octets
                     (format nil "(defun probe-before () 1)~%(defun probe-during () \"")) out)
    (write-byte 255 out)
    (write-sequence (sb-ext:string-to-octets
                     (format nil "\")~%(defun probe-after () 3)")) out)
    (finish-output out)
    (let ((*project-root* (uiop:pathname-directory-pathname file)))
      (multiple-value-bind (text payload) (%call-clgrep "probe-" "path" (namestring file))
        (declare (ignore text))
        (let ((matches (gethash "matches" payload)))
          (ok (= 3 (gethash "count" payload)))
          (ok (equal '(1 2 3) (map 'list (lambda (hit) (gethash "line" hit)) matches)))
          (ok (equal (list "(defun probe-before () 1)"
                           (format nil "(defun probe-during () \"~C\")" (code-char #xfffd))
                           "(defun probe-after () 3)")
                     (map 'list (lambda (hit) (gethash "match" hit)) matches))))))))

(deftest clgrep-search-tool-lists-matches-inside-an-unterminated-form
  (with-broken-fixture ("tests/tmp/clgrep-broken/")
    (multiple-value-bind (text payload)
        (%call-clgrep "def(un|macro) (openerp|matching-closer|tokenize)"
                      "path" "tests/tmp/clgrep-broken/")
      (testing "every definition is visible in the text, the swallowed one included"
        (ok (search "broken.lisp:3 [defun] (openerp ch)" text))
        (ok (search "broken.lisp:6 [defun] (matching-closer ch)" text))
        (ok (search "broken.lisp:9 [defun] (matching-closer ch)" text)
            "the line inside the unterminated form gets its own line in the text"))
      (testing "the note names the file and the line where the unclosed form opens"
        ;; Project-relative, not bare: the note's own advice is to run
        ;; lisp-check-parens on this file, so the name has to be one that tool
        ;; accepts.  "broken.lisp" would send it to the project root.
        (ok (search "NOTE: tests/tmp/clgrep-broken/broken.lisp does not parse" text))
        (ok (search "a form opened at line 6" text))
        (ok (search "form type and signature are those of the unclosed form" text))
        (ok (search "lisp-check-parens" text)))
      (testing "the payload carries the same facts"
        (let* ((matches (gethash "matches" payload))
               (swallowed (find 9 matches :key (lambda (m) (gethash "line" m)))))
          (ok swallowed)
          (ok (eq t (gethash "unterminated" swallowed)))
          (ok (= 1 (length (gethash "match_lines" swallowed))))
          (ok (= 1 (length (gethash "notes" payload)))))))))

(deftest clgrep-search-tool-form-types-still-lists-matches-inside-an-unterminated-form
  (with-broken-fixture ("tests/tmp/clgrep-broken-types/")
    (testing "a swallowed defmacro passes a form_types filter it cannot be typed against"
      (multiple-value-bind (text payload)
          (%call-clgrep "defmacro tokenize" "path" "tests/tmp/clgrep-broken-types/"
                        "form_types" (vector "defmacro"))
        (ok (= 1 (gethash "count" payload)))
        (ok (search "broken.lisp:9 [defun] (matching-closer ch)" text))
        (ok (search "NOTE: tests/tmp/clgrep-broken-types/broken.lisp does not parse" text))
        (ok (search "regardless of any form_types filter" text)
            "the note says the filter did not decide this match")
        (ok (search "form type and signature are those of the unclosed form" text))))
    (testing "without the filter the same match is found, attributed the same way"
      (multiple-value-bind (text payload)
          (%call-clgrep "defmacro tokenize" "path" "tests/tmp/clgrep-broken-types/")
        (ok (= 1 (gethash "count" payload)))
        (ok (search "broken.lisp:9 [defun] (matching-closer ch)" text))
        (ok (search "NOTE: tests/tmp/clgrep-broken-types/broken.lisp does not parse" text))))
    (testing "a healthy file is still filtered out by form_types, with no note"
      (multiple-value-bind (text payload)
          (%call-clgrep "defun healthy-one" "path" "tests/tmp/clgrep-broken-types/"
                        "form_types" (vector "defmacro"))
        (ok (= 0 (gethash "count" payload)))
        (ok (search "0 matches" text))
        (ok (null (search "NOTE:" text)))))))

(deftest clgrep-search-tool-healthy-files-keep-grouping-and-get-no-note
  (with-broken-fixture ("tests/tmp/clgrep-healthy/")
    (multiple-value-bind (text payload)
        (%call-clgrep "alpha" "path" "tests/tmp/clgrep-healthy/")
      (testing "two matching lines in one balanced form are still one entry"
        (ok (= 1 (gethash "count" payload)))
        (ok (= 2 (length (gethash "match_lines" (aref (gethash "matches" payload) 0))))))
      (testing "no note when the search touched no unterminated form"
        (ok (null (search "NOTE:" text)))
        (ok (null (gethash "notes" payload)))))))

(deftest clgrep-search-tool-broken-file-does-not-affect-a-healthy-neighbour
  (with-broken-fixture ("tests/tmp/clgrep-mixed/")
    (multiple-value-bind (text payload)
        (%call-clgrep "list" "path" "tests/tmp/clgrep-mixed/")
      (let ((healthy (remove-if-not (lambda (m) (search "healthy.lisp" (gethash "file" m)))
                                    (coerce (gethash "matches" payload) 'list))))
        (ok (= 1 (length healthy)) "healthy-one's two list lines still group into one entry")
        (ok (notany (lambda (m) (gethash "unterminated" m)) healthy)))
      (ok (= 1 (/ (length (cl-ppcre:all-matches "NOTE:" text)) 2))
          "exactly one note, for the one broken file")
      (ok (= 1 (length (gethash "notes" payload)))))))

(deftest clgrep-search-file-field-can-be-handed-to-a-read-tool
  (testing "a hit under a search root is named relative to the project root"
    ;; The workflow this tool exists for is clgrep-search -> lisp-read-file, so
    ;; its :file has to be what that tool takes.  Relative to the SEARCH ROOT it
    ;; is not: searching src/ reported src/http.lisp as "http.lisp", which names
    ;; a file at the project root that does not exist.
    (let ((*project-root* (asdf:system-source-directory :cl-mcp)))
      (let ((results (clgrep-search "defun" :path "src/" :recursive nil :limit 5)))
        (ok (plusp (length results)) "the search must find something to judge")
        (dolist (r results)
          (let ((file (cdr (assoc :file r))))
            (ok (uiop:string-prefix-p "src/" file)
                (format nil "expected a project-relative path, got ~S" file))
            (ok (probe-file (merge-pathnames file *project-root*))
                (format nil "~S must name a file that exists" file)))))))
  (testing "a hit under a bracketed directory is not escaped for the pathname reader"
    ;; NAMESTRING wrote cg[br]/x.lisp as cg\[br]/x.lisp, so the path the tool
    ;; displayed named nothing on disk and could not be read back.
    (let* ((*project-root* (asdf:system-source-directory :cl-mcp))
           (dir (uiop:parse-native-namestring
                 (format nil "~Atests/tmp/cgsearch[br]/"
                         (native-path-namestring *project-root*))
                 :ensure-directory t))
           (file (merge-pathnames (uiop:parse-native-namestring "x.lisp") dir)))
      (ensure-directories-exist dir)
      (unwind-protect
           (progn
             (with-open-file (out file :direction :output :if-exists :supersede)
               (format out "(defun cgsearch-probe () 42)~%"))
             (let ((results (clgrep-search "cgsearch-probe" :path "tests/tmp/"
                                           :recursive t :limit 5)))
               (ok (plusp (length results)) "the bracketed file must be searched at all")
               (let ((found (cdr (assoc :file (first results)))))
                 (ok (search "cgsearch[br]" found)
                     (format nil "the brackets must survive unescaped, got ~S" found))
                 (ok (not (find #\\ found))
                     (format nil "nothing may be escaped into it, got ~S" found))
                 (ok (probe-file (merge-pathnames
                                  (uiop:parse-native-namestring found) *project-root*))
                     (format nil "~S must name the file on disk" found)))))
        (ignore-errors (delete-file file))
        (ignore-errors (uiop:delete-empty-directory dir))))))

(defparameter *runaway-source*
  (format nil "(defun runaway ()~%  \"~%~A~%\")~%"
          (concatenate 'string (make-string 40 :initial-element #\a) "b"))
  "A line of forty a's and a b, on which (a*)*[^ab] backtracks exponentially --
26 already take seconds -- so the search does not end on its own: issue #286.")

(defun %call-within (seconds thunk)
  "Call THUNK on a thread of its own and return (VALUES result finished-p),
FINISHED-P false when it has not returned within SECONDS.  The thread is
destroyed on the way out whenever it is still running."
  (let* ((result nil)
         (done nil)
         (thread (bordeaux-threads:make-thread
                  (lambda ()
                    (setf result (multiple-value-list (funcall thunk))
                          done t))
                  :name "clgrep-test-call-within")))
    (unwind-protect
         (progn
           (loop repeat (round (* seconds 100))
                 until done
                 do (sleep 0.01d0))
           (values result done))
      (when (bordeaux-threads:thread-alive-p thread)
        (ignore-errors (bordeaux-threads:destroy-thread thread))))))

(defmacro with-runaway-fixture ((relative-dir) &body body)
  "Create RELATIVE-DIR under the cl-mcp project root holding runaway.lisp, bind
*project-root* to that root, run BODY, delete the directory."
  `(let* ((*project-root* (asdf:system-source-directory :cl-mcp))
          (dir (uiop:ensure-directory-pathname
                (merge-pathnames ,relative-dir *project-root*))))
     (ensure-directories-exist dir)
     (unwind-protect
          (progn
            (with-open-file (out (merge-pathnames "runaway.lisp" dir)
                                 :direction :output :if-exists :supersede)
              (write-string *runaway-source* out))
            ,@body)
       (uiop:delete-directory-tree dir :validate t))))

(deftest clgrep-search-tool-stops-at-its-deadline
  (testing "a pattern that backtracks without end is stopped and says so"
    (with-runaway-fixture ("tests/tmp/clgrep-runaway/")
      (multiple-value-bind (result finished)
          (let ((root *project-root*))
            ;; A new thread sees the global *PROJECT-ROOT*, not this binding.
            (%call-within 10 (lambda ()
                               (let ((*project-root* root))
                                 (%call-clgrep "(a*)*[^ab]"
                                               "path" "tests/tmp/clgrep-runaway/"
                                               "timeout_seconds" 1)))))
        (ok finished "the search answered within ten seconds")
        (when finished
          (destructuring-bind (text payload) result
            (ok (and payload (eq t (gethash "timed_out" payload)))
                (format nil "timed_out is true: ~S" (and payload (gethash "timed_out" payload))))
            (ok (and text (search "stopped after 1 second" text))
                (format nil "the text says the search was cut short: ~A" text))
            ;; Lines 1 and 2 of runaway.lisp match before the line the
            ;; deadline strikes; they are found until then, so returned.
            (ok (and payload (plusp (gethash "count" payload)))
                (format nil "the hits found before the deadline are kept: ~A" text))))))))

(deftest clgrep-search-skips-what-is-not-a-regular-file
  (testing "a FIFO named like a Lisp file is not opened, so the search cannot block on it"
    (with-runaway-fixture ("tests/tmp/clgrep-fifo/")
      (let ((fifo (merge-pathnames "tests/tmp/clgrep-fifo/pipe.lisp" *project-root*))
            (root *project-root*)
            (finished nil))
        (uiop:run-program (list "mkfifo" (uiop:native-namestring fifo)))
        (unwind-protect
             (multiple-value-bind (result done)
                 (%call-within 5 (lambda ()
                                   (let ((*project-root* root))
                                     (%call-clgrep "defun" "path" "tests/tmp/clgrep-fifo/"
                                                   "timeout_seconds" 1))))
               (setf finished done)
               (ok finished "the search answered")
               (when finished
                 (ok (search "runaway.lisp" (first result))
                     (format nil "the regular file is still searched: ~A" (first result)))))
          ;; Only a search that blocked in open on the FIFO needs a writer to
          ;; release it.  A non-blocking open for writing does, when a reader
          ;; waits, and fails at once (ENXIO) when none is left: no thread is
          ;; started, so none can stay blocked after the test.
          (unless finished
            (ignore-errors
             (sb-posix:close (sb-posix:open (uiop:native-namestring fifo)
                                            (logior sb-posix:o-wronly
                                                    sb-posix:o-nonblock))))))))))

(deftest clgrep-search-tool-stops-when-its-request-is-cancelled
  (testing "notifications/cancelled for a running search ends it"
    (with-runaway-fixture ("tests/tmp/clgrep-cancel/")
      (let* ((session "clgrep-cancel-test")
             (root *project-root*)
             (response nil)
             (thread (bordeaux-threads:make-thread
                      (lambda ()
                        (let ((cl-mcp/src/protocol:*current-session-id* session)
                              (*project-root* root))
                          (setf response
                                (cl-mcp/src/clgrep::clgrep-search-handler
                                 (cl-mcp/src/state:make-state) 77
                                 (cl-mcp/src/tools/helpers:make-ht
                                  "pattern" "(a*)*[^ab]"
                                  "path" "tests/tmp/clgrep-cancel/"
                                  "timeout_seconds" 60)))))
                      :name "clgrep-test-cancelled-search")))
        (unwind-protect
             (progn
               ;; The cancellation is sent once the search's region exists.
               (ok (cl-mcp/src/utils/deadline:wait-until
                    (lambda ()
                      (gethash (cons session 77) cl-mcp/src/inline-cancel::*regions*))
                    :timeout 10)
                   "the search is running")
               (let ((cl-mcp/src/protocol:*current-session-id* session))
                 (cl-mcp/src/protocol::%handle-cancel-notification
                  (cl-mcp/src/tools/helpers:make-ht "requestId" 77)))
               (ok (cl-mcp/src/utils/deadline:wait-until
                    (lambda () (not (bordeaux-threads:thread-alive-p thread)))
                    :timeout 3)
                   "the search ends within three seconds of the cancellation")
               (let ((payload (and response (gethash "result" response))))
                 (ok (and payload (eq t (gethash "isError" payload)))
                     (format nil "it answers with an error result: ~S"
                             (and payload (gethash "content" payload))))))
          (when (bordeaux-threads:thread-alive-p thread)
            (ignore-errors (bordeaux-threads:destroy-thread thread))))))))
