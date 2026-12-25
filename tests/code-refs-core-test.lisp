;;;; tests/code-refs-core-test.lisp
;;;;
;;;; Unit tests for cl-mcp/src/code-refs-core: reading a symbol as written
;;;; without interning it, and deciding which scan sites name a symbol.

(defpackage #:cl-mcp/tests/code-refs-core-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/tools/helpers
                #:arg-validation-error
                #:make-ht)
  (:import-from #:cl-mcp/src/code-refs-core
                #:parse-symbol-text
                #:parse-target-designator
                #:resolve-target
                #:qualified-symbol-name
                #:symbol-kind
                #:resolve-site-token
                #:resolve-scan-forms
                #:merge-references
                #:build-references-report
                #:place-references-in-source))

(in-package #:cl-mcp/tests/code-refs-core-test)

;;; Packages with known contents, so resolution is checked against them
;;; rather than against whatever the image happens to hold.

(defpackage #:cl-mcp-refs-core-a
  (:use #:cl)
  (:export #:shared)
  (:intern #:inner))

(defpackage #:cl-mcp-refs-core-b
  (:use #:cl)
  (:intern #:shared))

(defpackage #:cl-mcp-refs-core-c
  (:use #:cl)
  (:local-nicknames (#:aa #:cl-mcp-refs-core-a)))

(defpackage #:cl-mcp-refs-core-d
  (:use #:cl #:cl-mcp-refs-core-a))

(defun %validation-error-p (thunk)
  "True when calling THUNK signals ARG-VALIDATION-ERROR."
  (handler-case (progn (funcall thunk) nil)
    (arg-validation-error () t)))

(deftest parse-symbol-text-splits-and-upcases
  (testing "unqualified, single and double colon, escapes and keywords"
    (flet ((parts (text) (multiple-value-list (parse-symbol-text text))))
      (ok (equal '("FOO" nil nil) (parts "foo")))
      (ok (equal '("FOO" "PKG" nil) (parts "pkg:foo")))
      (ok (equal '("FOO" "PKG" nil) (parts "pkg::foo")))
      (ok (equal '("" "PKG" nil) (parts "pkg::||")))
      (ok (eq :external (nth-value 3 (parse-symbol-text "|p:g|:item" :report-marker t))))
      (ok (eq :internal (nth-value 3 (parse-symbol-text "p::|i:j|" :report-marker t))))
      (ok (eq :keyword (nth-value 3 (parse-symbol-text ":abc" :report-marker t))))
      (ok (equal '("Foo" nil nil) (parts "|Foo|")))
      (ok (equal '("aB" "P" nil) (parts "p::\\a|B|")))
      (ok (equal '("FOO" "KEYWORD" nil) (parts ":foo")))
      (ok (equal '("CL-MCP/SRC/X" nil nil) (parts "  cl-mcp/src/x "))))))

(deftest parse-symbol-text-reports-malformed-input
  (testing "text that is not a symbol name comes back with a reason"
    (flet ((problem (text) (nth-value 2 (parse-symbol-text text))))
      (ok (stringp (problem "")))
      (ok (stringp (problem "   ")))
      (ok (stringp (problem "pkg:")))
      (ok (stringp (problem "a:b:c")))
      (ok (stringp (problem "a:::b")))
      (ok (stringp (problem "#:foo")))
      (ok (stringp (problem "|open")))
      (ok (stringp (problem "foo\\")))
      (ok (null (nth-value 0 (parse-symbol-text "a:b:c")))))))

(deftest parse-symbol-text-can-require-a-qualified-token
  (dolist (text '("eq" ":eq" "::eq" "pkg:eq extra" "pkg:(eq)" "pkg:eq;comment" "#:pkg:eq"))
    (multiple-value-bind (name package problem) (parse-symbol-text text :require-package t)
      (ok (null name))
      (ok (null package))
      (ok (stringp problem))))
  (flet ((parts (text) (multiple-value-list (parse-symbol-text text :require-package t))))
    (ok (equal '("EQ" "PKG" nil) (parts "pkg:eq")))
    (ok (equal '("a b" "PKG" nil) (parts "pkg::|a b|")))
    (ok (equal '("A B" "P:KG" nil) (parts "|P:KG|:a\\ b")))))

(deftest parse-symbol-text-applies-single-escapes-inside-bars
  (testing "a backslash quotes the next character inside |...| too (CLHS 2.4.8.1)"
    ;; Every expectation below is the name and package SBCL's own reader
    ;; produces for the same text; the lexer is wrong whenever it disagrees.
    (flet ((parts (text) (multiple-value-list (parse-symbol-text text))))
      (ok (equal '("AB" nil nil) (parts "|A\\B|")))
      (ok (equal '("A\\B" nil nil) (parts "|A\\\\B|")))
      (ok (equal '("A|B" nil nil) (parts "|A\\|B|")))
      (ok (equal '("AB" "PKG" nil) (parts "pkg:|A\\B|")))
      (ok (equal '("AB" "PKG" nil) (parts "|PKG|:|A\\B|")))
      (ok (equal '("a b" nil nil) (parts "|a b|")))
      (ok (equal '("Ab" nil nil) (parts "a\\b")))
      (ok (equal '("|" nil nil) (parts "\\|")))
      ;; |A|B| is a reader error in SBCL: the third | opens a quote nothing
      ;; closes.  It must stay a problem, so callers keep failing closed.
      (ok (stringp (nth-value 2 (parse-symbol-text "|A|B|"))))
      (ok (null (nth-value 0 (parse-symbol-text "|A|B|"))))))
  (testing "an escaped or quoted colon does not separate a package"
    ;; The escape clause now runs before the package separator, so these pin
    ;; that precedence: each is one symbol name, not a qualified reference.
    (flet ((parts (text) (multiple-value-list (parse-symbol-text text))))
      (ok (equal '(":" nil nil) (parts "\\:")))
      (ok (equal '(":" nil nil) (parts "|:|")))
      (ok (equal '("A:B" nil nil) (parts "|A:B|")))
      (ok (equal '("a::b" nil nil) (parts "|a::b|"))))))

(deftest parse-target-designator-signals-validation-errors
  (testing "keywords and malformed text are argument errors"
    (ok (%validation-error-p (lambda () (parse-target-designator ":foo"))))
    (ok (%validation-error-p (lambda () (parse-target-designator ""))))
    (ok (equal '("FOO" "PKG") (multiple-value-list (parse-target-designator "pkg::foo"))))))

(deftest resolve-target-finds-without-interning
  (testing "found, internal through one colon, not found, missing package"
    (multiple-value-bind (symbol status package-name name)
        (resolve-target "cl-mcp-refs-core-a:shared")
      (ok (eq :found status))
      (ok (eq symbol (find-symbol "SHARED" "CL-MCP-REFS-CORE-A")))
      (ok (equal "CL-MCP-REFS-CORE-A" package-name))
      (ok (equal "SHARED" name)))
    (ok (eq :found (nth-value 1 (resolve-target "cl-mcp-refs-core-a:inner")))
        "a single colon reaches an internal symbol")
    (ok (eq :found (nth-value 1 (resolve-target "shared" :package "cl-mcp-refs-core-a"))))
    (ok (eq :found (nth-value 1 (resolve-target "aa:shared" :package "cl-mcp-refs-core-c")))
        "the package argument's local nicknames apply")
    (multiple-value-bind (symbol status package-name name)
        (resolve-target "cl-mcp-refs-core-a::never-interned-xyz")
      (ok (null symbol))
      (ok (eq :not-found status))
      (ok (equal "CL-MCP-REFS-CORE-A" package-name))
      (ok (equal "NEVER-INTERNED-XYZ" name)))
    (ok (null (nth-value 1 (find-symbol "NEVER-INTERNED-XYZ" "CL-MCP-REFS-CORE-A")))
        "looking a symbol up must not intern it")
    (ok (eq :package-not-found (nth-value 1 (resolve-target "no-such-package-xyz::foo"))))
    (ok (eq :package-not-found
            (nth-value 1 (resolve-target "foo" :package "no-such-package-xyz"))))
    (ok (null (find-package "NO-SUCH-PACKAGE-XYZ")))))

(deftest resolve-target-accepts-every-package-designator
  (testing "a keyword, a package object and NIL are honoured like a name"
    (let ((shared (find-symbol "SHARED" "CL-MCP-REFS-CORE-A")))
      (multiple-value-bind (symbol status package-name)
          (resolve-target "shared" :package :cl-mcp-refs-core-a)
        (ok (eq :found status) "a keyword designator names the lookup package")
        (ok (eq shared symbol))
        (ok (equal "CL-MCP-REFS-CORE-A" package-name)))
      (multiple-value-bind (symbol status package-name)
          (resolve-target "shared" :package (find-package "CL-MCP-REFS-CORE-A"))
        (ok (eq :found status) "a package object names the lookup package")
        (ok (eq shared symbol))
        (ok (equal "CL-MCP-REFS-CORE-A" package-name)))
      (ok (eq :found (nth-value 1 (resolve-target "aa:shared"
                                                  :package (find-package "CL-MCP-REFS-CORE-C"))))
          "a package object's local nicknames apply")
      (ok (equal "COMMON-LISP-USER" (nth-value 2 (resolve-target "shared" :package nil)))
          "NIL still means COMMON-LISP-USER")
      (ok (eq :package-not-found
              (nth-value 1 (resolve-target "foo" :package :no-such-package-xyz)))
          "a keyword naming no package is reported, not replaced by COMMON-LISP-USER"))))

(deftest qualified-symbol-name-follows-the-reader
  (testing "external, internal, keyword and uninterned"
    (ok (equal "CL-MCP-REFS-CORE-A:SHARED"
               (qualified-symbol-name (find-symbol "SHARED" "CL-MCP-REFS-CORE-A"))))
    (ok (equal "CL-MCP-REFS-CORE-A::INNER"
               (qualified-symbol-name (find-symbol "INNER" "CL-MCP-REFS-CORE-A"))))
    (ok (equal ":TEST" (qualified-symbol-name :test)))
    (ok (equal "#:LOOSE" (qualified-symbol-name (make-symbol "LOOSE"))))))

(deftest symbol-kind-names-what-a-symbol-denotes
  (testing "most specific kind first"
    (ok (equal "special-operator" (symbol-kind 'if)))
    (ok (equal "macro" (symbol-kind 'deftest)))
    (ok (equal "generic-function" (symbol-kind 'print-object)))
    (ok (equal "function" (symbol-kind 'parse-symbol-text)))
    (ok (equal "constant" (symbol-kind 'most-positive-fixnum)))
    (ok (equal "variable" (symbol-kind '*package*)))
    (ok (equal "unbound" (symbol-kind (find-symbol "INNER" "CL-MCP-REFS-CORE-A"))))))

(deftest resolve-site-token-judges-each-spelling
  (testing "inherited, nicknamed, other symbol, and missing packages"
    (let ((shared (find-symbol "SHARED" "CL-MCP-REFS-CORE-A")))
      (ok (eq :match (resolve-site-token "shared" "CL-MCP-REFS-CORE-A" shared)))
      (ok (eq :match (resolve-site-token "shared" "cl-mcp-refs-core-d" shared))
          "inherited through :use, designator written in lower case")
      (ok (eq :match (resolve-site-token "aa:shared" "CL-MCP-REFS-CORE-C" shared))
          "package-local nickname of the site's package")
      (ok (eq :other (resolve-site-token "shared" "CL-MCP-REFS-CORE-B" shared))
          "same name, different symbol")
      (ok (eq :other (resolve-site-token "shared" "CL-MCP-REFS-CORE-C" shared))
          "absent from the site's package")
      (multiple-value-bind (verdict missing)
          (resolve-site-token "shared" "NOT-LOADED-PKG-XYZ" shared)
        (ok (eq :unresolved verdict))
        (ok (equal "NOT-LOADED-PKG-XYZ" missing)))
      (multiple-value-bind (verdict missing)
          (resolve-site-token "nope-xyz:shared" "CL-MCP-REFS-CORE-A" shared)
        (ok (eq :unresolved verdict))
        (ok (equal "NOPE-XYZ" missing)))
      (ok (null (nth-value 1 (find-symbol "SHARED" "CL-MCP-REFS-CORE-C")))
          "resolution must not intern into the site's package"))))

;;; Scan sites, merge and report

(defun %site (token &key (line 1) (kind "call") shadowed-by)
  "Return a scan site object as CL-MCP/SRC/CODE-REFS-SCAN:SCAN-TEXT builds it."
  (make-ht "line" line "column" 1 "kind" kind "token" token
           "context" token "shadowed_by" shadowed-by))

(defun %form (path index in-package sites &key test-name form-name)
  "Return a scan form object for PATH holding SITES."
  (make-ht "path" path "abs_path" (concatenate 'string "/abs/" path)
           "index" index "start_line" (* 10 index) "end_line" (+ 5 (* 10 index))
           "form_type" "defun" "form_name" form-name
           "test_name" test-name "test_framework" (and test-name "rove")
           "in_package" in-package "context" "(defun ..."
           "sites" (coerce sites 'vector)))

(defun %xref (truename index &key (type "call") (caller "c") caller-symbol (line 12)
                                  stale (scan-status :scanned))
  "Return an xref entry plist as CL-MCP/SRC/CODE-CORE collects it.
LINE defaults to one inside %RESOLVED's default span (lines 10 to 15), since
MERGE-REFERENCES only trusts an index whose form holds the entry's line."
  (list :type type :caller caller :caller-symbol caller-symbol
        :truename truename :path (subseq truename 5) :line line :context "ctx"
        :form-index index :stale stale :scan-status scan-status))

(defun %resolved (truename index &key (start-line 10) test-name form-name
                                      (sites (list (list :line 11 :column 3 :kind "call"
                                                         :context "(shared)"
                                                         :shadowed-by nil))))
  "Return a resolved form plist as RESOLVE-SCAN-FORMS returns it."
  (list :truename truename :path (subseq truename 5) :index index
        :start-line start-line :end-line (+ start-line 5)
        :form-type "defun" :form-name form-name
        :test-name test-name :test-framework (and test-name "rove")
        :context "(defun x" :sites sites))

(defun %with-origin (refs origin)
  "Return the references among REFS whose origin is ORIGIN."
  (remove-if-not (lambda (ref) (equal origin (gethash "origin" ref))) refs))

(deftest resolve-scan-forms-keeps-only-the-target
  (testing "matches kept, other symbols dropped, missing packages counted"
    (let ((shared (find-symbol "SHARED" "CL-MCP-REFS-CORE-A"))
          (forms (list (%form "a.lisp" 1 "CL-MCP-REFS-CORE-A"
                              (list (%site "shared" :line 11)
                                    (%site "shared" :line 12 :kind "quoted")))
                       (%form "b.lisp" 2 "CL-MCP-REFS-CORE-B"
                              (list (%site "shared" :line 21)))
                       (%form "c.lisp" 3 "NOT-LOADED-PKG-XYZ"
                              (list (%site "shared") (%site "shared"))
                              :test-name "c-test"))))
      (multiple-value-bind (resolved unresolved)
          (resolve-scan-forms forms shared :macro-p t)
        (ok (= 1 (length resolved)))
        (ok (equal '("macro" "quoted")
                   (mapcar (lambda (site) (getf site :kind)) (getf (first resolved) :sites)))
            "a call becomes macro when the target is a macro")
        (ok (equal "/abs/a.lisp" (getf (first resolved) :truename)))
        (ok (= 1 (length unresolved)))
        (ok (= 2 (getf (first unresolved) :count)))
        (ok (equal '("c-test") (getf (first unresolved) :tests)))
        (ok (equal "NOT-LOADED-PKG-XYZ" (getf (first unresolved) :package)))))))

(deftest resolve-scan-forms-accepts-lists-from-json
  (testing "sites parsed back from JSON arrive as a list"
    (let ((form (%form "a.lisp" 1 "CL-MCP-REFS-CORE-A" '())))
      (setf (gethash "sites" form) (list (%site "shared")))
      (ok (= 1 (length (resolve-scan-forms (list form)
                                           (find-symbol "SHARED" "CL-MCP-REFS-CORE-A"))))))))

(deftest merge-references-three-outcomes
  (testing "xref and source together, xref alone, source alone"
    (let ((refs (merge-references
                 (list (%xref "/abs/a.lisp" 1 :caller "a" :caller-symbol "P::A")
                       (%xref "/abs/a.lisp" 2 :caller "hidden" :line 20)
                       (%xref "/abs/z.lisp" nil :line 40 :scan-status :not-scanned))
                 (list (%resolved "/abs/a.lisp" 1 :form-name "a")
                       (%resolved "/abs/a.lisp" 3 :start-line 30 :form-name "*top*")))))
      (ok (= 4 (length refs)))
      (let ((both (first (%with-origin refs "xref+source"))))
        (ok (equal "P::A" (gethash "caller_symbol" both)))
        (ok (= 1 (length (gethash "call_sites" both))))
        (ok (= 10 (gethash "line" both)) "line is the enclosing form's start")
        (ok (equal "a" (gethash "form_name" both)))
        (ok (null (gethash "note" both))))
      (let ((xref-only (%with-origin refs "xref")))
        (ok (= 2 (length xref-only)))
        (ok (find-if (lambda (ref) (search "macro expansion" (gethash "note" ref))) xref-only))
        (ok (find-if (lambda (ref) (search "not scanned" (gethash "note" ref))) xref-only))
        (ok (every (lambda (ref) (zerop (length (gethash "call_sites" ref)))) xref-only)))
      (let ((source-only (first (%with-origin refs "source"))))
        (ok (equal "*top*" (gethash "caller" source-only)))
        (ok (null (gethash "caller_symbol" source-only)))
        (ok (equal '("call") (coerce (gethash "types" source-only) 'list)))
        (ok (search "not in xref" (gethash "note" source-only)))))))

(deftest merge-references-groups-types-and-prefers-named-callers
  (testing "one form, two xref kinds, a lambda and a named caller"
    (let* ((refs (merge-references
                  ;; Both stale, as an edit not yet reloaded leaves a file's
                  ;; entries: a stale entry beside a fresh one is a definition
                  ;; gone from the file.
                  (list (%xref "/abs/a.lisp" 1 :type "call" :caller "(lambda)" :stale t)
                        (%xref "/abs/a.lisp" 1 :type "reference" :caller "named"
                                               :caller-symbol "P::NAMED" :stale t))
                  ;; Named after the stale entry's caller: a stale entry meets
                  ;; its form by name.
                  (list (%resolved "/abs/a.lisp" 1 :test-name "a-test" :form-name "named"))))
           (ref (first refs)))
      (ok (= 1 (length refs)))
      (ok (equal '("call" "reference") (coerce (gethash "types" ref) 'list)))
      (ok (equal "call" (gethash "type" ref)))
      (ok (equal "named" (gethash "caller" ref)))
      (ok (eq t (gethash "stale" ref)))
      (ok (search "reload" (gethash "note" ref)))
      (ok (equal "a-test" (gethash "name" (gethash "test" ref)))))))

(deftest merge-references-validates-the-index-against-the-line-span
  (testing "an index within the form's span still meets that form"
    (let* ((refs (merge-references
                  (list (%xref "/abs/a.lisp" 5 :caller "b" :caller-symbol "P::B" :line 50))
                  (list (%resolved "/abs/a.lisp" 5 :start-line 50 :form-name "b"))))
           (ref (first refs)))
      (ok (= 1 (length refs)))
      (ok (equal "xref+source" (gethash "origin" ref)))
      (ok (equal "P::B" (gethash "caller_symbol" ref)))))
  (testing "a shifted index meets the form whose span holds the entry's line"
    ;; The parent skipped a #+feature form SBCL counted: SBCL's index for
    ;; each caller is one more than the parent's.
    (let ((refs (merge-references
                 (list (%xref "/abs/a.lisp" 5 :caller "a" :caller-symbol "P::A" :line 40)
                       (%xref "/abs/a.lisp" 6 :caller "b" :caller-symbol "P::B" :line 50))
                 (list (%resolved "/abs/a.lisp" 4 :start-line 40 :form-name "a")
                       (%resolved "/abs/a.lisp" 5 :start-line 50 :form-name "b")))))
      (ok (= 2 (length refs)))
      (ok (every (lambda (ref) (equal "xref+source" (gethash "origin" ref))) refs))
      (ok (equal '(("a" . "P::A") ("b" . "P::B"))
                 (mapcar (lambda (ref)
                           (cons (gethash "form_name" ref) (gethash "caller_symbol" ref)))
                         refs))
          "each caller keeps its own form")
      (ok (every (lambda (ref) (null (gethash "note" ref))) refs))))
  (testing "no form holding the line leaves the entry unmatched, grouped on its line"
    (let* ((refs (merge-references
                  (list (%xref "/abs/a.lisp" 5 :caller "gated" :caller-symbol "P::GATED"
                                               :line 70)
                        (%xref "/abs/a.lisp" 5 :type "reference" :caller "gated"
                                               :caller-symbol "P::GATED" :line 70)
                        (%xref "/abs/b.lisp" 5 :caller "elsewhere" :line 52))
                  (list (%resolved "/abs/a.lisp" 5 :start-line 50 :form-name "b"))))
           (xref-only (%with-origin refs "xref"))
           (gated (find "gated" xref-only
                        :key (lambda (ref) (gethash "caller" ref)) :test #'equal))
           (source-only (first (%with-origin refs "source"))))
      (ok (= 3 (length refs)))
      (ok (= 2 (length xref-only)))
      (ok (and gated (= 70 (gethash "line" gated))) "reported on the entry's own line")
      (ok (and gated (equal '("call" "reference") (coerce (gethash "types" gated) 'list)))
          "entries on the same line share one reference")
      (ok (and gated (null (gethash "form_name" gated))))
      (ok (find "elsewhere" xref-only :key (lambda (ref) (gethash "caller" ref)) :test #'equal)
          "a form in another file never holds the line")
      (ok (and source-only (equal "b" (gethash "form_name" source-only)))
          "the form the index named is left to the source scan"))))

(deftest merge-references-meets-a-stale-entry-by-its-callers-name
  ;; After forms are inserted above a caller and the file is not reloaded, the
  ;; entry's index and line both land in a shifted neighbour: by index and span
  ;; the merge listed non-callers as callers and the real callers as "not in
  ;; xref".
  (testing "a defun meets the form of its name, wherever it moved"
    (let* ((refs (merge-references
                  (list (%xref "/abs/a.lisp" 5 :caller "b" :caller-symbol "P::B"
                                               :line 50 :stale t))
                  (list (%resolved "/abs/a.lisp" 5 :start-line 50 :form-name "inserted")
                        (%resolved "/abs/a.lisp" 7 :start-line 70 :form-name "b"))))
           (b (find "b" refs :key (lambda (ref) (gethash "form_name" ref)) :test #'equal))
           (inserted (find "inserted" refs :key (lambda (ref) (gethash "form_name" ref))
                           :test #'equal)))
      (ok (and b (equal "xref+source" (gethash "origin" b)) (= 70 (gethash "line" b)))
          "the caller is met with its own form")
      (ok (and inserted (equal "source" (gethash "origin" inserted)))
          "the form now at its old place is not taken for it")
      (ok (and inserted (search "reload" (gethash "note" inserted))
               (not (search "not in xref" (gethash "note" inserted))))
          "and a form of a stale file is not said to be missing from xref")))
  (testing "a method meets the form of its specializers"
    (let* ((refs (merge-references
                  ;; Written as %FORMAT-XREF-CALLER writes a method's name.
                  (list (%xref "/abs/a.lisp" 5 :caller "(defmethod eval-node (binop-node t))"
                                               :caller-symbol "P::EVAL-NODE" :line 50 :stale t))
                  (list (%resolved-of-type "/abs/a.lisp" 5 "defmethod"
                                           "eval-node ((node num-node) env)"
                                           :start-line 50)
                        (%resolved-of-type "/abs/a.lisp" 6 "defmethod"
                                           "eval-node ((node binop-node) env)"
                                           :start-line 60))))
           (met (first (%with-origin refs "xref+source"))))
      (ok (and met (equal "eval-node ((node binop-node) env)" (gethash "form_name" met)))
          (format nil "met with the binop-node method: ~S"
                  (and met (gethash "form_name" met))))))
  (testing "an entry no form of its name holds is left unplaced, not given a neighbour"
    ;; A deftest deleted from its file: its line now lies in the next test.
    (let* ((refs (merge-references
                  (list (%xref "/abs/a.lisp" 3 :caller "temp-ref" :caller-symbol "P::TEMP-REF"
                                               :line 32 :stale t))
                  (list (%resolved "/abs/a.lisp" 3 :start-line 30 :form-name "kept-test"
                                                   :test-name "kept-test"))))
           (temp (find "P::TEMP-REF" refs :key (lambda (ref) (gethash "caller_symbol" ref))
                                          :test #'equal)))
      (ok (and temp (null (gethash "form_name" temp)))
          "it is not met with the test now at its line")
      (ok (and temp (search "fresh worker" (gethash "note" temp)))
          "and its note says a deleted definition stays until a fresh worker"))))

(defun %resolved-of-type (truename index form-type form-name &key (start-line (* 10 index)))
  "Return a resolved form plist like %RESOLVED's, of FORM-TYPE."
  (let ((form (%resolved truename index :start-line start-line :form-name form-name)))
    (setf (getf form :form-type) form-type)
    form))

(deftest merge-references-meets-a-stale-method-only-with-its-own-specializers
  ;; With one method of the name left, the entry of a deleted method was met
  ;; with it, specializers unchecked: a method that does not call the symbol
  ;; was listed as its caller.
  (let* ((refs (merge-references
                (list (%xref "/abs/a.lisp" 5 :caller "(defmethod eval-node (binop-node t))"
                                             :caller-symbol "P::EVAL-NODE" :line 50 :stale t))
                (list (%resolved-of-type "/abs/a.lisp" 5 "defmethod"
                                         "eval-node ((node num-node) env)" :start-line 50))))
         (num (find "eval-node ((node num-node) env)" refs
                    :key (lambda (ref) (gethash "form_name" ref)) :test #'equal)))
    (ok (and num (equal "source" (gethash "origin" num)))
        "the num-node method is not taken for the binop-node one"))
  (testing "a qualifier tells two methods of one specializer apart"
    (let* ((refs (merge-references
                  (list (%xref "/abs/a.lisp" 5 :caller "(defmethod gf before (node t))"
                                               :caller-symbol "P::GF" :line 50 :stale t))
                  (list (%resolved-of-type "/abs/a.lisp" 5 "defmethod" "gf ((x node) y)"
                                           :start-line 50)
                        (%resolved-of-type "/abs/a.lisp" 6 "defmethod" "gf :before ((x node) y)"
                                           :start-line 60))))
           (met (first (%with-origin refs "xref+source"))))
      (ok (and met (equal "gf :before ((x node) y)" (gethash "form_name" met)))
          (format nil "met with the :before method: ~S" (and met (gethash "form_name" met))))))
  (testing "a function's entry is not met with a class of its name"
    (let ((refs (merge-references
                 (list (%xref "/abs/a.lisp" 5 :caller "foo" :caller-symbol "P::FOO"
                                              :line 50 :stale t))
                 (list (%resolved-of-type "/abs/a.lisp" 5 "defclass" "foo" :start-line 50)))))
      (ok (null (%with-origin refs "xref+source")) "the defclass is not its caller"))))

(deftest merge-references-compares-a-stale-methods-specializers-in-order
  ;; The specializers were compared as sets, so the entry of a deleted (A B)
  ;; method was met with the (B A) method still in the file -- and a
  ;; parameter named like a class matched the class.
  (flet ((met-form (caller forms)
           (let ((met (first (%with-origin
                              (merge-references
                               (list (%xref "/abs/a.lisp" 5 :caller caller
                                                            :caller-symbol "P::COMBINE"
                                                            :line 50 :stale t))
                               forms)
                              "xref+source"))))
             (and met (gethash "form_name" met)))))
    (ok (null (met-form "(defmethod combine (a-node b-node))"
                        (list (%resolved-of-type "/abs/a.lisp" 5 "defmethod"
                                                 "combine ((x b-node) (y a-node))"
                                                 :start-line 50))))
        "(A B) is not (B A)")
    (ok (equal "combine ((x a-node) (y b-node))"
               (met-form "(defmethod combine (a-node b-node))"
                         (list (%resolved-of-type "/abs/a.lisp" 5 "defmethod"
                                                  "combine ((x b-node) (y a-node))"
                                                  :start-line 50)
                               (%resolved-of-type "/abs/a.lisp" 6 "defmethod"
                                                  "combine ((x a-node) (y b-node))"
                                                  :start-line 60))))
        "and is met with its own")
    (ok (null (met-form "(defmethod combine (node t))"
                        (list (%resolved-of-type "/abs/a.lisp" 5 "defmethod"
                                                 "combine ((node num-node) env)"
                                                 :start-line 50))))
        "a parameter named NODE is no NODE specializer")
    (ok (equal "combine ((x (eql :a)) y)"
               (met-form "(defmethod combine ((eql :a) t))"
                         (list (%resolved-of-type "/abs/a.lisp" 5 "defmethod"
                                                  "combine ((x (eql :a)) y)"
                                                  :start-line 50))))
        "an EQL specializer and an unspecialized parameter")))

(deftest merge-references-tells-a-class-from-its-namesake-in-another-package
  ;; The specializers were compared by name alone, so the entry of a deleted
  ;; method on A:NODE was met with the method on B:NODE still in the file --
  ;; which the scan writes "combine ((n node))" too, its prefix dropped: only
  ;; the specializer tokens as written tell them apart.
  (let ((a (or (find-package "CLMCP-SPEC-PROBE-A") (make-package "CLMCP-SPEC-PROBE-A" :use '())))
        (b (or (find-package "CLMCP-SPEC-PROBE-B") (make-package "CLMCP-SPEC-PROBE-B" :use '()))))
    (unwind-protect
         (let* ((a-node (intern "NODE" a))
                (entry (append (%xref "/abs/a.lisp" 5
                                      :caller "(defmethod combine (node))"
                                      :caller-symbol "P::COMBINE" :line 50 :stale t)
                               (list :specializer-keys
                                     (cl-mcp/src/code-refs-core::%method-specializer-keys
                                      `(sb-pcl::fast-method combine (,a-node))))))
                (specializer (lambda (token)
                               (cl-mcp/src/tools/helpers:make-ht
                                "kind" "class" "token" token
                                "in_package" "CLMCP-SPEC-PROBE-A")))
                (b-node-form (append (%resolved-of-type "/abs/a.lisp" 5 "defmethod"
                                                        "combine ((n node))" :start-line 50)
                                     (list :specializers
                                           (list (funcall specializer
                                                          "clmcp-spec-probe-b:node")))))
                (a-node-form (append (%resolved-of-type "/abs/a.lisp" 6 "defmethod"
                                                        "combine ((n node))" :start-line 60)
                                     (list :specializers (list (funcall specializer "node"))))))
           (export (intern "NODE" b) b)
           (flet ((met (forms)
                    (let ((ref (first (%with-origin (merge-references (list entry) forms)
                                                    "xref+source"))))
                      (and ref (gethash "line" ref)))))
             (ok (null (met (list b-node-form)))
                 "A:NODE's method is not met with B:NODE's, written with its prefix")
             (ok (eql 60 (met (list b-node-form a-node-form)))
                 "and is met with its own")))
      (delete-package a)
      (delete-package b))))

(deftest merge-references-tells-a-caller-and-an-eql-datum-from-their-namesakes
  ;; The caller was matched by its bare name, so A:CALLER's stale entry was met
  ;; with B:CALLER's definition; and (eql 'a:node) keyed as (eql 'b:node).
  (let ((a (or (find-package "CLMCP-NAME-PROBE-A") (make-package "CLMCP-NAME-PROBE-A" :use '())))
        (b (or (find-package "CLMCP-NAME-PROBE-B") (make-package "CLMCP-NAME-PROBE-B" :use '()))))
    (unwind-protect
         (let ((a-caller (intern "CALLER" a))
               (a-node (intern "NODE" a)))
           (intern "CALLER" b)
           (export (intern "NODE" b) b)
           (flet ((met (entry forms)
                    (let ((ref (first (%with-origin (merge-references (list entry) forms)
                                                    "xref+source"))))
                      (and ref (gethash "line" ref))))
                  (defun-form (index line package)
                    (append (%resolved "/abs/a.lisp" index :start-line line :form-name "caller")
                            (list :name-token "caller" :in-package package)))
                  (eql-form (index line token)
                    (append (%resolved-of-type "/abs/a.lisp" index "defmethod"
                                               "combine ((n (eql 'node)))" :start-line line)
                            (list :name-token "combine" :in-package "CLMCP-NAME-PROBE-A"
                                  :specializers
                                  (list (cl-mcp/src/tools/helpers:make-ht
                                         "kind" "eql" "token" token
                                         "in_package" "CLMCP-NAME-PROBE-A"))))))
             (let ((entry (%xref "/abs/a.lisp" 5 :caller "caller"
                                 :caller-symbol (cl-mcp/src/code-refs-core:qualified-symbol-name
                                                 a-caller)
                                 :line 50 :stale t)))
               (ok (null (met entry (list (defun-form 5 50 "CLMCP-NAME-PROBE-B"))))
                   "A:CALLER's entry is not met with B:CALLER's definition")
               (ok (eql 60 (met entry (list (defun-form 5 50 "CLMCP-NAME-PROBE-B")
                                            (defun-form 6 60 "CLMCP-NAME-PROBE-A"))))
                   "and is met with its own"))
             (let ((entry (append (%xref "/abs/a.lisp" 5
                                         :caller "(defmethod combine ((eql node)))"
                                         :caller-symbol
                                         (cl-mcp/src/code-refs-core:qualified-symbol-name
                                          (intern "COMBINE" a))
                                         :line 50 :stale t)
                                  (list :specializer-keys
                                        (cl-mcp/src/code-refs-core::%method-specializer-keys
                                         `(sb-pcl::fast-method combine ((eql ,a-node))))))))
               (ok (null (met entry (list (eql-form 5 50 "(eql 'clmcp-name-probe-b:node)"))))
                   "(eql 'a:node) is not (eql 'b:node)")
               (ok (eql 60 (met entry (list (eql-form 5 50 "(eql 'clmcp-name-probe-b:node)")
                                            (eql-form 6 60 "(eql 'node)"))))
                   "and is met with its own"))
             (ok (equal (cl-mcp/src/code-refs-core::%method-specializer-keys
                         '(sb-pcl::fast-method combine ((eql nil))))
                        (cl-mcp/src/code-refs-core::%form-specializer-keys
                         (list (cl-mcp/src/tools/helpers:make-ht
                                "kind" "eql" "token" "(eql nil)"
                                "in_package" "CLMCP-NAME-PROBE-A"))))
                 "an unquoted (eql nil) keys as SBCL's (eql nil) does")
             ;; A datum that is no symbol keys by its value, as EQL compares:
             ;; #\A is not #\a, 1 is not 1.0.
             (flet ((same-p (datum text)
                      (equal (cl-mcp/src/code-refs-core::%method-specializer-keys
                              `(sb-pcl::fast-method combine ((eql ,datum))))
                             (cl-mcp/src/code-refs-core::%form-specializer-keys
                              (list (cl-mcp/src/tools/helpers:make-ht
                                     "kind" "eql" "token" (format nil "(eql ~A)" text)
                                     "in_package" "CLMCP-NAME-PROBE-A"))))))
               (ok (same-p #\A "#\\A"))
               (ok (not (same-p #\A "#\\a")) "#\\A is not #\\a")
               (ok (same-p 5 "5"))
               (ok (not (same-p 1 "1.0")) "1 is not 1.0")
               (ok (same-p 16 "#x10") "a number in another notation")
               (ok (not (same-p 5 "five")) "a datum the source does not spell as a literal"))))
      (delete-package a)
      (delete-package b))))

(deftest merge-references-leaves-out-a-definition-gone-from-a-reloaded-file
  ;; Staleness is per definition: after a reload, a definition deleted from the
  ;; file keeps its old date, and that one entry made every form of the file
  ;; stale, for as long as the worker lived.
  (multiple-value-bind (refs gone)
      (merge-references
       (list (%xref "/abs/a.lisp" 1 :caller "kept" :caller-symbol "P::KEPT" :line 12)
             (%xref "/abs/a.lisp" 2 :caller "deleted" :caller-symbol "P::DELETED"
                                    :line 22 :stale t))
       (list (%resolved "/abs/a.lisp" 1 :form-name "kept")
             (%resolved "/abs/a.lisp" 3 :start-line 30 :form-name "*top*")))
    (ok (notany (lambda (ref) (eq t (gethash "stale" ref))) refs)
        "no form of the reloaded file is stale")
    (ok (null (find "P::DELETED" refs :key (lambda (ref) (gethash "caller_symbol" ref))
                                       :test #'equal))
        "the deleted definition is not listed")
    (ok (equal '("P::DELETED") (mapcar (lambda (entry) (getf entry :caller-symbol)) gone))
        "but returned, for the report to mention")))

(deftest build-references-report-names-the-macros-a-hidden-call-may-come-from
  ;; A call xref recorded but no site shows was said to be "produced by a macro
  ;; expansion" without naming any macro, while the same report's via_macros
  ;; named the project macro whose expansion writes the symbol.
  (let* ((refs (merge-references
                (list (%xref "/abs/m.lisp" 1 :caller "run-line" :caller-symbol "P::RUN-LINE"
                                             :line 12))
                '()))
         (report (build-references-report :symbol "p::evaluate" :refs refs
                                          :via-macros (list "P::CALC")))
         (ref (aref (gethash "refs" report) 0)))
    (ok (search "P::CALC" (gethash "note" ref))
        (format nil "the note names the macro: ~S" (gethash "note" ref)))))

(deftest merge-references-flags-xref-types-no-site-shows
  (flet ((site (kind &optional (line 11))
           (list :line line :column 3 :kind kind :context "ctx" :shadowed-by nil))
         (kinds (ref)
           (map 'list (lambda (site) (gethash "kind" site)) (gethash "call_sites" ref))))
    (flet ((merge-one (xrefs sites)
             (merge-references xrefs
                               (list (%resolved "/abs/a.lisp" 1 :form-name "f" :test-name "f-test"
                                                                :sites sites)))))
      (testing "a call xref beside only a quoted site merges, and the note names the call"
        (let* ((refs (merge-one (list (%xref "/abs/a.lisp" 1 :caller "f" :caller-symbol "P::F"))
                                (list (site "quoted"))))
               (ref (first refs))
               (note (gethash "note" ref)))
          (ok (= 1 (length refs)) "not split")
          (ok (equal "xref+source" (gethash "origin" ref)))
          (ok (equal '("quoted") (kinds ref)) "the quoted site is still listed")
          (ok (equal "f" (gethash "form_name" ref)))
          (ok (and (stringp note) (search "xref records a call here" note)))
          (ok (and (stringp note) (search "function passed by name" note)))))
      (testing "a call xref beside a function site carries no note"
        (let ((refs (merge-one (list (%xref "/abs/a.lisp" 1 :caller "f"))
                               (list (site "function")))))
          (ok (= 1 (length refs)))
          (ok (equal "xref+source" (gethash "origin" (first refs))))
          (ok (null (gethash "note" (first refs))))))
      (testing "a set xref beside only a reference site gets a set note"
        (let* ((refs (merge-one (list (%xref "/abs/a.lisp" 1 :type "set" :caller "f"))
                                (list (site "reference"))))
               (note (gethash "note" (first refs))))
          (ok (= 1 (length refs)))
          (ok (equal "xref+source" (gethash "origin" (first refs))))
          (ok (and (stringp note) (search "xref records a set here" note)))))
      (testing "call and reference xrefs beside call and reference sites carry no note"
        (let ((refs (merge-one (list (%xref "/abs/a.lisp" 1 :type "call" :caller "f")
                                     (%xref "/abs/a.lisp" 1 :type "reference" :caller "f"))
                               (list (site "call") (site "reference" 12)))))
          (ok (= 1 (length refs)))
          (ok (null (gethash "note" (first refs))))))
      (testing "reference and set xrefs beside the set site of an incf carry no note"
        ;; SBCL records both a reference and a set for (incf *v*), whose place
        ;; the scan calls a set.
        (let ((refs (merge-one (list (%xref "/abs/a.lisp" 1 :type "reference" :caller "f")
                                     (%xref "/abs/a.lisp" 1 :type "set" :caller "f"))
                               (list (site "set")))))
          (ok (= 1 (length refs)))
          (ok (null (gethash "note" (first refs))))))
      (testing "every type no site shows is named"
        (let ((note (gethash "note"
                             (first (merge-one (list (%xref "/abs/a.lisp" 1 :type "call")
                                                     (%xref "/abs/a.lisp" 1 :type "set"))
                                               (list (site "quoted")))))))
          (ok (and (stringp note) (search "xref records a call and a set here" note)))
          (ok (and (stringp note) (search "shows as such" note)))))
      (testing "a stale entry keeps the stale note"
        (let ((note (gethash "note"
                             (first (merge-one (list (%xref "/abs/a.lisp" 1 :caller "f" :stale t))
                                               (list (site "quoted")))))))
          (ok (and (stringp note) (search "reload" note))))))
    (testing "a source-only form with only template or method sites carries no note"
      (let ((refs (merge-references
                   '()
                   (list (%resolved "/abs/a.lisp" 1 :sites (list (site "template")))
                         (%resolved "/abs/a.lisp" 2 :start-line 20
                                                    :sites (list (site "method" 21)))
                         (%resolved "/abs/a.lisp" 3 :start-line 30
                                                    :sites (list (site "template" 31)
                                                                 (site "bind" 32)))))))
        (ok (= 3 (length refs)))
        (ok (null (gethash "note" (first refs))))
        (ok (null (gethash "note" (second refs))))
        (ok (search "not in xref" (gethash "note" (third refs)))
            "one site of a kind xref records is enough for the note")))))

(deftest build-references-report-sorts-limits-and-lists-tests
  (testing "sorted by path and line, cut to LIMIT, counted in full"
    (let* ((refs (merge-references
                  '()
                  (list (%resolved "/abs/b.lisp" 1 :test-name "b-test")
                        (%resolved "/abs/a.lisp" 2 :start-line 20)
                        (%resolved "/abs/a.lisp" 1 :start-line 10))))
           (report (build-references-report :symbol "p::x" :resolved-symbol "P::X"
                                            :status :found :kind "function"
                                            :project-only t :limit 2 :refs refs)))
      (ok (= 3 (gethash "count" report)))
      (ok (= 2 (gethash "file_count" report)))
      (ok (= 2 (length (gethash "refs" report))))
      (ok (eq t (gethash "truncated" report)))
      (ok (equal '("a.lisp" "a.lisp")
                 (map 'list (lambda (ref) (gethash "path" ref)) (gethash "refs" report))))
      (ok (equal '(10 20)
                 (map 'list (lambda (ref) (gethash "line" ref)) (gethash "refs" report))))
      (ok (equal '("b-test")
                 (map 'list (lambda (test) (gethash "name" test)) (gethash "tests" report)))
          "tests come from every reference, not only the ones shown")
      (ok (equal "found" (gethash "symbol_status" report)))))
  (testing "status spellings and an untruncated report"
    (ok (equal "not_found"
               (gethash "symbol_status" (build-references-report :symbol "x" :status :not-found))))
    (ok (equal "package_not_found"
               (gethash "symbol_status"
                        (build-references-report :symbol "x" :status :package-not-found))))
    (ok (eq yason:false (gethash "truncated" (build-references-report :symbol "x"))))))

(defun %forms-at-table (entries)
  "Return a FORMS-AT function answering from ENTRIES, ((abs-path line . forms) ...),
and recording each call it gets in the list it returns second."
  (let ((calls '()))
    (values (lambda (abs-path lines)
              (push (list abs-path lines) calls)
              (let ((table (make-hash-table)))
                (dolist (entry entries table)
                  (destructuring-bind (path line . forms) entry
                    (when (and (equal path abs-path) (member line lines))
                      (setf (gethash line table) forms))))))
            (lambda () calls))))

(deftest place-references-in-source-names-the-form-an-xref-line-starts
  (let* ((refs (merge-references
                (list (%xref "/abs/a.lisp" 1 :caller "placed" :caller-symbol "P::PLACED")
                      (%xref "/abs/t.lisp" 7 :caller "(lambda)" :line 55)
                      (%xref "/abs/t.lisp" 8 :caller "(lambda)" :line 63)
                      (%xref "/abs/t.lisp" 9 :caller "(lambda)" :line 70)
                      (%xref "/abs/t.lisp" 10 :caller "(lambda)" :line 80))
                (list (%resolved "/abs/a.lisp" 1 :form-name "placed"))))
         (report (build-references-report :symbol "p:target" :status :found :limit nil
                                          :refs refs)))
    (multiple-value-bind (forms-at calls)
        (%forms-at-table
         '(("/abs/t.lisp" 55 (:form-type "deftest" :form-name "via-macro"
                              :test-name "via-macro" :test-framework "rove"))
           ("/abs/t.lisp" 63 (:form-type "defun" :form-name "helper"))
           ("/abs/t.lisp" 70 (:form-type "defun" :form-name "one")
                             (:form-type "defun" :form-name "two"))))
      (place-references-in-source report forms-at :limit 3)
      (let ((all (coerce (gethash "refs" report) 'list)))
        (testing "each reference carries its file's absolute path"
          (ok (every (lambda (ref) (stringp (gethash "abs_path" ref))) all)))
        (testing "the source is read once per file, for the unplaced lines only"
          (ok (equal '(("/abs/t.lisp" (55 63 70 80)))
                     (mapcar (lambda (call) (list (first call) (sort (copy-list (second call)) #'<)))
                             (funcall calls)))))
        (testing "a macro-expansion reference gains the form and the test it sits in"
          (let ((ref (find 55 all :key (lambda (ref) (gethash "line" ref)))))
            (ok (equal "deftest" (gethash "form_type" ref)))
            (ok (equal "via-macro" (gethash "form_name" ref)))
            (ok (equal "via-macro" (gethash "name" (gethash "test" ref))))
            (ok (search "macro expansion" (gethash "note" ref))
                "the note still says the call is not visible in source")))
        (testing "a plain form is named without becoming a test"
          (let ((ref (find 63 all :key (lambda (ref) (gethash "line" ref)))))
            (ok (equal "helper" (gethash "form_name" ref)))
            (ok (null (gethash "test" ref))))))
      (testing "LIMIT cuts the list after the tests were counted over every reference"
        (ok (= 3 (length (gethash "refs" report))))
        (ok (= 5 (gethash "count" report)))
        (ok (= 3 (gethash "limit" report)))
        (ok (eq t (gethash "truncated" report)))
        (ok (equal '("via-macro")
                   (map 'list (lambda (test) (gethash "name" test)) (gethash "tests" report))))))))

(deftest place-references-in-source-leaves-ambiguous-and-unknown-lines-alone
  (let ((report (build-references-report
                 :symbol "p:target" :status :found :limit nil
                 :refs (merge-references
                        (list (%xref "/abs/t.lisp" 9 :caller "(lambda)" :line 70)
                              (%xref "/abs/t.lisp" 10 :caller "(lambda)" :line 80))
                        '()))))
    (place-references-in-source
     report
     (%forms-at-table '(("/abs/t.lisp" 70 (:form-type "defun" :form-name "one")
                                          (:form-type "defun" :form-name "two")))))
    (testing "two forms on the line, or none, and nothing is guessed"
      (ok (every (lambda (ref) (null (gethash "form_type" ref)))
                 (coerce (gethash "refs" report) 'list))))
    (testing "without LIMIT every reference is kept"
      (ok (= 2 (length (gethash "refs" report))))
      (ok (eq 'yason:false (gethash "truncated" report))))))

(deftest place-references-in-source-never-places-a-stale-reference
  (let ((report (build-references-report
                 :symbol "p:target" :status :found :limit nil
                 :refs (merge-references
                        (list (%xref "/abs/t.lisp" 7 :caller "(lambda)" :line 55 :stale t))
                        '()))))
    (multiple-value-bind (forms-at calls)
        (%forms-at-table '(("/abs/t.lisp" 55 (:form-type "deftest" :form-name "unrelated"
                                              :test-name "unrelated" :test-framework "rove"))))
      (place-references-in-source report forms-at)
      (let ((ref (aref (gethash "refs" report) 0)))
        (testing "the form now on that line is not taken for the one xref saw"
          (ok (null (gethash "form_type" ref)))
          (ok (null (gethash "test" ref)))
          (ok (zerop (length (gethash "tests" report)))))
        (testing "the source is not even read for it, and the reload note stays"
          (ok (null (funcall calls)))
          (ok (search "reload" (gethash "note" ref))))))))

(deftest place-references-in-source-keeps-tests-that-limit-cuts-from-refs
  (let ((report (build-references-report
                 :symbol "p:target" :status :found :limit nil
                 :refs (merge-references
                        (list (%xref "/abs/a.lisp" 1 :caller "placed" :caller-symbol "P::PLACED")
                              (%xref "/abs/t.lisp" 7 :caller "(lambda)" :line 55))
                        (list (%resolved "/abs/a.lisp" 1 :form-name "placed"))))))
    (place-references-in-source
     report
     (%forms-at-table '(("/abs/t.lisp" 55 (:form-type "deftest" :form-name "via-macro"
                                           :test-name "via-macro" :test-framework "rove"))))
     :limit 1)
    (testing "the macro-reached test is cut from refs"
      (ok (= 1 (length (gethash "refs" report))))
      (ok (equal "placed" (gethash "form_name" (aref (gethash "refs" report) 0)))))
    (testing "but tests still names it"
      (ok (equal '("via-macro")
                 (map 'list (lambda (test) (gethash "name" test)) (gethash "tests" report)))))))
