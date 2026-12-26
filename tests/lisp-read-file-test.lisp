;;;; tests/lisp-read-file-test.lisp

(defpackage #:cl-mcp/tests/lisp-read-file-test
  (:use #:cl)
  (:import-from #:cl-mcp/tests/readtable-fixture
                #:call-with-qualified-readtable #:call-readtable-tool)
  (:import-from #:rove
                #:deftest #:testing #:ok #:ng
                #:skip)
  (:import-from #:cl-mcp/src/lisp-read-file
                #:lisp-read-file)
  (:import-from #:cl-mcp/src/lisp-edit-form-core
                #:file-unparseable-error)
  (:import-from #:cl-mcp/src/fs
                #:fs-write-file
                #:fs-resolve-read-path)
  (:import-from #:asdf
                #:system-source-directory)
  (:import-from #:uiop
                #:ensure-directory-pathname)
  (:import-from #:cl-ppcre
                #:scan))

(in-package #:cl-mcp/tests/lisp-read-file-test)

(setf cl-mcp/src/project-root:*project-root*
      (uiop:ensure-directory-pathname (system-source-directory :cl-mcp)))

(defun with-temp-lisp-file (relative content thunk)
  "Create RELATIVE Lisp file with CONTENT, run THUNK, and clean up."
  (fs-write-file relative content)
  (unwind-protect
       (funcall thunk relative)
    (ignore-errors (delete-file (fs-resolve-read-path relative)))))

(deftest lisp-read-file-collapses-lisp
  (testing "collapses Lisp definitions and reports meta"
    (let* ((result (lisp-read-file "src/core.lisp"))
           (content (gethash "content" result))
           (meta (gethash "meta" result)))
      (ok (string= (gethash "mode" result) "lisp-collapsed"))
      (ok (stringp content))
      (ok (cl-ppcre:scan "\\d+: \\(defun version \\(\\)" content))
      (ok (hash-table-p meta))
      (ok (>= (gethash "total_forms" meta) 3))
      (ok (>= (gethash "expanded_forms" meta) 1))
      (ok (gethash "comment_lines" meta))
      (ok (gethash "blank_lines" meta))
      (ok (gethash "source_lines" meta)))))

(deftest lisp-read-file-expands-name-pattern
  (testing "expands matching form when name-pattern is provided"
    (let* ((result (lisp-read-file "src/core.lisp" :name-pattern "version"))
           (content (gethash "content" result)))
      (ok (stringp content))
      (ok (search "+server-version+" content))
      ;; Symbols from packages synthesized during parsing may become
      ;; homeless after the temporary package is deleted. The display
      ;; suppresses the `#:' prefix via *PRINT-GENSYM* so output is
      ;; consistent regardless of whether the package is preloaded.
      (ok (search ": (defun version" content))
      (ok (not (search "#:version" content)))
      (ok (not (search "(defun version () ...)" content))))))

(deftest collapsed-symbol-spellings-distinguish-case-and-escapes
  (with-temp-lisp-file "tests/tmp/read-symbol-spellings.lisp"
      (format nil "(in-package :read-pkg-312)~%(defun foo () :plain)~%~
                   (defun |Foo| () :mixed)~%(defun |foo| () :lower)~%~
                   (defun |a  b#:C| () :spaced)~%(defun |x\\|Y| () :pipe)~%~
                   (defun (setf |Foo|) (v) v)~%(defthing |Odd Case| 1)~%")
    (lambda (path)
      (let* ((result (lisp-read-file path))
             (text (gethash "content" result)))
        (dolist (name '("foo" "|Foo|" "|foo|" "|a  b#:C|" "|x\\|Y|" "(setf |Foo|)"))
          (ok (search (format nil "(defun ~A " name) text) text))
        (ok (search "(defthing |Odd Case| " text) text))
      (let* ((result (lisp-read-file path :name-pattern "^\\|Foo\\|$"))
             (text (gethash "content" result)))
        (ok (= 1 (gethash "name_matches" (gethash "meta" result))) text)
        (ok (search ":mixed" text))
        (ng (search ":lower" text))))))

(deftest collapsed-symbol-names-distinguish-potential-numbers
  (let ((names '("1+x" "3d" "2d" "4x4" "2x" "1d" "16x9" "+x1" "-x1" "_x1" "1/x"
                 "2^n" "1e" "10k" "5a5" "1-2" "1_000" "|3d|" "|12|" "|1E2|" "|1/2|")))
    (with-temp-lisp-file "tests/tmp/read-potential-numbers.lisp"
        (format nil "~{(defclass ~A () ())~%~}" names)
      (lambda (path)
        (let ((text (gethash "content" (lisp-read-file path))))
          (dolist (name names)
            (ok (search (format nil "(defclass ~A " name) text) name)))
        (let ((report (lisp-read-file path :name-pattern "^3d$")))
          (ok (= 1 (gethash "name_matches" (gethash "meta" report))))
          (ok (search "(defclass 3d () ())" (gethash "content" report))))))))

(deftest collapsed-empty-files-and-initial-byte-order-mark
  (dolist (source (list "" "    " (format nil "; note~%#| only comments |#~%")))
    (with-temp-lisp-file "tests/tmp/read-empty.lisp" source
      (lambda (path)
        (let ((report (lisp-read-file path)))
          (ok (search "No top-level forms" (gethash "content" report)))
          (ok (zerop (gethash "total_forms" (gethash "meta" report))))))))
  (let ((source (format nil "~C(defun first-item () ~S)~%(defun second-item () t)~%"
                        (code-char #xfeff) (string (code-char #xfeff)))))
    (with-temp-lisp-file "tests/tmp/read-bom.lisp" source
      (lambda (path)
        (let* ((report (lisp-read-file path))
               (text (gethash "content" report)))
          (ok (= 2 (gethash "total_forms" (gethash "meta" report))))
          (ok (search "1: (defun first-item" text))
          (ok (search "2: (defun second-item" text))
          (ng (find (code-char #xfeff) text)))
        (ok (string= source (gethash "content" (lisp-read-file path :collapsed nil))))))))

(deftest lisp-read-file-no-hash-colon-prefix-pollution
  (testing "expanded body text has no bogus #: prefixes on normal symbols"
    (with-temp-lisp-file
     "tests/tmp/hash-colon-dogfood.lisp"
     (format nil "~A~%~A~%~A~%~A~%"
             "(defpackage #:dogfood-hash-colon-scratch (:use #:cl))"
             "(in-package #:dogfood-hash-colon-scratch)"
             "(defun demo (x y)"
             "  (loop for i from 0 below x always (< i y)))")
     (lambda (path)
       (let* ((result (lisp-read-file path :name-pattern "demo"))
              (content (gethash "content" result)))
         (ok (stringp content))
         (ok (search "(defun demo" content))
         ;; Body references (loop, for, always, i, x, y) must NOT be
         ;; rendered with a spurious `#:' prefix, even though the
         ;; synthesized dogfood-hash-colon-scratch package has been
         ;; deleted by the unwind-protect in call-with-package-context.
         (ok (not (search "#:for" content)))
         (ok (not (search "#:always" content)))
         (ok (not (search "#:demo" content)))
         (ok (not (search "#:x" content)))
         (ok (not (search "#:i" content))))))))

(deftest lisp-read-file-preserves-genuinely-uninterned-symbols
  (testing "#:foo in source survives as #:foo in expanded output"
    (with-temp-lisp-file
     "tests/tmp/dogfood-hash-colon-preserve.lisp"
     (format nil "~A~%~A~%~A~%~A~%~A~%~A~%"
             ";; A defpackage with #: prefixes uses uninterned symbols"
             "(defpackage #:dogfood-preserve-pkg"
             "  (:use #:cl)"
             "  (:export #:greet))"
             "(in-package #:dogfood-preserve-pkg)"
             "(defun greet (who) (format nil \"Hello, ~A\" who))")
     (lambda (path)
       (let* ((result (lisp-read-file path
                                      :name-pattern "greet"
                                      :content-pattern "dogfood-preserve-pkg"))
              (content (gethash "content" result)))
         (ok (stringp content))
         ;; Genuine #: symbols from source must survive as #: in display.
         (ok (search "#:dogfood-preserve-pkg" content)
             "genuinely uninterned package name should keep #: prefix")
         (ok (search "#:cl" content)
             "#:cl in :use should keep #: prefix")
         (ok (search "#:greet" content)
             "#:greet in :export should keep #: prefix")
         ;; But symbols that became homeless by teardown should NOT have it.
         (ok (not (search "#:who" content))
             "greet parameter 'who' should NOT acquire a spurious #: prefix")
         (ok (search "(defun greet" content)
             "defun name should render without #: prefix"))))))

(deftest lisp-read-file-raw-text-mode
  (testing "raw mode slices text by offset and limit"
    (let* ((result (lisp-read-file "README.md" :collapsed nil :offset 0 :limit 3))
           (meta (gethash "meta" result)))
      (ok (string= (gethash "mode" result) "raw"))
      (ok (hash-table-p meta))
      (ok (eq t (gethash "truncated" meta)))
      (ok (>= (gethash "total_lines" meta) 3))
      (let ((whole (lisp-read-file "README.md" :collapsed nil :limit (gethash "total_lines" meta))))
        (ok (null (gethash "truncated" (gethash "meta" whole) :absent))
            "the Lisp flag is still NIL")))))

(deftest lisp-read-file-content-pattern
  (testing "content-pattern filters non-Lisp text with context"
    (with-temp-lisp-file "tests/tmp/content-pattern-test.txt"
        (format nil "line one~%this has search-target in it~%line three~%")
      (lambda (path)
        (let* ((result (lisp-read-file path :content-pattern "search-target"))
               (content (gethash "content" result)))
          (ok (string= (gethash "mode" result) "text-filtered"))
          (ok (stringp content))
          (ok (search "search-target" content)))))))

(deftest lisp-read-file-includes-preceding-comments
  (testing "include-comments surfaces leading comments in collapsed output"
    (with-temp-lisp-file "tests/tmp/lisp-read-comments.lisp"
        (format nil ";; helper comment~%(defun foo ()~%  :ok)~%")
      (lambda (path)
        (let* ((result (lisp-read-file path :include-comments t))
               (content (gethash "content" result)))
          (ok (search ";; helper comment" content))
          (ok (search "(defun foo" content)))))))

(deftest lisp-read-file-comment-context-all
  (testing "comment-context=all preserves comment positions"
    (with-temp-lisp-file "tests/tmp/lisp-read-comments-all.lisp"
        (format nil "(defun first () :one)~%;; between~%(defun second () :two)~%")
      (lambda (path)
        (let* ((content (gethash "content"
                                 (lisp-read-file path :include-comments t
                                                 :comment-context "all")))
               (first-pos (search "(defun first" content))
               (comment-pos (search ";; between" content))
               (second-pos (search "(defun second" content)))
          (ok first-pos)
          (ok comment-pos)
          (ok second-pos)
          (ok (< first-pos comment-pos))
          (ok (< comment-pos second-pos)))))))

(deftest lisp-read-file-expanded-lines-are-numbered
  (testing "expanded forms include line numbers"
    (with-temp-lisp-file "tests/tmp/lisp-read-line-numbers.lisp"
        (format nil "(defun target ()~%  :ok)~%")
      (lambda (path)
        (let* ((content (gethash "content"
                                 (lisp-read-file path :name-pattern "target")))
               (line (with-input-from-string (s content)
                       (read-line s nil "")))
               (colon (position #\: line)))
          (ok colon)
          (ok (every #'digit-char-p (subseq line 0 colon)))
          (ok (search "(defun target" line)))))))

(deftest lisp-read-file-collapsed-forms-have-line-numbers
  (testing "collapsed (non-expanded) forms include line numbers"
    (with-temp-lisp-file "tests/tmp/lisp-read-collapsed-lineno.lisp"
        (format nil "(in-package :cl-user)~%~%(defun alpha ()~%  :a)~%~%(defvar *beta* 42)~%~%(defclass gamma () ())~%")
      (lambda (path)
        (let* ((content (gethash "content"
                                 (lisp-read-file path :collapsed t)))
               (lines (with-input-from-string (s content)
                        (loop for line = (read-line s nil nil)
                              while line collect line))))
          ;; in-package is always expanded (with line numbers via %add-line-numbers)
          (ok (find-if (lambda (l) (search "(in-package" l)) lines)
              "in-package present")
          ;; All def-forms should have line numbers in collapsed mode
          (ok (find-if (lambda (l)
                         (and (search "(defun alpha" l)
                              (scan "^\\s*\\d+:" l)))
                       lines)
              "defun alpha should have line number")
          (ok (find-if (lambda (l)
                         (and (search "(defvar" l)
                              (scan "^\\s*\\d+:" l)))
                       lines)
              "defvar should have line number")
          (ok (find-if (lambda (l)
                         (and (search "(defclass" l)
                              (scan "^\\s*\\d+:" l)))
                       lines)
              "defclass should have line number"))))))

(defun %collapsed-lines (relative source)
  "Write SOURCE to RELATIVE, read it back collapsed, and return the display lines.
A collapsed definition is meant to be exactly one line, so the length of the
returned list is the assertion the signature-layout tests below are built on."
  (with-temp-lisp-file
   relative source
   (lambda (path)
     (with-input-from-string (in (gethash "content" (lisp-read-file path :collapsed t)))
       (loop for line = (read-line in nil nil)
             while line collect line)))))

(deftest lisp-read-file-collapsed-let-initializer-stays-on-one-line
  (testing "a LET initial value does not break the collapsed signature"
    ;; The dispatch table %COLLAPSE-DEF-FORM prints under is derived from
    ;; (COPY-PPRINT-DISPATCH NIL), which retains SBCL's standard layouts for
    ;; IF, LET, LET* and LOOP.  Those emit *mandatory* newlines that no
    ;; *PRINT-RIGHT-MARGIN* can suppress, and %FORMAT-LISP-FORM numbers only
    ;; the first line, so a spill leaves unnumbered continuation lines behind.
    (let* ((lines (%collapsed-lines
                   "tests/tmp/sig-let-initializer.lisp"
                   (format nil "~A~%~A~%"
                           "(defparameter *sig-let-demo*"
                           "  (let ((env \"root\")) (if env env \"fallback\")))")))
           (line (or (first lines) "")))
      (ok (= 1 (length lines))
          "the collapsed signature must occupy exactly one line")
      (ok (search "(defparameter *sig-let-demo*" line)
          "the signature names the variable")
      (ok (search "(if env" line)
          "the whole initial value stays on that line"))))

(deftest lisp-read-file-collapsed-if-default-stays-on-one-line
  (testing "an IF default in a lambda list does not break the collapsed signature"
    (let* ((lines (%collapsed-lines
                   "tests/tmp/sig-if-default.lisp"
                   (format nil "~A~%~A~%"
                           "(defun sig-if-demo (&optional (x (if alpha beta gamma)))"
                           "  x)")))
           (line (or (first lines) "")))
      (ok (= 1 (length lines))
          "the collapsed signature must occupy exactly one line")
      (ok (search "(if alpha beta gamma)" line)
          "the default form stays on that line"))))

(deftest lisp-read-file-collapsed-loop-default-stays-on-one-line
  (testing "a LOOP default in a lambda list does not break the collapsed signature"
    (let* ((lines (%collapsed-lines
                   "tests/tmp/sig-loop-default.lisp"
                   (format nil "~A~%~A~%"
                           "(defun sig-loop-demo (&key (x (loop for i below 3 collect i)))"
                           "  x)")))
           (line (or (first lines) "")))
      (ok (= 1 (length lines))
          "the collapsed signature must occupy exactly one line")
      (ok (search "(loop for i below 3 collect i)" line)
          "the loop stays on that line"))))

(deftest lisp-read-file-collapsed-keeps-quote-abbreviations
  (testing "a collapsed signature still abbreviates QUOTE and FUNCTION"
    ;; The one-line layout is obtained by routing every cons through
    ;; PPRINT-FILL.  On its own that entry also swallows the standard QUOTE
    ;; printer, regressing 'X to (quote x) and #'F to (function f), so the
    ;; standard handler is re-registered at a higher priority.  This is the
    ;; test that fails if that re-registration is ever dropped.
    (let* ((lines (%collapsed-lines
                   "tests/tmp/sig-quote-abbrev.lisp"
                   (format nil "~A~%~A~%"
                           "(defun sig-quote-demo (&optional (x '(1 2)) (y #'sig-quote-helper))"
                           "  (list x y))")))
           (line (or (first lines) "")))
      (ok (= 1 (length lines))
          "the collapsed signature must occupy exactly one line")
      (ok (search "'(1 2)" line)
          "QUOTE must still print as an apostrophe")
      (ok (not (search "(quote " line))
          "QUOTE must not fall back to its list form")
      (ok (search "#'sig-quote-helper" line)
          "FUNCTION must still print as #'")
      (ok (not (search "(function " line))
          "FUNCTION must not fall back to its list form"))))

(deftest lisp-read-file-collapsed-survives-standard-reader-backquote
  (testing "a CL:READ backquote does not exhaust the control stack"
    ;; Files read through the READTABLE argument go through CL:READ rather than
    ;; Eclector, so their backquotes arrive as SB-INT:QUASIQUOTE conses wrapping
    ;; SB-IMPL::COMMA structures -- not the ECLECTOR.READER:QUASIQUOTE heads the
    ;; table overrides by name.  The blanket PPRINT-FILL cons entry that gives a
    ;; signature its single line then descends into those structures and recurses
    ;; until the control stack is exhausted, which SBCL reports as a fatal error
    ;; rather than a catchable condition -- it takes the process down, so no
    ;; HANDLER-CASE here could soften it.  SBCL's initial table maps QUOTE,
    ;; FUNCTION and SB-INT:QUASIQUOTE to one PPRINT-QUOTE entry, so the priority-2
    ;; re-registration must name all three.  This test dies with the process if
    ;; SB-INT:QUASIQUOTE is ever dropped from that list.
    (let ((rendered
           (let ((*print-pprint-dispatch*
                  cl-mcp/src/lisp-read-file::*signature-pprint-dispatch*)
                 (*print-right-margin* 200)
                 (*print-case* :downcase))
             (write-to-string (read-from-string "`(a ,b ,@c)") :pretty t))))
      (ok (search "`(a" rendered)
          "a standard-reader backquote must still render as a backquote")
      (ok (search ",b" rendered)
          "an unquote must still render as a comma")
      (ok (not (search "quasiquote" rendered))
          "the SB-INT:QUASIQUOTE head must not leak into the signature"))))

(deftest lisp-read-file-collapsed-keeps-backquote-rendering
  (testing "a collapsed signature still renders Eclector backquote conses"
    ;; The backquote rendering lives in *SOURCE-PPRINT-DISPATCH* at priority 0,
    ;; where a blanket CONS entry would outrank it.  The signature table has to
    ;; re-register those three heads above the blanket entry, or an initial
    ;; value written with a backquote would show the raw Eclector symbols.
    (let* ((lines (%collapsed-lines
                   "tests/tmp/sig-backquote.lisp"
                   (format nil "~A~%~A~%"
                           "(defparameter *sig-bq-demo*"
                           "  `(let ((,a ,b)) ,@forms))")))
           (line (or (first lines) "")))
      (ok (= 1 (length lines))
          "the collapsed signature must occupy exactly one line")
      (ok (search "`(let ((,a ,b)) ,@forms)" line)
          "backquote, comma and comma-at must all survive")
      (ok (not (search "eclector.reader" line))
          "no eclector.reader symbol may leak into the signature"))))

(deftest lisp-read-file-collapsed-view-numbers-every-line
  (testing "no line of a collapsed view is left without a line number"
    ;; The property the per-form tests above imply, asserted once directly:
    ;; %FORMAT-LISP-FORM prefixes only the first line of a collapsed signature,
    ;; so an unnumbered line in the output means some signature spilled.
    ;;
    ;; The fixture deliberately holds no multi-line string literal.  A newline
    ;; inside a literal is content, not layout: no pretty-printer setting can
    ;; remove it and stripping it would corrupt the source, so a def form whose
    ;; third subform is such a string still spans several lines by design.
    (let ((lines (%collapsed-lines
                  "tests/tmp/sig-every-line-numbered.lisp"
                  (format nil "~{~A~%~}"
                          '("(in-package :cl-user)"
                            ""
                            "(defparameter *sig-numbered-a* (let ((q 1)) q))"
                            ""
                            "(defun sig-numbered-b (&optional (x (if alpha beta gamma)))"
                            "  x)"
                            ""
                            "(defvar *sig-numbered-c* (loop for i below 3 collect i))")))))
      (ok (>= (length lines) 4)
          "every top-level form contributes a line")
      (ok (every (lambda (line) (scan "^ *\\d+: " line)) lines)
          "an unnumbered line means a signature spilled onto a continuation line"))))

(defun %collapsed-line (name source)
  "Return the one collapsed line lisp-read-file shows for SOURCE, written to
tests/tmp/NAME.lisp."
  (or (first (%collapsed-lines (format nil "tests/tmp/~A.lisp" name) source)) ""))

(deftest lisp-read-file-collapsed-docstring-is-taken-by-position
  (testing "a variable whose value is a string shows its docstring, not its value"
    (let ((line (%collapsed-line "sig-doc-value"
                                 (format nil "~A~%~A~%"
                                         "(defparameter *sig-doc-value* \"the value\""
                                         "  \"The real docstring.\")"))))
      (ok (search ";; The real docstring." line))
      (ok (not (search ";; the value" line)))
      (ok (search "\"the value\"" line) "the value is still shown as the value")))
  (testing "a variable whose value is a string and has no docstring shows none"
    (let ((line (%collapsed-line "sig-doc-value-only"
                                 (format nil "(defvar *sig-doc-value-only* \"just a value\")~%"))))
      (ok (not (search ";;" line)))))
  (testing "a defstruct's docstring is shown once, as its docstring"
    (let ((line (%collapsed-line "sig-doc-struct"
                                 (format nil "~A~%~A~%"
                                         "(defstruct (sig-doc-route (:constructor %make))"
                                         "  \"One route.\" (verb :get) (path \"/\"))"))))
      (ok (search ";; One route." line))
      (ok (eql (search "One route" line) (search "One route" line :from-end t))
          "and only once")
      (ok (search "(verb :get)" line) "its first slot takes the argument position")))
  (testing "a function's docstring comes after its lambda list, never as its only form"
    (ok (search ";; Doc." (%collapsed-line "sig-doc-defun"
                                           (format nil "(defun sig-doc-f (x) \"Doc.\" x)~%"))))
    (ok (search ";; Doc." (%collapsed-line
                           "sig-doc-declare"
                           (format nil "(defun sig-doc-g (x) (declare (ignore x)) \"Doc.\" 1)~%")))
        "a docstring may follow the declarations")
    (ok (not (search ";;" (%collapsed-line "sig-doc-returns-string"
                                           (format nil "(defun sig-doc-h () \"a result\")~%"))))
        "a lone string is the function's value (CLHS 3.4.11), not its documentation")
    (ok (search ";; Doc." (%collapsed-line
                           "sig-doc-method"
                           (format nil "(defmethod sig-doc-m :around ((x t)) \"Doc.\" x)~%")))
        "a method's docstring comes after its qualifiers and lambda list")))

(defparameter *wrapped-and-untyped-source*
  (format nil "(in-package :cl-user)~%~%~
               (eval-when (:compile-toplevel :load-toplevel :execute)~%~
               ~2@T(defclass curve-point () ())~%~
               ~2@T(defun curve-helper (x) x))~%~%~
               (test my-five-am-test~%~2@T(is (= 1 1)))~%~%~
               (defcfun (\"strlen\" c-strlen) :int (s :string))~%")
  "A definition inside an eval-when, a FiveAM test and a CFFI definition: the
shapes issue #322 found invisible to name-based reading.")

(deftest lisp-read-file-sees-active-conditional-wrapper
  (with-temp-lisp-file "tests/tmp/read-conditional-wrapper.lisp"
      (format nil "#+(or) (progn (defun visible-doc () 0))~%~
                   #+(and)~%(progn~%  (defun visible-doc () 1))~%")
    (lambda (path)
      (let ((result (lisp-read-file path :name-pattern "^visible-doc$")))
        (ok (eql 1 (gethash "name_matches" (gethash "meta" result))))
        (ok (search "4: (defun visible-doc () 1)" (gethash "content" result)))))))

(deftest lisp-read-file-sees-wrapped-untyped-and-ffi-definitions
  (with-temp-lisp-file "tests/tmp/read-file-wrapped.lisp" *wrapped-and-untyped-source*
    (lambda (path)
      (testing "the collapsed view lists the definitions inside a wrapper, and names a test"
        (let ((content (gethash "content" (lisp-read-file path))))
          (ok (search "(eval-when ...)" content))
          (ok (search "4:   (defclass curve-point () ...)" content) content)
          (ok (search "5:   (defun curve-helper (x) ...)" content))
          (ok (search "(test my-five-am-test ...)" content))))
      (testing "name_pattern finds a wrapped definition, a test and an FFI Lisp name"
        (ok (search (format nil "~% 5: (defun curve-helper (x) x)~%")
                    (gethash "content" (lisp-read-file path :name-pattern "^curve-helper$")))
            "an expanded child is its own text, as old_text needs it, not indented further")
        (dolist (case '(("^curve-helper$" "(defun curve-helper (x) x)")
                        ("^my-five-am-test$" "(is (= 1 1))")
                        ("^c-strlen$" "(defcfun (\"strlen\" c-strlen) :int (s :string))")))
          (destructuring-bind (pattern expanded) case
            (let ((result (lisp-read-file path :name-pattern pattern)))
              (ok (search expanded (gethash "content" result)) pattern)
              (ok (eql 1 (gethash "name_matches" (gethash "meta" result))))))))
      (testing "a name_pattern that matches nothing says so"
        (let ((content (gethash "content" (lisp-read-file path :name-pattern "^nothing$"))))
          (ok (eql 0 (search "NOTE: no definition's name matches name_pattern" content))))))))

(deftest lisp-read-file-collapsed-view-keeps-feature-expressions
  ;; The collapsed view printed the form as read, which carries no #+/#-, on
  ;; the line of its #: a conditional definition read as unconditional, and its
  ;; false-branch twin, skipped by the reader, was not listed at all.
  (let ((lines (%collapsed-lines
                "tests/tmp/sig-features.lisp"
                (format nil "~{~A~%~}"
                        '("#+sbcl"
                          "(defun sig-epsilon () double-float-epsilon)"
                          ""
                          "#-sbcl"
                          "(defun sig-epsilon () 1d-15)"
                          ""
                          "#+(or sbcl ccl) #+x86-64 (defun sig-impl () :fast)"
                          ""
                          "(defun sig-plain () nil)")))))
    (ok (some (lambda (line) (scan "^ *1: #\\+sbcl \\(defun sig-epsilon " line)) lines)
        (format nil "the true branch shows its feature expression: ~S" lines))
    (ok (some (lambda (line)
                (and (scan "^ *4: #-sbcl \\(defun sig-epsilon " line)
                     (search "not read" line)))
              lines)
        "the false branch is listed, said to be not read")
    (ok (some (lambda (line)
                (and (scan "^ *4: " line)
                     (search "whose *features* have :sbcl" line)))
              lines)
        "and says which of the server's features made it false (#321)")
    (ok (some (lambda (line)
                (scan "^ *7: #\\+\\(or sbcl ccl\\) #\\+x86-64 \\(defun sig-impl " line))
              lines)
        "stacked expressions are all shown")
    (ok (some (lambda (line) (scan "^ *9: \\(defun sig-plain " line)) lines)
        "a form without one is shown as before")))

(deftest lisp-read-file-collapsed-view-gives-a-prefix-only-to-its-own-form
  ;; A node can start at a # whose form is not the node's: the skipped twin's,
  ;; when an outer #+ held and an inner #- did not, or when the CL reader read
  ;; the file and returned nothing for the twin.  Its expression was then
  ;; printed in front of the next, unconditional, definition.
  (testing "an inner expression that does not hold"
    (let ((lines (%collapsed-lines
                  "tests/tmp/sig-nested-features.lisp"
                  (format nil "~{~A~%~}"
                          '("#+sbcl #+cl-mcp-no-such-feature (defun sig-nested-a () 1)"
                            "(defun sig-nested-b () 2)")))))
      (ok (notany (lambda (line)
                    (search "#+sbcl #+cl-mcp-no-such-feature (defun sig-nested-b" line))
                  lines)
          (format nil "the next definition carries no prefix: ~S" lines))
      (ok (some (lambda (line)
                  (and (scan "^ *1: #\\+sbcl #\\+cl-mcp-no-such-feature \\(defun sig-nested-a " line)
                       (search "not read" line)))
                lines)
          (format nil "and the skipped form is listed as not read: ~S" lines))))
  (testing "a file read by the CL reader"
    (let ((lines (%collapsed-lines
                  "tests/tmp/sig-in-readtable.lisp"
                  (format nil "~{~A~%~}"
                          '("(in-package :cl-user)"
                            "(named-readtables:in-readtable :standard)"
                            "#-sbcl"
                            "(defun sig-rt-twin () 1)"
                            "(defun sig-rt-plain () 2)")))))
      (ok (notany (lambda (line) (search "#-sbcl (defun sig-rt-plain" line)) lines)
          (format nil "the next definition carries no prefix: ~S" lines))
      (ok (some (lambda (line)
                  (and (scan "^ *3: #-sbcl \\(defun sig-rt-twin " line)
                       (search "not read" line)))
                lines)
          (format nil "and the skipped twin is listed as not read, as without a readtable: ~S"
                  lines)))))

(deftest lisp-read-file-collapsed-view-keeps-the-prefix-after-a-skipped-twin
  ;; The false half of a twin pair first: the node starts at its #, and the
  ;; held form's own expression was dropped, so the pair read as one
  ;; unconditional definition.
  (testing "a file read by the CL reader"
    (let ((lines (%collapsed-lines
                  "tests/tmp/sig-twin-first.lisp"
                  (format nil "~{~A~%~}"
                          '("(in-package :cl-user)"
                            "(named-readtables:in-readtable :standard)"
                            "#-sbcl (defun sig-twin-a () 1)"
                            "#+sbcl (defun sig-twin-a () 2)")))))
      (ok (some (lambda (line) (search "#+sbcl (defun sig-twin-a" line)) lines)
          (format nil "the held form keeps its prefix: ~S" lines))))
  (testing "an inner expression that does not hold, then a prefixed form"
    (let ((lines (%collapsed-lines
                  "tests/tmp/sig-nested-then-prefixed.lisp"
                  (format nil "~{~A~%~}"
                          '("#+sbcl #+cl-mcp-no-such-feature (defun sig-nest-a () 1)"
                            "#+sbcl (defun sig-nest-c () 3)")))))
      (ok (some (lambda (line) (search "#+sbcl (defun sig-nest-c" line)) lines)
          (format nil "the held form keeps its prefix: ~S" lines)))))

(deftest lisp-read-file-collapsed-view-bounds-a-variables-value
  ;; A variable's initial value was printed whole, however long, while the
  ;; docstring beside it was cut to 80 characters.
  (let ((line (%collapsed-line "sig-long-value"
                               (format nil "(defvar *sig-long* \"~A\" \"Doc.\")~%"
                                       (make-string 400 :initial-element #\a)))))
    (ok (< (length line) 200) (format nil "the line is bounded: ~D" (length line)))
    (ok (search "(defvar *sig-long* \"aaa" line) "it still starts with the value")
    (ok (search ";; Doc." line) "and keeps the docstring")))

(deftest lisp-read-file-collapsed-view-names-every-definition
  ;; Issue #261: only nine CL definers were named; every other definition was
  ;; printed as (head ...), although name_pattern matches it by that name.
  (let ((lines (%collapsed-lines
                "tests/tmp/sig-named-definers.lisp"
                (format nil "~{~A~%~}"
                        '("(defpackage #:sig-named-pkg (:use #:cl))"
                          "(define-condition unexpected-contact (error) ())"
                          "(deftype contact-type () '(member :a :b))"
                          "(deftest require-access-token (ok (let ((x 1)) x)))"
                          "(define-repository-function create-total-topup-limit ((m money)) m)"
                          "(define-controller (show :require-token t) (render))"
                          "(defsystem \"sig-named-system\" :depends-on (\"a\"))"
                          "(progn (setup))")))))
    (flet ((shown (expected)
             (ok (some (lambda (line) (search expected line)) lines)
                 (format nil "~S is shown" expected))))
      ;; A symbol name is shown as name_pattern matches it and as the nine
      ;; definers show theirs: lower-cased, without a package or #:.
      (shown "(defpackage sig-named-pkg ...)")
      (shown "(define-condition unexpected-contact ...)")
      (shown "(deftype contact-type ...)")
      (shown "(deftest require-access-token ...)")
      (shown "(define-repository-function create-total-topup-limit ...)")
      (shown "(define-controller (show :require-token t) ...)")
      (shown "(defsystem \"sig-named-system\" ...)")
      (shown "(progn ...)"))
    (ok (= 8 (length lines)) "every form stays on one line")))

(deftest lisp-read-file-collapsed-view-bounds-a-definitions-name
  ;; A name can be a list of any length, as in (define-controller (show ...)).
  (let ((line (%collapsed-line "sig-long-name"
                               (format nil "(define-thing (thing ~{~A~^ ~}) body)~%"
                                       (loop for i below 100 collect (format nil ":k~D" i))))))
    (ok (< (length line) 200) (format nil "the line is bounded: ~D" (length line)))
    (ok (search "(define-thing (thing :k0 :k1" line) "it still starts with the name")))

(deftest lisp-read-file-name-pattern-finds-what-the-collapsed-view-names
  (with-temp-lisp-file "tests/tmp/sig-named-expand.lisp"
      (format nil "(deftest alpha-test (ok 1))~%~%(deftest beta-test (ok 2))~%")
    (lambda (path)
      (let ((content (gethash "content" (lisp-read-file path :name-pattern "^beta-test$"))))
        (ok (search "(deftest alpha-test ...)" content) "the other test is named")
        (ok (search "(ok 2)" content) "the matched test is expanded")))))

(deftest lisp-read-file-name-pattern-matches-a-list-name-as-shown
  ;; The temporary package leaves the name's symbols uninterned after reading.
  ;; Match the displayed name (show ...) even when the printer adds #:.
  (with-temp-lisp-file "tests/tmp/sig-list-name.lisp"
      (format nil "~{~A~%~}"
              '("(defpackage #:sig-list-name-absent-pkg (:use #:cl))"
                "(in-package #:sig-list-name-absent-pkg)"
                "(define-controller (show :require-token t) (render))"
                "(define-controller (index :require-token nil) (render))"))
    (lambda (path)
      (let ((collapsed (gethash "content" (lisp-read-file path))))
        (ok (search "(define-controller (show :require-token t) ...)" collapsed)
            "the list name is shown without #:"))
      (let* ((result (lisp-read-file path :name-pattern "^\\(show :require-token t\\)$"))
             (content (gethash "content" result)))
        (ok (search "(define-controller (show :require-token t) (render))" content)
            "the name as shown is the name name_pattern matches")
        (ok (search "(define-controller (index :require-token nil) ...)" content)
            "and the other form stays collapsed")))))

(deftest lisp-read-file-collapsed-view-keeps-a-name-on-one-line
  (let ((lines (%collapsed-lines "tests/tmp/sig-newline-name.lisp"
                                 (format nil "(defsystem \"line1~%line2\" :depends-on ())~%~%~
                                              (defun after () 1)~%"))))
    (ok (= 2 (length lines)) (format nil "two forms, two lines: ~S" lines))
    (ok (search "(defsystem \"line1 line2\" ...)" (first lines))
        "the newline is shown as a space")))

(deftest lisp-read-file-collapsed-view-cuts-a-name-between-tokens
  ;; A cut through :k16 could look like a complete :k1. Check the cut against
  ;; the full name to confirm it ends at a token boundary.
  (let* ((full (format nil "(thing ~{~A~^ ~})"
                       (loop for i below 100 collect (format nil ":k~D" i))))
         (line (%collapsed-line "sig-cut-name" (format nil "(define-thing ~A body)~%" full)))
         (start (search "(define-thing " line))
         (end (search " ...)" line :from-end t))
         (shown (and start end (subseq line (+ start (length "(define-thing ")) end))))
    (ok (and shown
             (< (length shown) (length full))
             (string= shown full :end2 (length shown))
             (char= #\Space (char full (length shown))))
        (format nil "the name is cut where it has a space: ~S" shown))))

(deftest lisp-read-file-collapsed-view-survives-a-dotted-definition
  ;; (SECOND FORM) signalled on (deftest . foo), and on (defun . foo) in
  ;; %COLLAPSE-DEF-FORM, and took the whole view down.
  (let ((lines (%collapsed-lines "tests/tmp/sig-dotted.lisp"
                                 (format nil "(deftest . foo)~%~%(defun . foo)~%~%~
                                              (defun after () 1)~%"))))
    (ok (= 3 (length lines)) (format nil "every form is listed: ~S" lines))
    (ok (search "(defun after ()" (third lines)) "and the one after them is named")))

(deftest lisp-read-file-name-pattern-ignores-the-case-of-a-name
  ;; name_pattern is matched against the lower-cased name, a string name's
  ;; contents included, and the collapsed view shows that same text.
  (with-temp-lisp-file "tests/tmp/sig-name-case.lisp"
      (format nil "(defsystem \"MyLib\" :depends-on ())~%~%(defsystem \"Other\" :depends-on ())~%")
    (lambda (path)
      (ok (search "(defsystem \"mylib\" ...)" (gethash "content" (lisp-read-file path)))
          "the name is shown lower-cased")
      (let ((content (gethash "content" (lisp-read-file path :name-pattern "^\"mylib\"$"))))
        (ok (search "(defsystem \"MyLib\" :depends-on ())" content)
            "and matched as shown")
        (ok (search "(defsystem \"other\" ...)" content) "the other stays collapsed")))))

(deftest lisp-read-file-collapsed-view-keeps-a-symbol-name-on-one-line
  ;; A symbol's name was shown raw, so one with a newline split the entry.
  (let ((lines (%collapsed-lines "tests/tmp/sig-newline-symbol.lisp"
                                 (format nil "(define-thing |sym~%with newline| 1)~%~%~
                                              (defun after () 1)~%"))))
    (ok (= 2 (length lines)) (format nil "two forms, two lines: ~S" lines))
    (ok (search "(define-thing sym with newline ...)" (first lines))
        "the newline is shown as a space")))

(deftest collapsed-multiline-list-name-cannot-impersonate-its-sibling
  (let ((lines (%collapsed-lines "tests/tmp/read-multiline-setf.lisp"
                                 (format nil "(defun (setf |X~%Y|) (v) :newline)~%~
                                              (defun (setf |X Y|) (v) :space)~%"))))
    (ok (= 2 (length lines)))
    (ok (search "#<multiline name \"(setf |X\\nY|)\">" (first lines)) (first lines))
    (ng (search "(setf |X Y|)" (first lines)))
    (ok (search "(setf |X Y|)" (second lines)))))

(deftest multiline-list-names-keep-existing-search-patterns
  (with-temp-lisp-file "tests/tmp/read-multiline-list-pattern.lisp"
      (format nil "(defcontroller (show :doc \"first line~%second line\" :token t) (x) 1003)~%")
    (lambda (path)
      (dolist (pattern '("^\\(show" "^\\(show :doc \"first line second line\" :token t\\)$"
                         "^#<multiline name"))
        (let ((report (lisp-read-file path :name-pattern pattern)))
          (ok (= 1 (gethash "name_matches" (gethash "meta" report))) pattern)
          (ok (search "1003" (gethash "content" report)) pattern))))))

(defun %try-load (system)
  "Attempt to load SYSTEM via Quicklisp or ASDF. Returns T on success, NIL on failure."
  (handler-case
      (cond
        ((find-package :ql)
         (funcall (find-symbol "QUICKLOAD" :ql) system :silent t)
         t)
        ((asdf:find-system system nil)
         (asdf:load-system system)
         t)
        (t nil))
    (error () nil)))

(deftest lisp-read-file-with-custom-readtable
  (testing "readtable parameter enables reading files with custom reader macros"
    (handler-case
        (progn
          (unless (%try-load :cl-interpol) (error "not available"))
          (with-temp-lisp-file "tests/tmp/lisp-read-interpol.lisp"
              (format nil "(in-package :cl-user)~%~%(defun greet (name)~%  #?\"Hello, ${name}!\")~%")
            (lambda (path)
              ;; Without readtable parameter, this would fail
              (let* ((result (lisp-read-file path :readtable :interpol-syntax))
                     (content (gethash "content" result)))
                (ok (stringp content))
                (ok (search "(defun greet" content))))))
      (error ()
        (skip "cl-interpol not available")))))

(deftest lisp-read-file-ignores-blank-readtable
  (testing "blank readtable arguments are treated as omitted"
    (with-temp-lisp-file "tests/tmp/lisp-read-blank-readtable.lisp"
        (format nil "(defun greet ()~%  :hello)~%")
      (lambda (path)
        (let ((args (make-hash-table :test #'equal)))
          (setf (gethash "path" args) path
                (gethash "readtable" args) "")
          (let* ((response (cl-mcp/src/lisp-read-file::lisp-read-file-handler
                            (cl-mcp/src/state:make-state) 1 args))
                 (result (gethash "result" response))
                 (content (and result (gethash "content" result)))
                 (text (and (vectorp content)
                            (> (length content) 0)
                            (gethash "text" (aref content 0)))))
            (ok (stringp text))
            (ok (search "(defun greet" text))))))))

(deftest lisp-read-file-auto-detects-in-readtable
  (testing "in-readtable form triggers automatic readtable switching"
    (handler-case
        (progn
          (unless (%try-load :cl-interpol) (error "not available"))
          (with-temp-lisp-file "tests/tmp/lisp-read-in-readtable.lisp"
              (format nil "(in-package :cl-user)~%(named-readtables:in-readtable :interpol-syntax)~%~%(defun greet (name)~%  #?\"Hello, ${name}!\")~%")
            (lambda (path)
              ;; Without explicit readtable parameter, in-readtable should be auto-detected
              (let* ((result (lisp-read-file path))
                     (content (gethash "content" result)))
                (ok (stringp content))
                (ok (search "(defun greet" content))))))
      (error ()
        (skip "cl-interpol not available")))))

(deftest lisp-read-file-read-eval-disabled-in-package-context-scan
  (testing "a file holding #. is read, the #. shown as written and never evaluated"
    (let* ((flag-path (merge-pathnames "tests/tmp/lisp-read-read-eval-flag"
                                       (system-source-directory :cl-mcp)))
           (content
             (format nil
                     (concatenate
                      'string
                      "#.(progn "
                      "(with-open-file (s ~S :direction :output "
                      ":if-exists :supersede :if-does-not-exist :create) "
                      "(write-line \"executed\" s)) "
                      "'(in-package #:cl-user))~%"
                      "~%(defvar *three* #.(+ 1 2))~%"
                      "~%(defun target () :ok)~%")
                     (namestring flag-path))))
      (ignore-errors (delete-file flag-path))
      (unwind-protect
           (with-temp-lisp-file "tests/tmp/lisp-read-read-eval.lisp"
               content
             (lambda (path)
               (let ((text (gethash "content" (lisp-read-file path))))
                 (ok (search "(defun target ()" text) "the forms after the #. are read")
                 (ok (search "(defvar *three* #.(+ 1 2)" text) "#. is shown as written")
                 (ok (not (probe-file flag-path)) "and never evaluated"))))
        (ignore-errors (delete-file flag-path))))))

(deftest lisp-read-file-collapsed-shows-method-qualifiers
  (testing "collapsed view includes method qualifiers like :before, :after, :around"
    (with-temp-lisp-file "tests/tmp/lisp-read-qualifiers.lisp"
        (format nil "(defmethod resize ((s shape) factor)~%  (* (size s) factor))~%~%(defmethod resize :before ((s shape) factor)~%  (validate s))~%~%(defmethod resize :after ((s shape) factor)~%  (notify s))~%~%(defmethod resize :around ((s shape) factor)~%  (call-next-method))~%")
      (lambda (path)
        (let* ((result (lisp-read-file path :collapsed t))
               (content (gethash "content" result)))
          ;; Primary method should show without qualifier
          (ok (search "(defmethod resize ((s shape) factor) ...)" content))
          ;; Qualified methods should show their qualifiers
          (ok (search "(defmethod resize :before ((s shape) factor) ...)" content))
          (ok (search "(defmethod resize :after ((s shape) factor) ...)" content))
          (ok (search "(defmethod resize :around ((s shape) factor) ...)" content)))))))

(deftest collapsed-shadowed-definers-keep-signatures
  (with-temp-lisp-file "tests/tmp/lisp-read-shadowed-definers.lisp"
      "(defpackage #:cl-mcp-528-definers
  (:use #:cl) (:shadow #:defun #:defmethod #:defclass #:defstruct))
(in-package #:cl-mcp-528-definers)
(defun target (a b) \"A function.\" (list a b))
(defclass thing (base) ())
(defmethod act :before ((x thing) (y integer)) \"A method.\" (list x y))
(defstruct pair \"A pair.\" left right)"
    (lambda (path)
      (flet ((check ()
               (let ((view (gethash "content" (lisp-read-file path))))
                 (ok (search "(defun target (a b) ... ;; A function.)" view))
                 (ok (search "(defclass thing (base) ...)" view))
                 (ok (search "(defmethod act :before ((x thing) (y integer)) ... ;; A method.)"
                             view))
                 (ok (search "(defstruct pair left ... ;; A pair.)" view)))))
        (check)
        (ok (not (find-package "CL-MCP-528-DEFINERS")))
        (let ((package (make-package "CL-MCP-528-DEFINERS" :use '(:cl))))
          (unwind-protect
               (progn
                 (shadow '("DEFUN" "DEFMETHOD" "DEFCLASS" "DEFSTRUCT") package)
                 (check))
            (delete-package package)))))))

(deftest lisp-read-file-discovers-separate-package-definition-for-local-nicknames
  (testing "collapsed read works when package local nicknames are defined in another source file"
    (let* ((pkg-name "CL-MCP-TMP-LN-READ-USER")
           (target-name "CL-MCP-TMP-LN-READ-TARGET")
           (defs-relative "tests/tmp/lisp-read-local-nicknames-package.lisp")
           (source-relative "tests/tmp/lisp-read-local-nicknames-source.lisp")
           (defs-content
             (format nil
                     "(defpackage #:~A~%  (:use #:cl)~%  (:local-nicknames (#:ad #:~A)))~%"
                     pkg-name target-name))
           (source-content
             (format nil
                     "(in-package #:~A)~%~%~
(defun make-thing ()~%  (ad:make-dual 1.0 0.0))~%~%~
(defun other-thing ()~%  (ad:make-dual 2.0 1.0))~%"
                     pkg-name)))
      (when (find-package pkg-name)
        (delete-package pkg-name))
      (when (find-package target-name)
        (delete-package target-name))
      (fs-write-file defs-relative defs-content)
      (fs-write-file source-relative source-content)
      (unwind-protect
           (let* ((result (lisp-read-file source-relative))
                  (content (gethash "content" result)))
             (ok (null (find-package pkg-name))
                 "user package is not preloaded in parent")
             (ok (null (find-package target-name))
                 "nickname target package is not preloaded in parent")
             (ok (stringp content))
             (ok (search "(defun make-thing () ...)" content))
             (ok (search "(defun other-thing () ...)" content))
             (ok (null (find-package pkg-name))
                 "synthesized user package is cleaned up")
             (ok (null (find-package target-name))
                 "synthesized target package is cleaned up"))
        (ignore-errors (delete-file (fs-resolve-read-path defs-relative)))
        (ignore-errors (delete-file (fs-resolve-read-path source-relative)))))))

(deftest lisp-read-file-discovers-multiple-separate-local-nicknames
  (testing "collapsed read works when another file defines multiple local nicknames"
    (let* ((pkg-name "CL-MCP-TMP-LN-READ-MULTI-USER")
           (ad-target-name "CL-MCP-TMP-LN-READ-MULTI-AD-TARGET")
           (math-target-name "CL-MCP-TMP-LN-READ-MULTI-MATH-TARGET")
           (defs-relative "tests/tmp/lisp-read-local-nicknames-multi-package.lisp")
           (source-relative "tests/tmp/lisp-read-local-nicknames-multi-source.lisp")
           (defs-content
             (format nil
                     "(defpackage #:~A~%  (:use #:cl)~%  (:local-nicknames (#:ad #:~A) (#:math #:~A)))~%"
                     pkg-name ad-target-name math-target-name))
           (source-content
             (format nil
                     "(in-package #:~A)~%~%~
(defun make-thing ()~%  (ad:make-dual 1.0 0.0))~%~%~
(defun scale-thing ()~%  (math:scale 2.0 4.0))~%"
                     pkg-name)))
      (when (find-package pkg-name)
        (delete-package pkg-name))
      (when (find-package ad-target-name)
        (delete-package ad-target-name))
      (when (find-package math-target-name)
        (delete-package math-target-name))
      (fs-write-file defs-relative defs-content)
      (fs-write-file source-relative source-content)
      (unwind-protect
           (let* ((result (lisp-read-file source-relative))
                  (content (gethash "content" result)))
             (ok (null (find-package pkg-name))
                 "user package is not preloaded in parent")
             (ok (null (find-package ad-target-name))
                 "ad target package is not preloaded in parent")
             (ok (null (find-package math-target-name))
                 "math target package is not preloaded in parent")
             (ok (stringp content))
             (ok (search "(defun make-thing () ...)" content))
             (ok (search "(defun scale-thing () ...)" content))
             (ok (null (find-package pkg-name))
                 "synthesized user package is cleaned up")
             (ok (null (find-package ad-target-name))
                 "synthesized ad target package is cleaned up")
             (ok (null (find-package math-target-name))
                 "synthesized math target package is cleaned up"))
        (ignore-errors (delete-file (fs-resolve-read-path defs-relative)))
        (ignore-errors (delete-file (fs-resolve-read-path source-relative)))))))


(deftest lisp-read-file-with-package-qualified-readtable
  (call-with-qualified-readtable
   (lambda (name client-name)
     (with-temp-lisp-file "tests/tmp/lisp-read-pkg-qualified-rt.lisp"
         (format nil "(defun target () #?:before)~%")
       (lambda (path)
         (flet ((check-expansion (result text-key)
                  (let ((meta (gethash "meta" result)))
                    (ng (gethash "unparseable" meta) "the reader parsed the file")
                    (ok (eql 1 (gethash "name_matches" meta)))
                    (ok (eql 1 (gethash "expanded_forms" meta)))
                    (ok (search "(defun target () #?:before)" (gethash text-key result))))))
           (testing "The Lisp API accepts the readtable's symbol"
             (check-expansion (lisp-read-file path :readtable name :name-pattern "^target$")
                              "content"))
           (testing "A JSON tool call accepts its package-qualified name"
             (check-expansion
              (call-readtable-tool
               "lisp-read-file"
               (cl-mcp/src/tools/helpers:make-ht
                "path" path "name_pattern" "^target$" "readtable" client-name))
              "text"))
           (testing "Both APIs mark recovery when the readtable is omitted"
             (let ((direct (lisp-read-file path :name-pattern "^target$"))
                   (json (call-readtable-tool
                          "lisp-read-file"
                          (cl-mcp/src/tools/helpers:make-ht
                           "path" path "name_pattern" "^target$"))))
               (ok (eq t (gethash "unparseable" (gethash "meta" direct))))
               (ok (eq t (gethash "unparseable" (gethash "meta" json))))))))))))

(deftest named-readtable-lists-forms-past-a-worker-package
  (call-with-qualified-readtable
   (lambda (name client-name)
     (declare (ignore name))
     (with-temp-lisp-file "tests/tmp/named-rt-list-worker-package.lisp"
         (format nil "(defun before () #?:start)~%~
                      (defun uses (x) #?(worker-pkg-239::helper x) (worker-pkg-239:public x))~%~
                      (defun after () #?:end)~%")
       (lambda (path)
         (let* ((result (call-readtable-tool
                         "lisp-read-file"
                         (cl-mcp/src/tools/helpers:make-ht
                          "path" path "name_pattern" "^(uses|after)$" "readtable" client-name)))
                (meta (gethash "meta" result))
                (text (gethash "text" result)))
           (ng (gethash "unparseable" meta) text)
           (ok (eql 2 (gethash "name_matches" meta)))
           (ok (search "#?(worker-pkg-239::helper x) (worker-pkg-239:public x)" text) text)
           (ok (search "3: (defun after () #?:end)" text) text)
           (ng (find-package "WORKER-PKG-239"))))))))

(deftest lisp-read-file-raw-truncated-footer
  (testing "appends footer when content is truncated in raw mode"
    (with-temp-lisp-file "tests/tmp/footer-test.lisp"
        (format nil "~{;;; line ~A~%~}" (loop for i from 1 to 20 collect i))
      (lambda (path)
       (let* ((result (lisp-read-file path :collapsed nil :limit 5))
              (content (gethash "content" result)))
         (ok (search "[Showing lines 1-5 of 20." content)
             "footer should show range and total")
         (ok (search "Use offset=5 to read more.]" content)
             "footer should include next offset"))))))

(deftest lisp-read-file-raw-truncated-footer-with-offset
  (testing "footer reflects correct range when offset is used"
    (with-temp-lisp-file "tests/tmp/footer-offset-test.lisp"
        (format nil "~{;;; line ~A~%~}" (loop for i from 1 to 30 collect i))
      (lambda (path)
       (let* ((result (lisp-read-file path :collapsed nil :offset 10 :limit 5))
              (content (gethash "content" result)))
         (ok (search "[Showing lines 11-15 of 30." content)
             "footer should show offset-adjusted range")
         (ok (search "Use offset=15 to read more.]" content)
             "footer should include correct next offset"))))))

(deftest lisp-read-file-raw-no-footer-when-complete
  (testing "no footer when entire file fits within limit"
    (with-temp-lisp-file "tests/tmp/no-footer-test.lisp"
        (format nil "~{;;; line ~A~%~}" (loop for i from 1 to 5 collect i))
      (lambda (path)
       (let* ((result (lisp-read-file path :collapsed nil :limit 100))
              (content (gethash "content" result)))
         (ok (not (search "[Showing lines" content))
             "no footer when not truncated"))))))

(deftest lisp-read-file-default-limit-is-500
  (testing "default limit is 500 lines (not 2000)"
    (with-temp-lisp-file "tests/tmp/default-limit-test.lisp"
        (format nil "~{;;; line ~A~%~}" (loop for i from 1 to 600 collect i))
      (lambda (path)
       (let* ((result (lisp-read-file path :collapsed nil))
              (content (gethash "content" result)))
         (ok (search "[Showing lines 1-500 of 600." content)
             "default limit should be 500"))))))

(deftest lisp-read-file-raw-no-footer-on-last-chunk
  (testing "no footer when last paginated chunk exhausts the file"
    (with-temp-lisp-file
     "tests/tmp/last-chunk-test.lisp"
     (format nil "~{;;; line ~A~%~}" (loop for i from 1 to 1200 collect i))
     (lambda (path)
       (let* ((result (lisp-read-file path :collapsed nil :offset 1000 :limit 500))
              (content (gethash "content" result)))
         (ok (not (search "[Showing lines" content))
             "no footer on last chunk when remaining lines fit within limit"))))))

(deftest lisp-read-file-raw-no-footer-on-exact-size
  (testing "no footer when file is exactly limit lines"
    (with-temp-lisp-file
     "tests/tmp/exact-size-test.lisp"
     (format nil "~{;;; line ~A~%~}" (loop for i from 1 to 500 collect i))
     (lambda (path)
       (let* ((result (lisp-read-file path :collapsed nil))
              (content (gethash "content" result)))
         (ok (not (search "[Showing lines" content))
             "no footer when file is exactly 500 lines (= default limit"))))))

(deftest lisp-read-file-raw-no-footer-offset-beyond-eof
  (testing "no footer when offset is beyond end of file"
    (with-temp-lisp-file
     "tests/tmp/beyond-eof-test.lisp"
     (format nil "~{;;; line ~A~%~}" (loop for i from 1 to 10 collect i))
     (lambda (path)
       (let* ((result (lisp-read-file path :collapsed nil :offset 9999))
              (content (gethash "content" result)))
         (ok (not (search "[Showing lines" content))
             "no pagination footer when offset is beyond EOF")
         (ok (search "[Offset" content)
             "EOF message is shown when offset is beyond EOF"))))))

(deftest lisp-read-file-raw-limit-zero-signals-error
  (testing "limit=0 signals an error"
    (with-temp-lisp-file
     "tests/tmp/limit-zero-test.lisp"
     ";;; test"
     (lambda (path)
       (let ((e (handler-case (lisp-read-file path :collapsed nil :limit 0)
                  (error (e) e))))
         (ok (typep e 'cl-mcp/src/tools/helpers:arg-validation-error)
             "limit=0 should signal arg-validation-error, not a generic internal error"))))))

(deftest lisp-read-file-raw-eof-offset-message
  (testing "EOF message content when offset is past end of file"
    (with-temp-lisp-file
     "tests/tmp/eof-msg-test.lisp"
     (format nil "~{;;; line ~A~%~}" (loop for i from 1 to 10 collect i))
     (lambda (path)
       (let* ((result (lisp-read-file path :collapsed nil :offset 20))
              (content (gethash "content" result)))
         (ok (search "Offset 20" content)
             "EOF message should include the requested offset")
         (ok (search "10 total line" content)
             "EOF message should include the total line count"))))))

(deftest lisp-read-file-invalid-name-pattern-signals-error
  (testing "invalid regex in name_pattern signals arg-validation-error"
    (let ((e (handler-case (lisp-read-file "src/core.lisp" :name-pattern "(")
               (cl-mcp/src/tools/helpers:arg-validation-error (e) e))))
      (ok (typep e 'cl-mcp/src/tools/helpers:arg-validation-error)
          "invalid name_pattern regex should signal arg-validation-error")))
  (testing "invalid regex in content_pattern signals arg-validation-error"
    (let ((e (handler-case (lisp-read-file "src/core.lisp" :content-pattern "[unclosed")
               (cl-mcp/src/tools/helpers:arg-validation-error (e) e))))
      (ok (typep e 'cl-mcp/src/tools/helpers:arg-validation-error)
          "invalid content_pattern regex should signal arg-validation-error"))))

(deftest lisp-read-file-empty-path-signals-error
  (testing "empty string path signals arg-validation-error"
    (let ((e (handler-case (lisp-read-file "")
               (cl-mcp/src/tools/helpers:arg-validation-error (e) e))))
      (ok (typep e 'cl-mcp/src/tools/helpers:arg-validation-error)
          "empty path should signal arg-validation-error, not a filesystem error"))))

(deftest lisp-read-file-unbalanced-parens-helpful-error
  (testing "unbalanced parens produce a message mentioning lisp-check-parens"
    (with-temp-lisp-file "tests/tmp/unbalanced-parens.lisp"
        "(defun broken ("
      (lambda (path)
        (let ((msg (handler-case (lisp-read-file path)
                     (error (e) (format nil "~A" e)))))
          (ok msg "should signal an error on unbalanced parens")
          (ok (search "lisp-check-parens" msg)
              "error message should mention lisp-check-parens"))))))

(defun %strip-line-numbers (content)
  "Return CONTENT with the \"NNN: \" prefix that expanded forms carry removed."
  (with-output-to-string (out)
    (with-input-from-string (in content)
      (loop for line = (read-line in nil nil)
            while line
            do (multiple-value-bind (start end) (scan "^ *\\d+: " line)
                 (declare (ignore start))
                 (write-line (if end (subseq line end) line) out))))))

(deftest lisp-read-file-renders-backquote-reader-syntax
  (testing "macro bodies render with backquote, comma and comma-at"
    (with-temp-lisp-file
     "tests/tmp/backquote-render.lisp"
     (format nil "~A~%~A~%"
             "(defmacro bq-render-demo (a b &body forms)"
             "  `(let ((,a ,b)) ,@forms))")
     (lambda (path)
       (let ((content (gethash "content"
                               (lisp-read-file path
                                               :name-pattern "^bq-render-demo$"))))
         (ok (search "`(let" content)
             "quasiquote must render as a backquote")
         (ok (search "(,a ,b)" content)
             "unquote must render as a comma")
         (ok (search ",@forms" content)
             "unquote-splicing must render as ,@")
         (ok (not (search "eclector.reader" content))
             "no eclector.reader symbol may leak into the display"))))))

(deftest lisp-read-file-renders-nested-backquote
  (testing "a nested quasiquote renders with reader syntax at both levels"
    (with-temp-lisp-file
     "tests/tmp/backquote-nested.lisp"
     (format nil "~A~%~A~%"
             "(defmacro bq-nested-demo (c)"
             "  `(a `(b ,c)))")
     (lambda (path)
       (let ((content (gethash "content"
                               (lisp-read-file path
                                               :name-pattern "^bq-nested-demo$"))))
         (ok (search "`(a `(b ,c))" content)
             "the inner quasiquote must also use reader syntax")
         (ok (not (search "eclector.reader" content))
             "no eclector.reader symbol may leak into the display"))))))

(deftest lisp-read-file-backquote-round-trips
  (testing "rendered macro text reads back to the object the source reads to"
    (let ((source (format nil "~A~%~A~%~A~%"
                          "(defmacro bq-round-trip-demo (a b &body forms)"
                          "  `(let ((,a ,b))"
                          "     ,@forms))")))
      (with-temp-lisp-file
       "tests/tmp/backquote-round-trip.lisp" source
       (lambda (path)
         (let* ((content (gethash "content"
                                  (lisp-read-file
                                   path :name-pattern "^bq-round-trip-demo$")))
                (rendered (%strip-line-numbers content)))
           ;; Eclector's reader carries the primary assertion because it
           ;; yields plain conses that EQUAL can compare. CL:READ builds
           ;; SB-INT:COMMA structures, which EQUAL compares by identity,
           ;; so the CL:READ leg uses EQUALP instead.
           (ok (equal (eclector.reader:read-from-string rendered)
                      (eclector.reader:read-from-string source))
               "rendered text must read back to the same form as the source")
           (ok (equalp (read-from-string rendered)
                       (read-from-string source))
               "rendered text must read back identically under CL:READ too")))))))

(deftest lisp-read-file-malformed-backquote-cons-does-not-signal
  (testing "a literal list headed by a backquote symbol prints as a list"
    (let ((source (format nil "~A~%~A~%~A~%~A~%~A~%"
                          "(defparameter *bq-malformed-demo*"
                          "  '((eclector.reader:quasiquote)"
                          "    (eclector.reader:quasiquote a b)"
                          "    (eclector.reader:unquote . tail)"
                          "    (eclector.reader:unquote-splicing a b)))")))
      (with-temp-lisp-file
       "tests/tmp/backquote-malformed.lisp" source
       (lambda (path)
         (let ((result (handler-case (lisp-read-file
                                      path :name-pattern "bq-malformed-demo")
                         (error (e) e))))
           (ok (hash-table-p result)
               "malformed backquote conses must not signal")
           (when (hash-table-p result)
             (let ((rendered (%strip-line-numbers (gethash "content" result))))
               (ok (search "quasiquote" rendered)
                   "malformed conses fall back to ordinary list printing")
               (ok (equal (eclector.reader:read-from-string rendered)
                          (eclector.reader:read-from-string source))
                   "malformed conses must still round-trip")))))))))

(defun %render-definition (relative source name-pattern)
  "Write SOURCE to RELATIVE, expand NAME-PATTERN, and return the rendered text.
Line-number prefixes are stripped so the result can be read back."
  (with-temp-lisp-file
   relative source
   (lambda (path)
     (%strip-line-numbers
      (gethash "content" (lisp-read-file path :name-pattern name-pattern))))))

(defparameter *literal-unquote-source*
  "(defparameter *bq-literal-unquote-demo*
  '(eclector.reader:unquote value))
"
  "A top-level literal whose head is an Eclector reader symbol but which is
not reader output: no backquote encloses it, so it must print as a list.")

(deftest lisp-read-file-literal-unquote-list-is-not-converted
  (testing "an unquote list outside any backquote keeps its list form"
    (let ((rendered (%render-definition "tests/tmp/backquote-literal-unquote.lisp"
                                        *literal-unquote-source*
                                        "^\\*bq-literal-unquote-demo\\*$")))
      (ok (search "eclector.reader:unquote" rendered)
          "the literal list must still show the Eclector symbol")
      (ok (not (search "'," rendered))
          "',VALUE is (QUOTE (UNQUOTE VALUE)) and must never be emitted"))))

(deftest lisp-read-file-literal-unquote-list-reads-back
  (testing "the rendered literal unquote list is readable"
    ;; This is the property the bug violated: the tool emitted ',VALUE, which
    ;; CL:READ rejects with "Comma not inside a backquote". Asserting on the
    ;; text alone would not have caught a different unreadable spelling, so
    ;; readability is asserted directly.
    (let ((rendered (%render-definition "tests/tmp/backquote-literal-readback.lisp"
                                        *literal-unquote-source*
                                        "^\\*bq-literal-unquote-demo\\*$")))
      (ok (handler-case (progn (read-from-string rendered) t)
            (error () nil))
          "rendered text must read back without signalling")
      (ok (equal (eclector.reader:read-from-string rendered)
                 (eclector.reader:read-from-string *literal-unquote-source*))
          "and must read back to the object the source reads to"))))

(deftest lisp-read-file-unquote-converts-only-inside-a-backquote
  (testing "commas convert inside a backquote and not in data below one"
    ;; The same macro exercises both sides of the rule: `,A', `,B' and
    ;; `,@FORMS' sit at depth 1 and must convert, while the quoted list under
    ;; `,(list ...)' sits back at depth 0 -- one comma consumed one level --
    ;; and must not.
    (let* ((source "(defmacro bq-scope-demo (a b &body forms)
  `(let ((,a ,b))
     ,@forms
     ,(list '(eclector.reader:unquote raw))))
")
           (rendered (%render-definition "tests/tmp/backquote-scope.lisp"
                                         source "^bq-scope-demo$")))
      (ok (search "`(let" rendered)
          "quasiquote must render as a backquote")
      (ok (search "(,a ,b)" rendered)
          "unquote inside the backquote must render as a comma")
      (ok (search ",@forms" rendered)
          "unquote-splicing inside the backquote must render as ,@")
      (ok (search "'(eclector.reader:unquote raw)" rendered)
          "the literal below a comma is back at depth 0 and must not convert")
      (ok (equal (eclector.reader:read-from-string rendered)
                 (eclector.reader:read-from-string source))
          "the whole rendering must read back to the source object"))))

(deftest lisp-read-file-nested-quasiquote-tracks-depth
  (testing "a doubly nested quasiquote converts at both levels"
    ;; ``(A ,,C) reaches depth 2, so both commas are inside a backquote and
    ;; both must convert. A boolean "inside a quasiquote" flag would also pass
    ;; this; the depth is what also makes the depth-0 case above pass.
    (let* ((source "(defmacro bq-depth-demo (c)
  ``(a ,,c))
")
           (rendered (%render-definition "tests/tmp/backquote-depth.lisp"
                                         source "^bq-depth-demo$")))
      (ok (search "``(a ,,c)" rendered)
          "both quasiquote levels and both commas must use reader syntax")
      (ok (not (search "eclector.reader" rendered))
          "no eclector.reader symbol may leak into the display")
      (ok (equal (eclector.reader:read-from-string rendered)
                 (eclector.reader:read-from-string source))
          "the rendering must read back to the source object"))))

(deftest source-pprint-dispatch-is-rebuilt-on-reload
  (testing "reloading the source file re-registers the dispatch entries"
    ;; *SOURCE-PPRINT-DISPATCH* registers every entry in its initializer, so it
    ;; must not be a DEFVAR: DEFVAR leaves an already-bound variable alone, and
    ;; an image that had loaded an older version of the file would keep the old
    ;; table and silently ignore the new entries until a full restart.
    ;;
    ;; No other test can see this, because every test run starts from a fresh
    ;; image where the variable is unbound and DEFVAR and DEFPARAMETER behave
    ;; identically. So the pre-reload state is set up explicitly: install a
    ;; table that lacks the backquote entries -- standing in for the older
    ;; version -- and then reload the source file.  *SIGNATURE-PPRINT-DISPATCH*
    ;; is checked alongside it because it is built from the same entries and
    ;; carries exactly the same hazard.
    ;;
    ;; The reload is a plain LOAD rather than (ASDF:LOAD-SYSTEM ... :FORCE T).
    ;; The umbrella suite runs inside ASDF:OPERATE (test-op), and ASDF refuses
    ;; :FORCE in a nested OPERATE call, so the load-system spelling passes
    ;; under `rove tests/lisp-read-file-test.lisp' and errors under
    ;; `rove cl-mcp.asd'.  LOAD re-evaluates every top-level form in the file,
    ;; which is precisely the DEFPARAMETER-vs-DEFVAR distinction under test.
    (let ((saved cl-mcp/src/lisp-read-file::*source-pprint-dispatch*)
          (saved-signature cl-mcp/src/lisp-read-file::*signature-pprint-dispatch*)
          (form (list 'eclector.reader:quasiquote
                      (list 'a (list 'eclector.reader:unquote 'b)))))
      (unwind-protect
           (progn
             (setf cl-mcp/src/lisp-read-file::*source-pprint-dispatch*
                   (copy-pprint-dispatch nil)
                   cl-mcp/src/lisp-read-file::*signature-pprint-dispatch*
                   (copy-pprint-dispatch nil))
             (let ((stale (cl-mcp/src/lisp-read-file::%form->string form))
                   (stale-signature
                    (cl-mcp/src/lisp-read-file::%collapse-def-form
                     (list 'defparameter '*stale-demo* form))))
               (ok (search "eclector.reader" stale)
                   "precondition: the stale table renders the raw cons")
               (ok (search "eclector.reader" stale-signature)
                   "precondition: the stale signature table renders it too"))
             (let ((*standard-output* (make-broadcast-stream))
                   (*error-output* (make-broadcast-stream)))
               (handler-bind ((warning
                                (lambda (c)
                                  (let ((restart (find-restart 'muffle-warning c)))
                                    (when restart (invoke-restart restart))))))
                 (load (asdf:system-relative-pathname
                        "cl-mcp" "src/lisp-read-file.lisp"))))
             (let ((reloaded (cl-mcp/src/lisp-read-file::%form->string form))
                   (reloaded-signature
                    (cl-mcp/src/lisp-read-file::%collapse-def-form
                     (list 'defparameter '*stale-demo* form))))
               (ok (not (search "eclector.reader" reloaded))
                   "the reload must re-register the backquote entries")
               (ok (search "`" reloaded)
                   "quasiquote must render as a backquote again")
               (ok (search "," reloaded)
                   "unquote must render as a comma again")
               (ok (not (search "eclector.reader" reloaded-signature))
                   "the same reload must rebuild the signature table")
               (ok (search "`" reloaded-signature)
                   "and a signature must render the backquote again too")))
        (setf cl-mcp/src/lisp-read-file::*source-pprint-dispatch* saved
              cl-mcp/src/lisp-read-file::*signature-pprint-dispatch*
              saved-signature)))))

(deftest lisp-read-file-expanded-form-echoes-the-file
  ;; Preserve the original whitespace so a caller can use expanded source as
  ;; lisp-patch-form old_text and rely on the corresponding line numbers.
  (with-temp-lisp-file
   "tests/tmp/raw-echo-demo.lisp"
   (format nil "~{~A~%~}"
           (list "(defgeneric raw-echo-demo (x)"
                 "  (:documentation \"Doc.\"))"
                 ""
                 "(defun raw-echo-caller (x)"
                 "  ;; an inner comment"
                 "  (restart-case (raw-echo-demo x)"
                 "    (:give-up ()"
                 "      :report \"stop\""
                 "      nil)))"))
   (lambda (path)
     (let ((content (gethash "content"
                             (lisp-read-file path
                                             :name-pattern "^raw-echo-caller$"))))
       (testing "the file's own text is echoed, not a re-print of it"
         (ok (search "(:give-up ()" content)
             "an empty lambda list stays () rather than becoming NIL")
         (ok (null (search "(:give-up nil" content))))
       (testing "a comment inside the form survives expansion"
         (ok (search ";; an inner comment" content)))
       (testing "each numbered line is that line of the file"
         (ok (search "4: (defun raw-echo-caller (x)" content))
         (ok (search "5:   ;; an inner comment" content))
         (ok (search "7:     (:give-up ()" content))
         (ok (search "9:       nil)))" content)))))))

(deftest lisp-read-file-expanded-form-keeps-numbers-aligned-with-the-file
  (with-temp-lisp-file
   "tests/tmp/raw-echo-defgeneric.lisp"
   (format nil "~{~A~%~}"
           (list "(defgeneric spanning-demo (x)"
                 "  (:documentation \"Doc.\"))"
                 ""
                 "(defun after-the-generic () 42)"))
   (lambda (path)
     (let ((content (gethash "content"
                             (lisp-read-file path
                                             :name-pattern "^spanning-demo$"))))
       (testing "the two source lines stay two lines, numbered 1 and 2"
         (ok (search "1: (defgeneric spanning-demo (x)" content))
         (ok (search "2:   (:documentation \"Doc.\"))" content)))
       (testing "nothing is reported on line 3, which the file leaves blank"
         (ok (null (search "3:   (:documentation" content))))))))

(deftest lisp-read-file-content-pattern-sees-backquote-reader-syntax
  ;; content_pattern matches the printed form. Its printer must express
  ;; quasiquotation in reader syntax so patterns like ",@forms" can match.
  (with-temp-lisp-file
   "tests/tmp/backquote-content-match.lisp"
   (format nil "~{~A~%~}"
           (list "(defmacro bq-content-demo (a b &body forms)"
                 "  `(let ((,a ,b)) ,@forms))"
                 ""
                 "(defun bq-content-other () :unrelated)"))
   (lambda (path)
     (testing "a comma-at in a macro body is matchable through content_pattern"
       (let ((content (gethash "content"
                               (lisp-read-file path :content-pattern ",@forms"))))
         (ok (search "bq-content-demo" content))
         (ok (search ",@forms" content)
             "the matched form is echoed with its reader syntax intact")))
     (testing "a pattern naming eclector internals matches nothing"
       (let ((content (gethash "content"
                               (lisp-read-file path
                                               :content-pattern "eclector"))))
         (ok (null (search "`(let" content))
             "no form expanded, so the macro body is not shown"))))))

(defparameter *missing-close-source*
  (format nil "~{~A~%~}"
          (list "(in-package #:cl-user)"
                ""
                "(defun probe-a (x)"
                "  (let ((y (* x 2)))"
                "    (if (> y 10)"
                "        (format t \"big\")"
                "        (format t \"small\")"
                "    y))"
                ""
                "(defun probe-c (x)"
                "  (list x x x))"))
  "PROBE-A (line 3) never closes: line 8 needs one more ), so PROBE-C is swallowed.")

(defparameter *stray-close-source*
  (format nil "~{~A~%~}"
          (list "(defun a ()"
                "  (list 1)))"
                ""
                "(defun b () 2)"))
  "One ) too many at the end of line 2.")

(defun %unparseable-message (path &rest keys)
  "Call lisp-read-file on PATH with KEYS and return the file-unparseable-error
message it signals, or NIL when it returns normally."
  (handler-case (progn (apply #'lisp-read-file path keys) nil)
    (file-unparseable-error (e) (princ-to-string e))))

(defun %read-file-tool-text (path &rest kvs)
  "Call the lisp-read-file tool handler on PATH with KVS argument pairs at the
2025-11-25 protocol and return (VALUES text is-error)."
  (let ((state (cl-mcp/src/state:make-state))
        (args (apply #'cl-mcp/src/tools/helpers:make-ht "path" path kvs)))
    (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
    (let* ((response (cl-mcp/src/lisp-read-file::lisp-read-file-handler state 1 args))
           (payload (gethash "result" response))
           (content (and payload (gethash "content" payload))))
      (values (and content (plusp (length content)) (gethash "text" (aref content 0)))
              (and payload (gethash "isError" payload))))))

(deftest lisp-read-file-broken-file-gets-the-shared-diagnosis
  (testing "a missing ) is reported with the form, the likely fix and the recovery path"
    (with-temp-lisp-file "tests/tmp/read-file-missing-close.lisp" *missing-close-source*
      (lambda (path)
        (let ((message (%unparseable-message path)))
          (ok message "collapsed reading of a broken file signals file-unparseable-error")
          (ok (search "unclosed (form starting at line 3: \"(defun probe-a (x)\")" message))
          (ok (search "Likely fix, inferred from indentation:" message))
          (ok (search "Next top-level form probably begins at line 10" message))
          ;; A read-only tool names no write path (#324); lisp-check-parens,
          ;; which it points at, gives the recovery steps.
          (ng (search "fs-write-file" message) "no write path from a read")
          (ok (search "lisp-check-parens path=" message) "the way to the recovery steps")
          (ng (search "use lisp-check-parens)" message) "the old one-line hint is gone")))))
  (testing "a stray ) takes the same path instead of escaping as an internal error"
    (with-temp-lisp-file "tests/tmp/read-file-stray-close.lisp" *stray-close-source*
      (lambda (path)
        (let ((message (%unparseable-message path)))
          (ok message "stray-right-parenthesis is not end-of-file, and must still be caught")
          (ok (search "extra \")\" at line 2" message))
          (multiple-value-bind (text is-error) (%read-file-tool-text path)
            (ok is-error)
            (ok (search "extra \")\"" text))
            (ng (search "Internal error during" text))))))))

(deftest lisp-read-file-lenient-path-shows-the-prefix-and-says-where-it-stops
  (if (%try-load :named-readtables)
      (with-temp-lisp-file "tests/tmp/read-file-lenient-break.lisp"
          (format nil "~{~A~%~}"
                  (list "(in-package #:cl-user)"
                        "(named-readtables:in-readtable :standard)"
                        ""
                        "(defun before-break () 1)"
                        ""
                        "(defun after-break ()"
                        "  (list 1)"
                        ""
                        "(defun never-seen () 3)"))
        (lambda (path)
          (let* ((result (lisp-read-file path))
                 (content (gethash "content" result))
                 (meta (gethash "meta" result)))
            (testing "the forms before the breakage are still shown"
              (ok (search "(defun before-break ()" content)))
            (testing "and the breakage is named below them, never silently dropped"
              (ok (search "unclosed (form starting at line 6" content))
              (ok (search "forms before it can still be edited" content)
                  "the message knows the prefix is editable")
              (ok (eq t (gethash "unparseable" meta)))
              (ok (eql 6 (gethash "unparseable_from_line" meta))))
            (testing "the swallowed definition is not presented as a form"
              (ng (search ": (defun never-seen" content))))))
      (skip "named-readtables not available")))

(deftest lisp-read-file-broken-file-outside-the-project-root-gets-no-overwrite-path
  (testing "a dependency's broken source is diagnosed but not sent to fs-write-file"
    (let* ((root (system-source-directory :cl-mcp))
           (narrow (merge-pathnames "tests/tmp/narrow-root/" root))
           (outside (merge-pathnames "tests/tmp/outside-broken.lisp" root)))
      (ensure-directories-exist narrow)
      (with-open-file (out outside :direction :output :if-exists :supersede)
        (write-string *stray-close-source* out))
      (unwind-protect
           ;; The file sits under the cl-mcp system's source directory, which the
           ;; read policy allows, but outside the (narrowed) project root.
           (let ((cl-mcp/src/project-root:*project-root* narrow))
             (let ((message (%unparseable-message (namestring outside))))
               (ok message)
               (ok (search "extra \")\"" message) "the diagnosis is still given")
               (ng (search "fs-write-file" message)
                   "no overwrite instruction for a path fs-write-file would reject")))
        (ignore-errors (delete-file outside))))))

(deftest lisp-read-file-reads-past-a-readtable-the-server-lacks
  ;; Issue #324: mgl-pax files listed 2 of 246 forms and said so only at the end
  ;; and in meta; ironclad's #@ had no read path at all.
  (with-temp-lisp-file "tests/tmp/read-file-unknown-readtable.lisp"
      (format nil "(in-package #:cl-user)~%~%~
                   (named-readtables:in-readtable :no-such-readtable-324)~%~%~
                   (defun uses-macro () #@foo)~%~%(defun after-it (x)~%  (list x #@(a b)))~%~%~
                   (defvar *last* 1)~%")
    (lambda (path)
      (let* ((result (lisp-read-file path))
             (content (gethash "content" result))
             (meta (gethash "meta" result)))
        (testing "the top says the parse stops, and where"
          (ok (eql 0 (search "NOTE: the parse stops at line 4" content)) content))
        (testing "the forms after the declaration are still listed, marked as read without it"
          (ok (search "Read past the in-readtable without it" content))
          (ok (search "(defun uses-macro ()" content))
          (ok (search "(defun after-it (x)" content))
          (ok (search "(defvar *last*" content))
          (ok (eql 3 (gethash "forms_read_past" meta))))
        (testing "the reason is given without a write path"
          (ok (search "no-such-readtable-324" content :test #'char-equal))
          (ng (search "fs-write-file" content)))
        (ok (eq t (gethash "unparseable" meta)))
        (ok (eql 4 (gethash "unparseable_from_line" meta)))))))

(deftest lisp-read-file-says-where-a-recovered-listing-stops-again
  ;; The second stop is a plain END-OF-FILE on the server's own string stream,
  ;; which tells the reader of the listing nothing.
  (with-temp-lisp-file "tests/tmp/read-file-stops-again.lisp"
      (format nil "(in-package #:cl-user)~%~
                   (named-readtables:in-readtable :no-such-readtable-601)~%~
                   (named-readtables:in-readtable :standard)~%~
                   (defun closed () 1)~%~
                   (defun unclosed ()~%  (list 1~%")
    (lambda (path)
      (let ((content (gethash "content" (lisp-read-file path))))
        (ok (search "The listing stops again after line 4: unexpected end of input" content)
            content)
        (ng (search "STRING-INPUT-STREAM" content))))))

(deftest lisp-read-file-reads-past-a-readtable-without-a-standard-diagnosis
  ;; Review of PR #340: an odd number of " in a pythonic-string file made the
  ;; standard scan's verdict the stop line and the reason, with a repair hint.
  (with-temp-lisp-file "tests/tmp/read-file-pythonic.lisp"
      (format nil "(in-package #:cl-user)~%(named-readtables:in-readtable :pythonic-324)~%~%~
                   (defun doc-a () \"\"\"Say \"yes\" or \"no\" or \"maybe.\"\"\" 1)~%~%~
                   (defun after-doc () 2)~%")
    (lambda (path)
      (let* ((result (lisp-read-file path))
             (content (gethash "content" result)))
        (ok (eql 0 (search "NOTE: the parse stops at line 3 of" content)) content)
        (ok (eql 3 (gethash "unparseable_from_line" (gethash "meta" result))))
        (ok (search "pythonic-324" content :test #'char-equal) "the readtable is named")
        (ng (search "Unterminated string" content) "no standard-syntax verdict")
        (ng (search "lisp-check-parens path=" content) "no repair pointer")))))

(deftest lisp-read-file-reads-past-in-the-file-s-package
  ;; Review of PR #340: the recovered part was read in the caller's package,
  ;; so its symbols were interned there.
  (let ((probe (make-package (format nil "CL-MCP-READ-PAST-PROBE-~D" (random 100000))
                             :use '("CL"))))
    (unwind-protect
         (with-temp-lisp-file "tests/tmp/read-file-past-package.lisp"
             (format nil "(defpackage #:cl-mcp-read-past-324 (:use #:cl))~%~
                          (in-package #:cl-mcp-read-past-324)~%~
                          (named-readtables:in-readtable :no-such-readtable-324b)~%~%~
                          (defun read-past-only-symbol-324 () 1)~%")
           (lambda (path)
             (let ((*package* probe))
               (ok (search "(defun read-past-only-symbol-324 ()"
                           (gethash "content" (lisp-read-file path)))))
             (ok (null (find-symbol "READ-PAST-ONLY-SYMBOL-324" probe))
                 "nothing interned into the caller's package")
             ;; A dependency's file: outside the (narrowed) project root, its
             ;; own defpackage found only through the file itself.
             (let ((narrow (merge-pathnames "tests/tmp/narrow-root-324/"
                                            (system-source-directory :cl-mcp))))
               (ensure-directories-exist narrow)
               (let ((*package* probe)
                     (cl-mcp/src/project-root:*project-root* narrow))
                 (ok (search "(defun read-past-only-symbol-324 ()"
                             (gethash "content"
                                      (lisp-read-file
                                       (namestring
                                        (merge-pathnames path
                                                         (system-source-directory :cl-mcp))))))
                     "the lambda list is read in the file's package"))
               (ok (null (find-symbol "READ-PAST-ONLY-SYMBOL-324" probe))
                   "nothing interned outside the project root either"))))
      (delete-package probe))))

(deftest lisp-read-file-lists-a-file-with-an-unknown-dispatch-macro
  ;; Issue #324: a #@ the reader does not know made the whole file an error.
  (with-temp-lisp-file "tests/tmp/read-file-unknown-dispatch.lisp"
      (format nil "(in-package #:cl-user)~%~%(defun first-one () 1)~%~%~
                   (defconstant +k+ #@(1 2 3))~%~%(defun last-one () 3)~%")
    (lambda (path)
      (let* ((result (lisp-read-file path))
             (content (gethash "content" result)))
        (ok (eql 0 (search "NOTE: the file does not parse as written" content)) content)
        (ok (search "Read with recovery" content))
        (ok (search "(defun first-one ()" content))
        (ok (search "(defun last-one ()" content) "the forms after the #@ are listed")
        (ng (search "fs-write-file" content))
        (ok (eq t (gethash "unparseable" (gethash "meta" result))))))))

(deftest lisp-read-file-lists-both-sides-of-a-comma-error
  (dolist (body '(",42" "[1, 2]"))
    (with-temp-lisp-file "tests/tmp/read-file-comma.lisp"
        (format nil "(defun keep () 'mine)~%(defun p () ~A)~%(defun z () 1)~%" body)
      (lambda (path)
        (let* ((listing (lisp-read-file path))
               (text (gethash "content" listing))
               (expanded (gethash "content" (lisp-read-file path :name-pattern "^keep$"))))
          (ok (search "Read with recovery" text))
          (ok (search "(defun keep ()" text))
          (ok (search "(defun p ()" text))
          (ok (search "(defun z ()" text))
          (ok (search "(defun keep () 'mine)" expanded))
          (ok (eq t (gethash "unparseable" (gethash "meta" listing))))
          (ng (search "fs-write-file" text)))))))

(deftest lisp-read-file-truncated-read-is-not-diagnosed
  (testing "a valid file larger than the read cap is reported as too large, not as broken"
    (with-temp-lisp-file "tests/tmp/read-file-large-valid.lisp"
        (format nil "(defun target ()~%  (list 1 2 3 4 5 6 7 8 9 10))~%")
      (lambda (path)
        (let ((message (handler-case
                           (let ((cl-mcp/src/fs::*fs-read-max-bytes* 16))
                             (lisp-read-file path)
                             nil)
                         (error (e) (princ-to-string e)))))
          (ok message "the read is cut, so reading must fail")
          (ok (search "exceeds the read limit" message))
          (ng (search "Unbalanced" message) "a cut-off prefix is not a delimiter verdict"))))))

(deftest lisp-read-file-raw-mode-still-reads-a-broken-file
  (testing "collapsed=false does not parse, so it shows the text as is"
    (with-temp-lisp-file "tests/tmp/read-file-raw-broken.lisp" *stray-close-source*
      (lambda (path)
        (let* ((result (lisp-read-file path :collapsed nil :offset 1 :limit 1))
               (content (gethash "content" result)))
          (ok (string= (gethash "mode" result) "raw"))
          (ok (search "(list 1)))" content)))))))

(deftest lisp-read-file-expands-a-form-after-in-readtable-to-its-own-lines
  ;; Issue #191: the expansion prints the form's own lines after an
  ;; in-readtable switch, not the newline or blank line after it.
  (with-temp-lisp-file "tests/tmp/read-file-in-readtable.lisp"
      (format nil "(named-readtables:in-readtable :standard)~%(defun a ()~%  1)~%~%~
                   (defun b () 2)~%")
    (lambda (relative)
      (let ((text (gethash "content" (lisp-read-file relative :name-pattern "^a$"))))
        (ok (search (format nil "2: (defun a ()~%3:   1)~%5: (defun b () ...)") text)
            text)))))

(defun %read-within (seconds relative &rest arguments)
  "Return the content LISP-READ-FILE gives for RELATIVE with ARGUMENTS, the
condition it signalled, or :TIMEOUT when it has not answered within SECONDS.
The read runs on a thread of its own, destroyed on the way out whenever it is
still running -- a hang, or a wait that was itself interrupted -- so a test of
a hang fails instead of hanging the suite, and leaves no thread behind."
  (let* ((result nil)
         (thread (bordeaux-threads:make-thread
                  (lambda ()
                    (setf result
                          (handler-case
                              (gethash "content"
                                       (apply #'lisp-read-file relative arguments))
                            (serious-condition (c) c))))
                  :name "lisp-read-file-test-read-within")))
    (unwind-protect
         (progn
           (loop repeat (round (* seconds 100))
                 while (bordeaux-threads:thread-alive-p thread)
                 do (sleep 0.01d0))
           (if (bordeaux-threads:thread-alive-p thread) :timeout result))
      (when (bordeaux-threads:thread-alive-p thread)
        (ignore-errors (bordeaux-threads:destroy-thread thread))))))

(defparameter *circular-literal-source*
  (format nil "(in-package #:cl-user)~%~%~
               (defparameter *circ* '#1=(a b . #1#))~%~%~
               (defparameter *car-circ* '#2=(#2#))~%~%~
               (defparameter *vector-circ* '#3=#(a #3#))~%~%~
               (defun uses-circ ()~%  (let ((x '#4=(a b . #4#))) (car x)))~%")
  "Circular literals in values and in a body: valid CL that Eclector reads.
Issue #285: printing them without *PRINT-CIRCLE* never ends.")

(deftest lisp-read-file-collapses-circular-literals
  (testing "the collapsed view of circular values answers and summarizes them"
    (with-temp-lisp-file "tests/tmp/read-file-circular.lisp" *circular-literal-source*
      (lambda (path)
        (let ((content (%read-within 2 path)))
          (ok (stringp content) (format nil "answered: ~A" content))
          (when (stringp content)
            (ok (search "(defparameter *circ* '#1=(a b . #1#) ..." content))
            (ok (search "(defparameter *car-circ* '#1=(#1#) ..." content))
            (ok (search "(defparameter *vector-circ* '#1=#(a #1#) ..." content))
            (ok (search "(defun uses-circ () ..." content))))))))

(deftest lisp-read-file-content-pattern-over-circular-literals
  (testing "content_pattern prints each form to match it, circular ones included"
    (with-temp-lisp-file "tests/tmp/read-file-circular-pattern.lisp"
        *circular-literal-source*
      (lambda (path)
        (let ((none (%read-within 2 path :content-pattern "zzz"))
              (some (%read-within 2 path :content-pattern "\\(a b")))
          (ok (stringp none) "a pattern that matches nothing answers")
          (ok (stringp some) "a pattern that matches inside a cycle answers")
          (when (stringp some)
            (ok (search "(defparameter *circ* '#1=(a b . #1#))" some)
                "the matching form is expanded from its source")
            (ok (search "(let ((x '#4=(a b . #4#))) (car x))" some))))))))

(deftest lisp-read-file-circular-names-and-spines
  (testing "a circular definition name or a circular form spine is summarized"
    (with-temp-lisp-file "tests/tmp/read-file-circular-spine.lisp"
        (format nil "(defthing #1=(a . #1#))~%~%~
                     (defmethod spun . #2=(:before . #2#))~%~%~
                     (defun after () 1)~%")
      (lambda (path)
        (let ((content (%read-within 2 path)))
          (ok (stringp content) (format nil "answered: ~A" content))
          (when (stringp content)
            (ok (search "(defthing #1=(a . #1#) ..." content))
            (ok (search "(defmethod spun ..." content))
            (ok (search "(defun after () ..." content)
                "the forms after them are still listed")))))))

(defstruct circular-fixture-node
  "A structure the #S fixture below names, so the read fails for the reason
the test is about rather than for an unknown structure name.
LABEL is any value; NEXT is the node it refers to, itself in the fixture."
  (label nil)  ; Any value; the fixture gives 1.
  (next nil))  ; The node referred to: the fixture's #1#, the node itself.

(deftest lisp-read-file-circular-top-level-forms-and-structures
  (testing "a circular head and a top-level circular vector are summarized"
    (with-temp-lisp-file "tests/tmp/read-file-circular-top-level.lisp"
        (format nil "(#1=(a . #1#) foo)~%~%#2=#(a #2#)~%~%(defun after () 1)~%")
      (lambda (path)
        (dolist (arguments '(() (:content-pattern "zzz")))
          (let ((content (apply #'%read-within 2 path arguments)))
            (ok (stringp content)
                (format nil "answered with ~S: ~A" arguments content))
            (when (stringp content)
              (ok (search "(#1=(a . #1#) ...)" content))
              (ok (search "#1=#(a #1#)" content :test #'char-equal))
              (ok (search "(defun after () ..." content))))))))
  (testing "a #S that refers to itself is refused promptly"
    ;; cl-mcp's Eclector client builds no structure for #S, so any #S -- even
    ;; of a structure this image defines -- leaves the file unparseable.  The
    ;; report of that failure holds the reader's fixup node for #1#, which is
    ;; circular, and printing it whole never ended.
    (with-temp-lisp-file "tests/tmp/read-file-circular-structure.lisp"
        (format nil "(defparameter *node* '#1=#S(~S :label 1 :next #1#))~%"
                'circular-fixture-node)
      (lambda (path)
        (let ((answer (%read-within 2 path)))
          (ok (or (stringp answer) (typep answer 'file-unparseable-error))
              (format nil "answered: ~A" (if (typep answer 'condition)
                                             (type-of answer)
                                             answer))))))))

(deftest lisp-read-file-circle-notation-stays-in-its-own-piece
  (testing "a cycle in a body does not put labels on the lambda list"
    (with-temp-lisp-file "tests/tmp/read-file-circular-body.lisp"
        (format nil "(defun g (zz285unknown:x &optional (y zz285unknown:x))~%  ~
                     '#1=(a . #1#))~%")
      (lambda (path)
        (let ((content (%read-within 2 path)))
          (ok (stringp content) (format nil "answered: ~A" content))
          (when (stringp content)
            (ok (search "(defun g (x &optional (y x)) ..." content) content)))))))

(deftest lisp-read-file-long-variable-value-is-summarized-quickly
  (testing "a long literal value is printed only as far as the summary shows it"
    (with-temp-lisp-file "tests/tmp/read-file-long-value.lisp"
        (format nil "(defparameter *table* '(~{(~D . ~:*~D)~^ ~}))~%"
                (loop for i below 20000 collect i))
      (lambda (path)
        (let ((content (%read-within 3 path)))
          (ok (stringp content) (format nil "answered: ~A" content))
          (when (stringp content)
            (ok (search "(defparameter *table* '((0 . 0) (1 . 1)" content))))))))

(deftest lisp-read-file-short-nested-value-is-shown-whole
  (testing "the print level bounding a value does not cut what fits the summary"
    (with-temp-lisp-file "tests/tmp/read-file-nested-value.lisp"
        (format nil "(defparameter *nested* '(:a (:b (:c (:d (:e (:f 1)))))))~%")
      (lambda (path)
        (let ((content (%read-within 2 path)))
          (ok (and (stringp content)
                   (search "'(:a (:b (:c (:d (:e (:f 1)))))) ..." content))
              (format nil "shown whole: ~A" content)))))))

(deftest lisp-read-file-circular-backquote-template
  (testing "a backquote template with a circular tail is read and summarized"
    ;; SBCL's reader never returns from it; the package-header scan used that
    ;; reader on every form before Eclector saw the file.
    (with-temp-lisp-file "tests/tmp/read-file-circular-backquote.lisp"
        (format nil "(in-package #:cl-user)~%~%~
                     (defmacro q () `(a . #1=(b . #1#)))~%~%~
                     (defun after () 1)~%")
      (lambda (path)
        (let ((content (%read-within 2 path)))
          (ok (stringp content) (format nil "answered: ~A" content))
          (when (stringp content)
            (ok (search "(defmacro q () ..." content))
            (ok (search "(defun after () ..." content))))))))
