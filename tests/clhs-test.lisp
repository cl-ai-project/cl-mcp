;;;; tests/clhs-test.lisp

(defpackage #:cl-mcp/tests/clhs-test
  (:use #:cl)
    (:import-from #:rove
                #:deftest
                #:testing
                #:ok
                #:signals)
  (:import-from #:cl-mcp/src/clhs
                #:clhs-lookup))

(in-package #:cl-mcp/tests/clhs-test)

(defparameter *clhs-load-status* :not-tried
  "Cached result of trying to load the optional :clhs library.
Avoids re-attempting a known-failing load for every test.")

(defun %clhs-available-p ()
  "Return T iff :clhs has been (or can be) loaded.
Probes once and caches the result in *clhs-load-status*."
  (when (eq *clhs-load-status* :not-tried)
    (setf *clhs-load-status*
          (handler-case
              (progn (cl-mcp/src/clhs::%ensure-clhs-loaded) :ok)
            (error () :failed))))
  (eq *clhs-load-status* :ok))

(defmacro with-clhs-or-skip (&body body)
  "Run BODY when :clhs is loadable; otherwise emit a rove SKIP marker.
Lets these tests pass on hosts where the optional :clhs library is not
installed (e.g. minimal CI Quicklisp dists)."
  `(if (%clhs-available-p)
       (progn ,@body)
       (rove:skip ":clhs library not available in this environment")))

;;; ---------------------------------------------------------------------------
;;; Symbol Lookup Tests
;;; ---------------------------------------------------------------------------

(deftest clhs-lookup-symbol-returns-hash-table
  (testing "clhs-lookup returns hash-table for valid CL symbol"
    (with-clhs-or-skip
      (let ((result (clhs-lookup "loop")))
        (ok (hash-table-p result))
        (ok (gethash "symbol" result))
        (ok (gethash "url" result))
        (ok (member (gethash "source" result) '("local" "remote") :test #'string=))))))

(deftest clhs-lookup-symbol-case-insensitive
  (testing "clhs-lookup is case-insensitive for symbols"
    (with-clhs-or-skip
      (let ((result-lower (clhs-lookup "loop"))
            (result-upper (clhs-lookup "LOOP"))
            (result-mixed (clhs-lookup "Loop")))
        (ok (string= (gethash "symbol" result-lower)
                     (gethash "symbol" result-upper)))
        (ok (string= (gethash "symbol" result-lower)
                     (gethash "symbol" result-mixed)))))))

(deftest clhs-lookup-symbol-with-hyphen
  (testing "clhs-lookup handles hyphenated symbols"
    (with-clhs-or-skip
      (let ((result (clhs-lookup "handler-case")))
        (ok (hash-table-p result))
        (ok (string= (gethash "symbol" result) "handler-case"))))))

(deftest clhs-lookup-symbol-content-extraction
  (testing "clhs-lookup extracts content when include_content is true"
    (with-clhs-or-skip
      (let ((result (clhs-lookup "loop" :include-content t)))
        (when (string= (gethash "source" result) "local")
          (let ((content (gethash "content" result)))
            (ok content "Content should be present for local source")
            (when content
              ;; Content is MCP format: vector of hash-tables
              (ok (vectorp content) "Content should be a vector (MCP format)")
              (ok (> (length content) 0) "Content should have at least one element")
              (let ((first-item (aref content 0)))
                (ok (hash-table-p first-item) "First element should be hash-table")
                (ok (gethash "type" first-item) "Content item should have type")
                (ok (gethash "text" first-item) "Content item should have text")))))))))

(deftest clhs-lookup-symbol-no-content
  (testing "clhs-lookup omits content when include_content is false"
    (with-clhs-or-skip
      (let ((result (clhs-lookup "loop" :include-content nil)))
        (ok (null (gethash "content" result)))))))

(deftest clhs-lookup-unknown-symbol-errors
  (testing "clhs-lookup signals error for unknown symbol"
    (ok (signals (clhs-lookup "not-a-real-cl-symbol-xyz")))))

(deftest clhs-lookup-unknown-symbol-is-a-tool-refusal
  ;; Force a real lookup miss without depending on a HyperSpec installation.
  (let* ((cl-mcp/src/clhs::*clhs-symbol-map* (make-hash-table :test #'equal))
         (state (cl-mcp/src/state:make-state))
         (args (make-hash-table :test #'equal)))
    (setf (cl-mcp/src/state:protocol-version state) "2025-11-25"
          (gethash "query" args) "no-such-symbol-zz")
    (let* ((reply (cl-mcp/src/clhs::clhs-lookup-handler state 17 args))
           (result (gethash "result" reply)))
      (ok (null (gethash "error" reply)))
      (ok (and result (eq t (gethash "isError" result))))
      (ok (and result (search "No HyperSpec entry"
                              (gethash "text" (aref (gethash "content" result) 0))))))))

;;; ---------------------------------------------------------------------------
;;; Section Lookup Tests
;;; ---------------------------------------------------------------------------

(deftest clhs-lookup-section-returns-hash-table
  (testing "clhs-lookup returns hash-table for section number"
    (with-clhs-or-skip
      (let ((result (clhs-lookup "22.3")))
        (ok (hash-table-p result))
        (ok (gethash "section" result))
        (ok (string= (gethash "section" result) "22.3"))
        (ok (gethash "url" result))))))

(deftest clhs-lookup-section-deep-nesting
  (testing "clhs-lookup handles deeply nested sections"
    (with-clhs-or-skip
      (let ((result (clhs-lookup "22.3.1")))
        (ok (hash-table-p result))
        (ok (string= (gethash "section" result) "22.3.1"))))))

(deftest clhs-lookup-section-chapter-only
  (testing "clhs-lookup handles chapter-only numbers"
    (with-clhs-or-skip
      (let ((result (clhs-lookup "3")))
        (ok (hash-table-p result))
        (ok (string= (gethash "section" result) "3"))))))

(deftest clhs-lookup-section-content-extraction
  (testing "clhs-lookup extracts content for sections when local"
    (with-clhs-or-skip
      (let ((result (clhs-lookup "22.3" :include-content t)))
        (when (string= (gethash "source" result) "local")
          (let ((content (gethash "content" result)))
            (ok content "Content should be present for local section")))))))

;;; ---------------------------------------------------------------------------
;;; Auto-Detection Tests
;;; ---------------------------------------------------------------------------

(deftest clhs-lookup-distinguishes-section-from-symbol
  (testing "clhs-lookup correctly distinguishes section numbers from symbols"
    (with-clhs-or-skip
      ;; Section: starts with digit, contains only digits and dots
      (let ((section-result (clhs-lookup "22.3")))
        (ok (gethash "section" section-result))
        (ok (null (gethash "symbol" section-result))))
      ;; Symbol: contains letters
      (let ((symbol-result (clhs-lookup "loop")))
        (ok (gethash "symbol" symbol-result))
        (ok (null (gethash "section" symbol-result)))))))

(deftest clhs-lookup-section-not-found-returns-error
  (testing "clhs-lookup returns isError for non-existent section"
    (with-clhs-or-skip
      (let ((result (clhs-lookup "99.99")))
        (ok (hash-table-p result))
        (ok (gethash "isError" result)
            "should have isError flag for non-existent section")
        (let ((content (gethash "content" result)))
          (ok (vectorp content) "content should be MCP format vector")
          (when (and (vectorp content) (> (length content) 0))
            (ok (search "99.99" (gethash "text" (aref content 0)))
                "error message should mention the section number")))))))

(deftest clhs-lookup-format-as-symbol
  (testing "clhs-lookup treats 'format' as symbol not section"
    (with-clhs-or-skip
      (let ((result (clhs-lookup "format")))
        (ok (gethash "symbol" result))
        (ok (string= (gethash "symbol" result) "format"))))))

(deftest clhs-lookup-single-digit-chapter-section
  (testing "clhs-lookup correctly handles single-digit chapter sections with zero-padding"
    (with-clhs-or-skip
      ;; M-6 fix: chapter numbers are zero-padded to 2 digits (e.g., 7 -> 07)
      ;; so the file is 07_a.htm, not 7_a.htm.
      (let ((result (clhs-lookup "7.1")))
        (ok (hash-table-p result))
        (when (gethash "section" result)
          (ok (string= (gethash "section" result) "7.1")))
        ;; If local, the URL should contain the zero-padded filename
        (when (gethash "url" result)
          (ok (search "07_a" (gethash "url" result))
              "URL should use zero-padded chapter number 07_a.htm")))
      ;; Also test chapter 3 subsection
      (let ((result (clhs-lookup "3.1")))
        (ok (hash-table-p result))
        (when (gethash "url" result)
          (ok (search "03_a" (gethash "url" result))
              "URL should use zero-padded chapter number 03_a.htm"))))))

(deftest clhs-lookup-brief-trims-symbol-content
  (testing "brief mode returns shorter content than non-brief for symbol pages"
    (with-clhs-or-skip
      (let ((brief (clhs-lookup "loop" :include-content t :brief t))
            (full (clhs-lookup "loop" :include-content t :brief nil)))
        (cond
          ((not (and (string= (gethash "source" brief) "local")
                     (string= (gethash "source" full) "local")))
           (rove:skip "local CLHS not installed"))
          (t
           (let* ((brief-vec (gethash "content" brief))
                  (full-vec (gethash "content" full))
                  (brief-text
                   (when (and (vectorp brief-vec) (plusp (length brief-vec)))
                     (gethash "text" (aref brief-vec 0))))
                  (full-text
                   (when (and (vectorp full-vec) (plusp (length full-vec)))
                     (gethash "text" (aref full-vec 0)))))
             (ok (and brief-text full-text)
                 "content text was extracted for both brief and full")
             (when (and brief-text full-text)
               (ok (< (length brief-text) (length full-text))
                   "brief content is shorter than full content")
               (ok (null (search "Description:" brief-text))
                   "brief content stops before the Description section")))))))))

(deftest clhs-lookup-brief-caps-section-pages
  (testing "brief mode caps section page content to +brief-max-chars+"
    (with-clhs-or-skip
      (let ((result (clhs-lookup "22.3" :include-content t :brief t)))
        (cond
          ((not (string= (gethash "source" result) "local"))
           (rove:skip "local CLHS not installed"))
          (t
           (let* ((content-vec (gethash "content" result))
                  (text
                   (when (and (vectorp content-vec) (plusp (length content-vec)))
                     (gethash "text" (aref content-vec 0)))))
             (ok text "section page content text was extracted")
             (when text
               (ok (<= (length text) cl-mcp/src/clhs::+brief-max-chars+)
                   "section page content is capped to +brief-max-chars+")))))))))

;;; ---------------------------------------------------------------------------
;;; Names with several entries
;;; ---------------------------------------------------------------------------

(defmacro with-local-hyperspec (&body body)
  "Run BODY when the HyperSpec pages are installed; otherwise skip."
  `(with-clhs-or-skip
     (if (equal "local" (gethash "source" (clhs-lookup "car" :include-content nil)))
         (progn ,@body)
         (rove:skip "local CLHS not installed"))))

(defun %text (result)
  "Return the content text of RESULT, or NIL."
  (let ((content (gethash "content" result)))
    (when (and (vectorp content) (plusp (length content)))
      (gethash "text" (aref content 0)))))

(defun %lookup-error (query &rest arguments)
  "Return the message of the error that looking up QUERY signals, or NIL."
  (handler-case (progn (apply #'clhs-lookup query arguments) nil)
    (error (condition) (princ-to-string condition))))

(defun %ambiguous-names ()
  "Return the names whose symbol map entry is a page that only lists links."
  (loop for name being the hash-keys of (cl-mcp/src/clhs::%get-symbol-map)
          using (hash-value path)
        when (search "/a_" path) collect name))

(deftest clhs-lookup-ambiguous-name-returns-the-operator-page
  (with-local-hyperspec
    (let* ((result (clhs-lookup "setf"))
           (text (%text result)))
      (ok (string= "setf" (gethash "symbol" result)))
      (ok (string= "Macro" (gethash "entry" result)))
      (ok (search "m_setf_.htm" (gethash "url" result)))
      (ok (search "newvalue" text) "the text is the macro's page")
      (ok (search "query='setf (symbol)'" text) "the other entry can be asked for"))))

(deftest clhs-lookup-ambiguous-name-prefers-operators-over-types
  (with-local-hyperspec
    (loop for (name entry) in '(("list" "Function") ("error" "Function")
                                ("values" "Accessor") ("function" "Special Operator")
                                ("lambda" "Macro") ("*" "Function")
                                ("method-combination" "System Class")
                                ("nil" "Constant Variable"))
          do (ok (equal entry (gethash "entry" (clhs-lookup name :include-content nil)))
                 name))))

(deftest clhs-lookup-never-returns-a-page-of-links
  (with-local-hyperspec
    (let ((names (%ambiguous-names)))
      (ok (plusp (length names)))
      (dolist (name names)
        (ok (not (search "Please select which reference" (%text (clhs-lookup name))))
            name)))))

(deftest clhs-lookup-selects-one-entry-by-kind
  (with-local-hyperspec
    (dolist (query '("list (system class)" "LIST (System Class)" "list system class"))
      (let ((result (clhs-lookup query :include-content nil)))
        (ok (string= "list" (gethash "symbol" result)))
        (ok (search "t_list.htm" (gethash "url" result)) query)))))

(deftest clhs-lookup-every-offered-entry-can-be-looked-up
  (with-local-hyperspec
    (dolist (name (%ambiguous-names))
      (loop for query across (gethash "other_entries"
                                      (clhs-lookup name :include-content nil))
            do (ok (null (%lookup-error query)) query)))))

(deftest clhs-lookup-glossary-entry-starts-at-the-term
  (with-local-hyperspec
    (let ((text (%text (clhs-lookup "list (glossary entry)"))))
      (ok (eql 0 (search "list n. 1. a chain of conses" (string-left-trim '(#\Newline) text)))))))

(deftest clhs-lookup-brief-glossary-entry-starts-at-the-term
  (with-local-hyperspec
    (let ((text (%text (clhs-lookup "list (glossary entry)" :brief t))))
      (ok (eql 0 (search "list n. 1. a chain of conses" text)))
      (ok (<= (length text) cl-mcp/src/clhs::+brief-max-chars+)))))

;;; ---------------------------------------------------------------------------
;;; Long pages
;;; ---------------------------------------------------------------------------

(deftest clhs-lookup-says-where-a-long-page-was-cut
  (with-local-hyperspec
    (let* ((result (clhs-lookup "define-method-combination"))
           (next (gethash "next_offset" result))
           (text (%text result)))
      (ok (integerp next))
      (ok (search (format nil "offset=~D" next) text))
      (ok (cl-ppcre:scan "Examples: offset=\\d+" text)
          "headings past the cut are listed with their offsets"))))

(deftest clhs-lookup-short-page-has-no-cut-notice
  (with-local-hyperspec
    (let ((result (clhs-lookup "car")))
      (ok (null (nth-value 1 (gethash "next_offset" result))))
      (ok (not (search "offset=" (%text result)))))))

(deftest clhs-lookup-offsets-cover-the-whole-page
  (with-local-hyperspec
    (let* ((path (cl-mcp/src/clhs::%symbol-local-path "defstruct"))
           (whole (cl-mcp/src/clhs::%extract-text-from-html path))
           (pages (loop for offset = 0 then (gethash "next_offset" result)
                        for result = (clhs-lookup "defstruct" :offset offset)
                        for text = (%text result)
                        for notice = (search "[Showing characters" text :from-end t)
                        collect (string-right-trim '(#\Newline) (subseq text 0 notice))
                        while (gethash "next_offset" result))))
      (ok (> (length pages) 2))
      (ok (string= (remove #\Newline whole)
                   (remove #\Newline (format nil "~{~A~}" pages)))
          "nothing is lost or repeated between the pages"))))

(deftest clhs-lookup-offset-from-the-notice-starts-at-the-heading
  (with-local-hyperspec
    (let* ((text (%text (clhs-lookup "define-method-combination")))
           (offset (parse-integer
                    (aref (nth-value 1 (cl-ppcre:scan-to-strings
                                        "Examples: offset=(\\d+)" text))
                          0))))
      (ok (eql 0 (search "Examples:" (%text (clhs-lookup "define-method-combination"
                                                         :offset offset))))))))

(deftest clhs-lookup-rejects-an-offset-outside-the-page
  (with-local-hyperspec
    (ok (search "past the end" (%lookup-error "car" :offset 1000000)))
    (ok (search "offset" (%lookup-error "car" :offset -1)))))

(deftest clhs-lookup-offset-zero-is-the-same-as-no-offset
  ;; 0 is the documented default, so a client may send it on a first lookup.
  (with-local-hyperspec
    (dolist (query '("list" "list (glossary entry)" "format" "maximize" "~{" "22.3"))
      (ok (string= (%text (clhs-lookup query))
                   (%text (clhs-lookup query :offset 0)))
          query))))

(deftest clhs-lookup-brief-ignores-the-offset
  (with-local-hyperspec
    (dolist (query '("list" "list (glossary entry)" "format" "maximize"))
      (ok (string= (%text (clhs-lookup query :brief t))
                   (%text (clhs-lookup query :brief t :offset 100)))
          query))))

;;; ---------------------------------------------------------------------------
;;; Spellings that are not in the symbol map
;;; ---------------------------------------------------------------------------

(deftest clhs-lookup-ignores-package-prefix-and-quote
  (with-local-hyperspec
    (dolist (query '("cl:loop" "common-lisp:loop" "CL::LOOP" "'loop" "#'loop" " loop "))
      (ok (string= "loop" (gethash "symbol" (clhs-lookup query :include-content nil)))
          query))))

(deftest clhs-lookup-adds-missing-earmuffs
  (with-local-hyperspec
    (ok (string= "*print-pretty*"
                 (gethash "symbol" (clhs-lookup "print-pretty" :include-content nil))))))

(deftest clhs-lookup-rejects-an-empty-query
  (with-local-hyperspec
    (dolist (query '("" "  " "cl:" "'"))
      (ok (search "No HyperSpec entry" (%lookup-error query)) (prin1-to-string query)))))

(deftest clhs-lookup-cut-notice-lists-only-part-headings
  (with-local-hyperspec
    (let ((text (%text (clhs-lookup "defstruct"))))
      (ok (search "Examples: offset=" text))
      (ok (not (search "For example: offset=" text))))))

(deftest clhs-lookup-loop-keyword-returns-its-section
  (with-local-hyperspec
    (loop for (query section) in '(("maximize" "6.1.3") ("summing" "6.1.3")
                                   (":across" "6.1.2.1.5") ("thereis" "6.1.4")
                                   ("of" "6.1.2.1.6"))
          for result = (clhs-lookup query)
          do (ok (equal section (gethash "section" result)) query)
             (ok (search "LOOP keyword" (%text result)) query))
    (ok (equal "count" (gethash "symbol" (clhs-lookup "count" :include-content nil)))
        "a standard symbol wins over the keyword")))

(deftest clhs-lookup-colon-makes-any-loop-keyword-a-keyword
  ;; Every keyword in the syntax of the macro LOOP.  Those that are also standard
  ;; symbols (COUNT, WHEN) return the symbol's page without the colon.
  (with-local-hyperspec
    (dolist (keyword '("named" "with" "and" "=" "initially" "finally" "do" "doing" "return"
                       "collect" "collecting" "append" "appending" "nconc" "nconcing" "into"
                       "count" "counting" "sum" "summing" "maximize" "maximizing" "minimize"
                       "minimizing" "if" "when" "unless" "else" "end" "it" "while" "until"
                       "repeat" "always" "never" "thereis" "for" "as" "from" "upfrom" "downfrom"
                       "to" "upto" "downto" "below" "above" "by" "in" "on" "then" "across"
                       "being" "each" "the" "of" "using" "hash-key" "hash-keys" "hash-value"
                       "hash-values" "symbol" "symbols" "present-symbol" "present-symbols"
                       "external-symbol" "external-symbols" "of-type"))
      (let ((result (ignore-errors (clhs-lookup (format nil ":~A" keyword) :brief t))))
        (ok (and result (search "is a LOOP keyword" (%text result))) keyword)))
    (loop for (query section) in '((":count" "6.1.3") (":append" "6.1.3") (":when" "6.1.6")
                                   (":return" "6.1.5") (":=" "6.1.2.1.4"))
          for result = (ignore-errors (clhs-lookup query :include-content nil))
          do (ok (and result (equal section (gethash "section" result))) query))))

(deftest clhs-loop-keyword-sections-mention-their-keywords
  (with-local-hyperspec
    (loop for (section . keywords) in cl-mcp/src/clhs::*loop-keyword-sections*
          for text = (cl-mcp/src/clhs::%extract-text-from-html
                      (cl-mcp/src/clhs::%section-local-path section))
          do (dolist (keyword keywords)
               (ok (cl-ppcre:scan (format nil "(?i)(?<![\\w-])~A(?![\\w-])" keyword) text)
                   (format nil "~A in ~A" keyword section))))))

(deftest clhs-lookup-format-directive-returns-its-section
  (with-local-hyperspec
    (loop for (query section) in '(("~A" "22.3.4.1") ("~a" "22.3.4.1") ("~:*" "22.3.7.1")
                                   ("~{~}" "22.3.7.4") ("~5,'0d" "22.3.2.2")
                                   ("~v,'*A" "22.3.4.1") ("~%" "22.3.1.2")
                                   ("~~" "22.3.1.5") ("~<" "22.3.6.2")
                                   ("~<~:>" "22.3.5.2"))
          do (ok (equal section (gethash "section" (clhs-lookup query :include-content nil)))
                 query))))

(deftest clhs-lookup-tells-justification-from-a-logical-block
  ;; Only the directive that closes the first ~< decides between the two.
  (with-local-hyperspec
    (loop for (query section) in '(("~<~A~:>" "22.3.5.2") ("~<~A~:@>" "22.3.5.2")
                                   ("~<~A~@:>" "22.3.5.2") ("~<~<a~>~:>" "22.3.5.2")
                                   ("~:>" "22.3.5.2")
                                   ("~<~A~>" "22.3.6.2") ("~10<foo~~:>~>" "22.3.6.2")
                                   ("~<~A~> ~<~A~:>" "22.3.6.2") ("~<~<a~:>~>" "22.3.6.2")
                                   ("~<a~':>" "22.3.6.2")
                                   ;; A function's name may hold any character but a slash.
                                   ("~<~/pr~>/~:>" "22.3.5.2") ("~<~/a~</~:>" "22.3.5.2")
                                   ("~<~/a~:>/~>" "22.3.6.2")
                                   ("~> ~:>" "22.3.6.3"))
          do (ok (equal section (gethash "section" (clhs-lookup query :include-content nil)))
                 query))))

(deftest clhs-lookup-accepts-the-name-of-the-newline-directive
  (with-local-hyperspec
    (dolist (query (list "~Newline" "~newline" "~@Newline" (format nil "~~~%")))
      (ok (equal "22.3.9.3" (ignore-errors
                             (gethash "section" (clhs-lookup query :include-content nil))))
          (prin1-to-string query)))))

(deftest clhs-format-directive-sections-cover-chapter-22-3
  ;; The section headings are the check on the hand-written table.
  (with-local-hyperspec
    (let ((table (mapcar #'cdr cl-mcp/src/clhs::*format-directive-sections*))
          (headings (loop for (number . title) in (cl-mcp/src/clhs::%section-titles)
                          when (eql 0 (search "Tilde " title)) collect number)))
      ;; Logical blocks share ~< with justification and are chosen by the closing ~:>.
      (ok (null (set-exclusive-or table (remove "22.3.5.2" headings :test #'string=)
                                  :test #'string=))))))

(deftest clhs-lookup-unknown-format-directive-points-to-the-chapter
  (with-local-hyperspec
    (ok (search "22.3" (%lookup-error "~Q")))))

(deftest clhs-lookup-format-page-opens-with-the-directive-table
  (with-local-hyperspec
    (let* ((text (%text (clhs-lookup "format")))
           (page (search "Function FORMAT" text)))
      (dolist (row '("~{ 22.3.7.4 Iteration" "~^ 22.3.9.2 Escape Upward"
                     "~A 22.3.4.1 Aesthetic" "~Newline 22.3.9.3 Ignored Newline"
                     "~:> 22.3.5.2 Logical Block"))
        (let ((at (search row text)))
          (ok (and at page (< at page)) row)))
      (ok page "the page itself follows"))))

(deftest clhs-lookup-format-table-rows-can-be-looked-up
  ;; Each row's directive, used as a query, must give the section the row names.
  (with-local-hyperspec
    (let ((rows 0))
      (cl-ppcre:do-register-groups (directive section)
          ("(?m)^(~\\S+) (22\\.3\\.\\d+\\.\\d+) \\S" (%text (clhs-lookup "format")))
        (incf rows)
        (ok (equal section (gethash "section" (clhs-lookup directive :include-content nil)))
            directive))
      (ok (= rows (1+ (length cl-mcp/src/clhs::*format-directive-sections*)))
          "every directive has a row, and ~:> has its own"))))

(deftest clhs-lookup-directive-table-is-only-on-the-format-page
  (with-local-hyperspec
    (ok (search "~{ 22.3.7.4" (%text (clhs-lookup "cl:format" :brief t)))
        "a brief lookup has it too")
    (ok (not (search "~{ 22.3.7.4" (%text (clhs-lookup "format" :offset 100))))
        "reading on does not repeat it")
    (ok (not (search "~{ 22.3.7.4" (%text (clhs-lookup "formatter")))))))

;;; ---------------------------------------------------------------------------
;;; Suggestions
;;; ---------------------------------------------------------------------------

(deftest clhs-lookup-suggests-near-names
  (with-local-hyperspec
    (loop for (query name) in '(("defmethod-combination" "define-method-combination")
                                ("method combination" "method-combination")
                                ("define-method-combination examples"
                                 "define-method-combination")
                                ("setf expand" "setf")
                                ("mutliple-value-bind" "multiple-value-bind"))
          do (ok (search (format nil "'~A'" name) (%lookup-error query)) query))))

(deftest clhs-lookup-suggests-sections-by-title
  (with-local-hyperspec
    (ok (search "12.1.4.1" (%lookup-error "Rule of Float and Rational Contagion")))))

(deftest clhs-lookup-says-nothing-about-names-that-resemble-none
  (with-local-hyperspec
    (ok (not (search "Did you mean" (%lookup-error "qqxxzzyyqq"))))))

(deftest clhs-lookup-missing-section-lists-the-nearest-ones
  (with-local-hyperspec
    (let* ((result (clhs-lookup "22.3.3.3.1"))
           (text (%text result)))
      (ok (gethash "isError" result))
      (ok (search "22.3.3.3 Tilde G" text)))
    (let ((text (%text (clhs-lookup "6.1.99"))))
      (ok (search "6.1.3 Value Accumulation Clauses" text)
          "the subsections of the nearest parent are listed"))))

(deftest clhs-lookup-malformed-section-numbers-are-not-found
  (with-local-hyperspec
    (dolist (query '("22..3" "22.0" "22.3.99999999" "0" "99"))
      (ok (gethash "isError" (clhs-lookup query)) query))))

(deftest clhs-lookup-malformed-section-number-names-its-real-parent
  (with-local-hyperspec
    (loop for (query parent child)
            in '(("22..3" "section: 22 Printer" "22.3 Formatted Output")
                 ("22.3..1" "section: 22.3 Formatted Output" "22.3.1 FORMAT Basic Output")
                 ("A..1" "section: A Appendix" "A.1 Removed Language Features"))
          for text = (handler-case (%text (clhs-lookup query))
                       (error (condition) (princ-to-string condition)))
          do (ok (search parent text) (format nil "~A has parent ~A" query parent))
             (ok (search child text) (format nil "~A lists ~A" query child)))))

(deftest clhs-lookup-section-number-may-end-with-a-dot
  ;; Chapter headings are printed so: "22. Printer", "A. Appendix".
  (with-local-hyperspec
    (loop for (query section) in '(("22." "22") ("22.3." "22.3") ("A." "A"))
          do (ok (equal section (ignore-errors
                                 (gethash "section" (clhs-lookup query :include-content nil))))
                 query))))

(deftest clhs-lookup-every-section-number-can-be-looked-up
  ;; Suggestions and results print these numbers, so each must work as a query.
  (with-local-hyperspec
    (let ((numbers (mapcar #'car (cl-mcp/src/clhs::%section-titles))))
      (ok (< 700 (length numbers)))
      (ok (null (remove-if (lambda (number)
                             (equal number
                                    (ignore-errors
                                     (gethash "section" (clhs-lookup number
                                                                     :include-content nil)))))
                           numbers))
          "no number is refused")
      (ok (equal "A" (ignore-errors (gethash "section" (clhs-lookup "a" :include-content nil))))
          "the appendix letter may be in lower case"))))

;;; ---------------------------------------------------------------------------
;;; Appendix A, whose pages are the files 27_*.htm
;;; ---------------------------------------------------------------------------

(deftest clhs-lookup-reaches-the-appendix-by-file-number
  (with-local-hyperspec
    (loop for (query heading) in '(("27" "A. Appendix")
                                   ("27.1" "A.1 Removed Language Features")
                                   ("27.1.3" "A.1.3 Removed Operators"))
          for result = (clhs-lookup query)
          do (ok (not (gethash "isError" result)) query)
             (ok (search heading (%text result)) heading))))

(deftest clhs-lookup-reaches-the-appendix-by-its-own-number
  (with-local-hyperspec
    (loop for (query section) in '(("A.1" "A.1") ("A.1.3" "A.1.3") ("a.1.3" "A.1.3"))
          for result = (clhs-lookup query)
          do (ok (equal section (gethash "section" result)) query)
             (ok (search (format nil "Section ~A" section) (%text result)) query))))

(deftest clhs-lookup-missing-appendix-section-lists-the-nearest-ones
  (with-local-hyperspec
    (dolist (query '("A.1.99" "27.1.99"))
      (let ((result (clhs-lookup query)))
        (ok (gethash "isError" result) query)
        (ok (search "A.1.3 Removed Operators" (%text result)) query)))
    (ok (gethash "isError" (clhs-lookup "A.0")))
    (ok (gethash "isError" (clhs-lookup "28")))))

(deftest clhs-lookup-suggests-appendix-sections-by-title
  (with-local-hyperspec
    (ok (search "A.1.7" (%lookup-error "Packages No Longer Required")))))
