;;;; tests/utils/sanitize-test.lisp

(defpackage #:cl-mcp/tests/utils/sanitize-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/utils/sanitize
                #:sanitize-for-json
                #:sanitize-error-message
                #:sanitize-condition-text
                #:transport-safe-json)
  (:import-from #:bordeaux-threads)
  (:import-from #:yason))

(in-package #:cl-mcp/tests/utils/sanitize-test)

(deftest sanitize-for-json-nil-returns-nil
  (ok (null (sanitize-for-json nil))))

(deftest sanitize-for-json-clean-string-passes-through
  (ok (string= "hello world" (sanitize-for-json "hello world"))))

(deftest sanitize-for-json-preserves-supplementary-characters
  (let ((text (map 'string #'code-char '(#x10000 #x1f600 #x10ffff))))
    (ok (eq text (sanitize-for-json text))
        "supplementary characters alone take the clean-string path")
    (ok (string= text (sanitize-for-json (format nil "~C~A~C" (code-char 0) text (code-char 127))))
        "filtering adjacent controls preserves every supplementary character")))

(deftest sanitize-for-json-strips-control-chars
  (let ((bel (code-char 7))
        (bs (code-char 8))
        (nul (code-char 0)))
    (ok (string= "abc"
                  (sanitize-for-json
                   (format nil "a~Cb~Cc" bel bs))))
    (ok (string= "start"
                  (sanitize-for-json
                   (format nil "~Cstart" nul))))))

(deftest sanitize-for-json-preserves-whitespace
  (ok (string= (format nil "a~Cb~Cc" #\Tab #\Newline #\Return)
               (sanitize-for-json
                (format nil "a~Cb~Cc" #\Tab #\Newline #\Return)))))

(deftest sanitize-for-json-strips-del
  (ok (string= "ab"
               (sanitize-for-json
                (format nil "a~Cb" (code-char 127))))))

(deftest sanitize-for-json-strips-ansi-escape-sequences
  (let ((esc (code-char 27)))
    (ok (string= "red text"
                  (sanitize-for-json
                   (format nil "~C[31mred text~C[0m" esc esc))))
    (ok (string= "bold"
                  (sanitize-for-json
                   (format nil "~C[1mbold~C[22m" esc esc))))))

(deftest sanitize-for-json-mixed-content
  (let ((esc (code-char 27))
        (bel (code-char 7))
        (del (code-char 127)))
    ;; ANSI escape stripped, BEL stripped, DEL stripped, newline preserved
    (ok (string= (format nil "hello world~C" #\Newline)
                  (sanitize-for-json
                   (format nil "~C[31mhello~C world~C~C" esc bel del #\Newline))))
    (ok (string= (format nil "hello world~C" #\Newline)
                  (sanitize-for-json
                   (format nil "hello world~C" #\Newline))))))

(deftest sanitize-for-json-strips-csi-with-tilde-terminator
  (testing "CSI sequences ending with ~ (e.g. bracketed paste) are fully stripped"
    (let ((esc (code-char 27)))
      ;; ESC[200~ is bracketed paste mode start
      (ok (string= "pasted text"
                    (sanitize-for-json
                     (format nil "~C[200~~pasted text~C[201~~" esc esc))))
      ;; ESC[2~ is Insert key
      (ok (string= "after"
                    (sanitize-for-json
                     (format nil "~C[2~~after" esc))))
      ;; ESC[1;5C is Ctrl+Right (C is alpha, was already handled)
      (ok (string= "word"
                    (sanitize-for-json
                     (format nil "~C[1;5Cword" esc)))))))

(deftest sanitize-for-json-empty-string
  (ok (string= "" (sanitize-for-json ""))))

(deftest sanitize-for-json-preserves-non-ascii-after-csi
  (testing "Non-ASCII characters after partial CSI sequences are preserved"
    (let ((esc (code-char 27)))
      ;; Japanese text after a CSI sequence should survive
      (ok (string= "hello world"
                    (sanitize-for-json
                     (format nil "~C[31mhello~C[0m world" esc esc))))
      ;; Standalone non-ASCII text is never consumed
      (ok (string= "日本語テスト"
                    (sanitize-for-json "日本語テスト")))
      ;; Non-ASCII immediately after ESC[ should not be consumed as CSI parameter
      (ok (search "日本語"
                  (sanitize-for-json
                   (format nil "~C[日本語text" esc)))))))

(deftest sanitize-for-json-handles-non-string-input
  (testing "Integer input is converted to its string representation"
    (ok (string= "42" (sanitize-for-json 42))))
  (testing "Symbol input is converted to its string representation"
    (ok (stringp (sanitize-for-json :hello))))
  (testing "Float input is converted to its string representation"
    (ok (stringp (sanitize-for-json 3.14)))))

(deftest sanitize-for-json-strips-osc-sequence
  (testing "OSC sequence (ESC ] ... BEL) is fully stripped"
    (let ((esc (code-char 27))
          (bel (code-char 7)))
      (ok (string= "before after"
                    (sanitize-for-json
                     (format nil "before~C]0;window title~C after" esc bel))))))
  (testing "OSC sequence terminated by ST (ESC \\) is fully stripped"
    (let ((esc (code-char 27)))
      (ok (string= "before after"
                    (sanitize-for-json
                     (format nil "before~C]0;title~C\\ after" esc esc)))))))

(deftest sanitize-for-json-strips-ss3-sequence
  (testing "SS3 sequence (ESC O) is stripped as 2-byte sequence"
    (let ((esc (code-char 27)))
      ;; ESC O P is F1 key in SS3 mode
      (ok (string= "P after"
                    (sanitize-for-json
                     (format nil "~COP after" esc))))
      ;; ESC N is SS2
      (ok (string= "x after"
                    (sanitize-for-json
                     (format nil "~CNx after" esc)))))))

(deftest sanitize-for-json-strips-dcs-sequence
  (testing "DCS sequence (ESC P ... ST) is fully stripped"
    (let ((esc (code-char 27)))
      (ok (string= "before after"
                    (sanitize-for-json
                     (format nil "before~CP1$r0m~C\\ after" esc esc)))))))

(deftest sanitize-for-json-preserves-non-ascii-after-esc
  (testing "Non-ASCII byte after bare ESC is preserved"
    (let ((esc (code-char 27)))
      ;; ESC followed by a non-ASCII char — ESC is stripped, char preserved
      (ok (search "日本語"
                  (sanitize-for-json
                   (format nil "~C日本語" esc)))))))

(deftest sanitize-for-json-strips-bare-esc-at-end
  (testing "Bare ESC at end of string is stripped"
    (let ((esc (code-char 27)))
      (ok (string= "text" (sanitize-for-json (format nil "text~C" esc)))))))

(deftest sanitize-for-json-handles-unterminated-sequences
  (testing "Unterminated OSC consumes to end of string"
    (let ((esc (code-char 27)))
      (ok (string= "before"
                    (sanitize-for-json
                     (format nil "before~C]0;title with no terminator" esc))))))
  (testing "Unterminated DCS consumes to end of string"
    (let ((esc (code-char 27)))
      (ok (string= "before"
                    (sanitize-for-json
                     (format nil "before~CPunterminated dcs" esc)))))))

(deftest sanitize-for-json-fast-path-returns-same-object
  (testing "clean string returns the exact same string object (eq), not a copy"
    ;; M-7 fix: fast-path pre-scans for problematic characters.
    ;; If none found, returns the original string without allocation.
    (let ((s "hello world"))
      (ok (eq s (sanitize-for-json s))
          "clean string should return same object via eq"))
    (let ((s (format nil "line one~%line two~%")))
      (ok (eq s (sanitize-for-json s))
          "string with newlines only should return same object"))
    (let ((s (format nil "tab~Chere" #\Tab)))
      (ok (eq s (sanitize-for-json s))
          "string with tabs only should return same object")))
  (testing "string with control chars does NOT return same object"
    (let ((s (format nil "has~Cbell" (code-char 7))))
      (ok (not (eq s (sanitize-for-json s)))
          "string with BEL should be sanitized (new allocation)"))))

(deftest sanitize-error-message-shows-pathname
  (testing "pathname literals are unwrapped to show the actual path"
    (ok (string= "The file /tmp/no-such-file does not exist"
                 (sanitize-error-message
                  "The file #P\"/tmp/no-such-file\" does not exist"))
        "pathname literal should be replaced with the path string, not <path>"))
  (testing "multiple pathname literals are all unwrapped"
    (let ((msg (sanitize-error-message "copied #P\"/a\" to #P\"/b\" failed")))
      (ok (search "/a" msg) "first path shown")
      (ok (search "/b" msg) "second path shown")
      (ok (not (search "#P" msg)) "no residual #P prefix"))))

(deftest sanitize-error-message-truncates-at-500
  (testing "one below, at and one above the 500-character limit"
    (let ((below (make-string 499 :initial-element #\a))
          (at (make-string 500 :initial-element #\a))
          (above (make-string 501 :initial-element #\a)))
      (ok (string= below (sanitize-error-message below)) "499 characters are kept")
      (ok (string= at (sanitize-error-message at)) "500 characters are kept")
      (let ((result (sanitize-error-message above)))
        (ok (= 500 (length result)) "501 characters become 500")
        (ok (string= (subseq above 0 497) (subseq result 0 497)) "the first 497 survive")
        (ok (string= "..." (subseq result 497)) "and an ellipsis ends it")))))

(deftest sanitize-error-message-normalizes-noise
  (testing "whitespace runs collapse to one space and the ends are trimmed"
    (ok (string= "a b c"
                 (sanitize-error-message
                  (format nil "  a ~C b~%~C c  " #\Tab #\Return)))))
  (testing "an object representation goes, and the space around it collapses"
    (ok (string= "boom here"
                 (sanitize-error-message
                  "boom #<SB-SYS:FD-STREAM for \"file /x\" {1001}> here"))))
  (testing "a Stream: section goes, with everything after it"
    (ok (string= "failed"
                 (sanitize-error-message
                  (format nil "failed Stream: #<SB-SYS:FD-STREAM {1}>~%  more"))))))

(deftest sanitize-error-message-removes-complete-printed-objects
  (testing "the matching outer delimiter ends a nested printed object"
    (ok (string= "x y" (sanitize-error-message "x #<A #<B {1}> {2}> y")))
    (ok (string= "a>b" (sanitize-error-message "a#<A #<B #<C>>>#<D>>b"))))
  (testing "delimiters inside printed strings and quoted symbol names stay inside"
    (ok (string= "x y" (sanitize-error-message "x #<THREAD \"a>b\" {1}> y")))
    (ok (string= "x y" (sanitize-error-message "x #<RESOURCE #P\"a>b\" {1}> y")))
    (ok (string= "x y" (sanitize-error-message "x #<FUNCTION |A\\|B>C| {1}> y")))
    (ok (string= "left right"
                 (sanitize-error-message "left #<A \"a\\\"#<b>\\\\\" {1}> right"))))
  (testing "adjacent complete Lisp fields can introduce another object or quoted field"
    (dolist (field '("\"field\"" "#P\"a\"" "|field|" "#\\\"" "#\\|" "#\\\\" "#\\Newline"))
      (dolist (next '("\"a>b\"" "#<READTABLE {2}>"))
        (ok (string= "left right"
                     (sanitize-error-message (format nil "left #<PAIR ~A~A {1}> right"
                                                     field next)))))))
  (testing "a printed character does not open a string or close an object"
    (ok (string= "left right" (sanitize-error-message "left #<A #\\\" #\\> {1}> right"))))
  (testing "a short object cannot borrow a later object's identity"
    (ok (string= "left keep right"
                 (sanitize-error-message
                  "left #<THREAD \"normal\" FINISHED values: 42> keep #<READTABLE {1}> right")))
    (ok (string= "left keep > right"
                 (sanitize-error-message "left #<A (unfinished> keep #<READTABLE {1}> > right"))))
  (testing "outside text and incomplete printed forms stay visible"
    (ok (string= "keep > #<unfinished"
                 (sanitize-error-message "#<DONE> keep > #<unfinished")))
    (ok (string= "keep #<unfinished tail"
                 (sanitize-error-message "keep #<unfinished #<DONE> tail")))))

(deftest sanitize-error-message-handles-long-runs-of-short-objects
  #+sbcl
  (testing "each header is inspected locally in a diagnostic containing many objects"
    (let ((message (with-output-to-string (out)
                     (write-string "left " out)
                     (dotimes (i 16000) (write-string "#<A>#<THREAD \"worker\" RUNNING>" out))
                     (write-string " right" out))))
      (ok (handler-case
              (sb-ext:with-timeout 5 (string= "left right" (sanitize-error-message message)))
            (sb-ext:timeout () nil))
          "a long run of short objects is removed within five seconds"))))

(defclass |A\|B| () ()
  (:documentation "A class whose name SBCL prints verbatim with PRINC."))

(defclass sanitize-arg->result () ()
  (:documentation "A class with an angle bracket in its printed type name."))

(deftest sanitize-error-message-keeps-text-around-sbcl-names
  #+sbcl
  (testing "waitqueue names are printed verbatim, including apparent Lisp syntax"
    (dolist (name '("A|B" "A\"B" "A#<B" "|unfinished" "a name > here"
                    "A>B" "A>B#<C" "A>private #<B"))
      (let ((queue (sb-thread:make-waitqueue :name name)))
        (ok (string= "left keep| > right"
                     (sanitize-error-message (format nil "left ~A keep| > right" queue)))))))
  #+sbcl
  (testing "a thread's returned function can have a delimiter in its name"
    (dolist (thunk (list (lambda () #'>) (lambda () #'string>)
                         (lambda () (values #'string> 12)) (lambda () (list #'string>))
                         (lambda () 'string>) (lambda () :arg->result)
                         (lambda () (values 'string> 12)) (lambda () (list #'string> 'string>))
                         (lambda () (compile nil '(lambda (x->y) x->y)))))
      (let ((thread (sb-thread:make-thread thunk :name "normal")))
        (unwind-protect
             (progn
               (sb-thread:join-thread thread)
               (ok (string= "left right"
                            (sanitize-error-message (format nil "left ~A right" thread)))))
          (when (sb-thread:thread-alive-p thread)
            (ignore-errors (sb-thread:terminate-thread thread)))
          (sb-thread:join-thread thread :default nil)))))
  (testing "a raw class name and adjacent printed values keep the separating text"
    (ok (string= "left keep| > right"
                 (sanitize-error-message
                  (format nil "left ~A keep| > right" (make-instance '|A\|B|)))))
    (ok (string= "left right"
                 (sanitize-error-message
                  (format nil "left ~A right" (make-instance 'sanitize-arg->result)))))
    (ok (string= "left ,keep, right"
                 (sanitize-error-message
                   (format nil "left ~S,keep,~S right" #'car (copy-readtable nil))))))
  (testing "angle brackets inside a function name and after a printed object"
    (dolist (name '("COMMON-LISP:>" "COMMON-LISP:>="))
      (ok (string= "left right"
                   (sanitize-error-message (format nil "left #<FUNCTION ~A> right" name)))))
    (ok (string= "left right"
                 (sanitize-error-message "left #<FUNCTION #:NUMBER->TEXT {1}> right")))
    (ok (string= "left bar> right"
                 (sanitize-error-message "left #<FUNCTION FOO>bar> right")))
    (ok (string= "left > right"
                 (sanitize-error-message "left #<FUNCTION STRING>> right")))))

(deftest sanitize-for-json-strips-escape-sequence-cut-at-end
  (testing "a CSI sequence cut off by the end of the input leaves no fragment"
    (let ((esc (code-char 27)))
      (ok (string= "keep" (sanitize-for-json (format nil "keep~C[31" esc))))
      (ok (string= "keep" (sanitize-for-json (format nil "keep~C[" esc)))))))

(define-condition circular-report-error (error)
  ((object :initarg :object :reader circular-report-object))
  (:report (lambda (condition stream)
             (format stream "cannot use ~S" (circular-report-object condition))))
  (:documentation "An error whose report prints an object it was given."))

(deftest sanitize-condition-text-bounds-a-circular-report
  (testing "a report holding a circular object comes back instead of looping"
    ;; Its car and its cdr are both itself: bounding the level and the length
    ;; alone still leaves 50^8 elements to print.
    (let ((object (list 1 2))
          (result nil)
          (thread nil))
      (setf (cddr object) (cons object object))
      (unwind-protect
           (progn
             (setf thread (bordeaux-threads:make-thread
                           (lambda ()
                             (setf result
                                   (sanitize-condition-text
                                    (make-condition 'circular-report-error
                                                    :object object))))
                           :name "sanitize-test-circular-report"))
             (loop repeat 200
                   while (bordeaux-threads:thread-alive-p thread)
                   do (sleep 0.01d0)))
        ;; A hang must fail the test, not leave a thread looping behind it.
        (when (and thread (bordeaux-threads:thread-alive-p thread))
          (ignore-errors (bordeaux-threads:destroy-thread thread))))
      (ok (stringp result) "answered")
      (ok (and (stringp result) (search "cannot use #1=(1 2 #1# . #1#)" result))
          (format nil "the report is kept, cut short: ~A" result)))))

(defun %raw-controls ()
  "Every character below U+0020 but tab, newline and return, in order."
  (coerce (loop for code below #x20
                unless (member code '(9 10 13)) collect (code-char code))
          'string))

(deftest transport-safe-json-escapes-raw-control-characters
  ;; Raw input on purpose: this is what yason 0.7.x writes, so the rewrite is
  ;; exercised whatever yason the test image has.
  (testing "every control character but tab, newline and return becomes \\u00XX"
    (let ((out (transport-safe-json (format nil "\"~A\"" (%raw-controls)))))
      (ok (notany (lambda (c) (< (char-code c) #x20)) out))
      (ok (search "\\u0000" out))
      (ok (search "\\u001F" out))))
  (testing "the escaped text parses back to the same characters"
    (let ((raw (%raw-controls)))
      (ok (string= raw (yason:parse (transport-safe-json (format nil "\"~A\"" raw)))))))
  (testing "tab, newline and return are left as they are"
    (let ((text (format nil "{~C\"a\":~C1~C}" #\Tab #\Newline #\Return)))
      (ok (string= text (transport-safe-json text))))))

(deftest transport-safe-json-replaces-lone-surrogates
  (testing "a lone surrogate becomes U+FFFD"
    (ok (string= (format nil "\"a~Cb\"" (code-char #xFFFD))
                 (transport-safe-json (format nil "\"a~Cb\"" (code-char #xDC00)))))))

(deftest transport-safe-json-replaces-escaped-lone-surrogates
  ;; Raw input on purpose: yason writes a lone surrogate as an escape since
  ;; 2026-12, so the rewrite is exercised whatever yason the test image has.
  (let ((replacement (string (code-char #xFFFD))))
    (flet ((check (expected text)
             (let ((out (transport-safe-json text)))
               (ok (string= expected out) (format nil "~A gives ~A" text out)))))
      (testing "either half alone becomes U+FFFD, in either case of the digits"
        (check (format nil "\"a~Ab\"" replacement) "\"a\\uD800b\"")
        (check (format nil "\"a~Ab\"" replacement) "\"a\\udfffb\"")
        (check (format nil "\"~A\"" replacement) "\"\\uDC00\""))
      (testing "a pair is left alone, and only the half beside it is replaced"
        (check "\"\\uD83D\\uDE00\"" "\"\\uD83D\\uDE00\"")
        (check (format nil "\"~A\\uD83D\\uDE00~A\"" replacement replacement)
               "\"\\uD800\\uD83D\\uDE00\\uDE00\"")
        (check (format nil "\"~A~A\"" replacement replacement) "\"\\uDE00\\uD83D\""))
      (testing "an escaped backslash before the same letters is text, not an escape"
        (check "\"\\\\uD800\"" "\"\\\\uD800\"")
        (check (format nil "\"\\\\~A\"" replacement) "\"\\\\\\uD800\""))
      (testing "other escapes, and one cut short, are left alone"
        (check "\"\\n\\u0041\\\"\\uD7FF\\uE000\"" "\"\\n\\u0041\\\"\\uD7FF\\uE000\"")
        (check "\"\\uD8" "\"\\uD8")
        (check "\"\\" "\"\\"))
      (testing "raw and escaped ones in one text are all replaced"
        (check (format nil "\"~A~A\\u0001\"" replacement replacement)
               (format nil "\"~C\\uDC00~C\"" (code-char #xD800) (code-char 1)))))))

(deftest transport-safe-json-returns-clean-text-itself
  (testing "text with nothing to rewrite is returned as the same object"
    (let ((text "{\"a\":\"b\\u0000c\"}"))
      (ok (eq text (transport-safe-json text))))))
