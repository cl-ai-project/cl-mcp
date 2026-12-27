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
  (testing "a Stream: section goes, with everything after it"
    (ok (string= "failed"
                 (sanitize-error-message
                  (format nil "failed Stream: #<SB-SYS:FD-STREAM {1}>~%  more"))))))

(defgeneric sanitize-test-area (shape)
  (:documentation "A generic function without methods, for its error message."))

(defclass sanitize-test-account () ()
  (:documentation "A class whose instances print as #<SANITIZE-TEST-ACCOUNT {...}>."))

(deftest sanitize-error-message-keeps-printed-objects
  (testing "a printed object says what the error is about, so it stays, identity included"
    (dolist (message '("The value #<ACCOUNT {1001}> is not of type NUMBER"
                       "#<ACCOUNT {1001}> is not a subclass of #<STANDARD-CLASS ACCOUNT>"
                       "x #<A #<B {1}> {2}> y"
                       "keep #<unfinished tail"))
      (ok (string= message (sanitize-error-message message)))))
  (testing "a #<...> that is part of a name is not touched either"
    (ok (string= "Symbol \"a#<b>c\" not found in package \"X\""
                 (sanitize-error-message "Symbol \"a#<b>c\" not found in package \"X\"")))
    (ok (string= "file /tmp/a#<b>.lisp missing"
                 (sanitize-error-message "file #P\"/tmp/a#<b>.lisp\" missing"))))
  (testing "a real report still names its function and its argument"
    (let* ((account (make-instance 'sanitize-test-account))
           (message (handler-case (sanitize-test-area account)
                      (error (e) (sanitize-error-message e)))))
      (ok (search "SANITIZE-TEST-AREA" message) message)
      ;; The report prints its argument with ~S, so the package matters.
      (ok (search (prin1-to-string account) message) message)))
  (testing "a printed object counts toward the 500 characters and can be cut by them"
    (let ((start (make-string 480 :initial-element #\a)))
      (ok (string= (format nil "~A #<ACCOUNT {1001}..." start)
                   (sanitize-error-message (format nil "~A #<ACCOUNT {1001}> end" start)))))))

(defclass config ()
  ((value :initarg :value :reader config-value))
  (:documentation "An application object whose printer writes all it holds."))

(defmethod print-object ((object config) stream)
  (print-unreadable-object (object stream :type t :identity t)
    (format stream "owner=~A" (config-value object))))

(defstruct route
  "A structure with SBCL's own printer. FROM and TO are the two ends of the route,
of any type: a test puts in them what the printer is to write."
  from to)

(defstruct price
  "A structure that prints as text for people under ~A. AMOUNT is an integer, in dollars."
  amount)

(defmethod print-object ((object price) stream)
  (if *print-escape*
      (print-unreadable-object (object stream :type t)
        (prin1 (price-amount object) stream))
      (format stream "$~D" (price-amount object))))

(defclass chatty ()
  ((writes :initform 0 :accessor chatty-writes
           :documentation "How many times the printer wrote."))
  (:documentation "An object whose printer writes 500,000 characters when nothing stops it."))

(defmethod print-object ((object chatty) stream)
  (dotimes (i 100000)
    (incf (chatty-writes object))
    (write-string "more " stream)))

(defclass silent-node ()
  ((next :initarg :next :accessor node-next
         :documentation "Another node, or the node itself."))
  (:documentation "A node whose printer prints the next one before it writes anything."))

(defmethod print-object ((object silent-node) stream)
  (prin1 (node-next object) stream)
  (write-string ">" stream))

(defgeneric route-length (route)
  (:documentation "A generic function whose method an error can name.")
  (:method ((route route)) 1))

(define-condition filled-stream-error (stream-error) ()
  (:documentation "A stream error with a filled report: a line can break before the stream.")
  (:report (lambda (condition stream)
             (format stream "~@<~A ended on ~S too early~:@>"
                     (make-string 60 :initial-element #\w)
                     (stream-error-stream condition)))))

(defun report-with (control &rest arguments)
  "Return what SANITIZE-ERROR-MESSAGE makes of an error reporting ARGUMENTS, with the
symbols of this file unqualified whatever package the test is run from."
  (let ((*package* (find-package '#:cl-mcp/tests/utils/sanitize-test)))
    (sanitize-error-message (make-condition 'simple-error :format-control control
                                                          :format-arguments arguments))))

(deftest sanitize-error-message-keeps-short-objects
  (testing "an object that prints briefly keeps what it says about itself"
    (let ((text (report-with "bad ~S" (make-instance 'config :value "alice"))))
      (ok (search "owner=alice" text) text))
    (let ((text (report-with "no way along ~S" (make-route :from 1 :to 2))))
      (ok (search ":FROM 1 :TO 2" text) text))
    (let ((text (report-with "bad method ~S"
                             (find-method #'route-length nil (list (find-class 'route))))))
      (ok (search "ROUTE-LENGTH" text) text))
    (let ((text (report-with "cannot compile ~S" (asdf:find-system "cl-mcp"))))
      (ok (search "\"cl-mcp\"" text) text)))
  (testing "a comma in a backquoted form is not shown as SBCL's structure for it"
    (ok (string= "bad form `(A ,B)" (report-with "bad form ~S" '`(a ,b)))))
  (testing "~A and ~S keep their difference"
    (ok (string= "$5 is over the limit"
                 (report-with "~A is over the limit" (make-price :amount 5))))
    (let ((text (report-with "~S is over the limit" (make-price :amount 5))))
      (ok (search "PRICE 5>" text) text)))
  (testing "what a report prints twice is written out twice"
    (let ((file (copy-seq "config.lisp"))
          (route (make-route :from 1 :to 2)))
      (ok (string= "Cannot rename config.lisp to config.lisp"
                   (report-with "Cannot rename ~A to ~A" file file)))
      (ok (null (search "#1" (report-with "~S is not ~S" route route))))))
  (testing "a type error names the value it is about"
    (let ((condition (make-condition 'type-error :datum (make-instance 'config :value "alice")
                                                 :expected-type 'number)))
      (dolist (render (list #'sanitize-error-message #'sanitize-condition-text))
        (let ((text (let ((*print-pretty* nil)) (funcall render condition))))
          (ok (search "owner=alice" text) text)
          (ok (search "NUMBER" text) text))))))

(define-condition self-reporting-error (error) ()
  (:documentation "An error whose report is its own report, and nothing else.")
  (:report (lambda (condition stream)
             (princ condition stream))))

(deftest sanitize-error-message-ends-whatever-the-session-printer
  (flet ((message (condition)
           ;; A failure here is the end of the stack, or no end at all.
           (handler-case (sb-ext:with-timeout 10 (sanitize-error-message condition))
             ((or storage-condition sb-ext:timeout) (e) (string (type-of e))))))
    (testing "a session's right margin does not decide whether a circular list ends"
      (let ((list (list 1 2))
            (*print-right-margin* most-positive-fixnum))
        (setf (cddr list) list)
        (let ((text (message (make-condition 'simple-error :format-control "bad ~S: cause"
                                                           :format-arguments (list list)))))
          (ok (search "#1=(1 2" text) text)
          (ok (search ": cause" text) text))))
    (testing "a report that prints only itself ends"
      (let ((text (message (make-condition 'self-reporting-error))))
        (ok (search "SELF-REPORTING-ERROR" text) text)))))

(defclass buffering-holder ()
  ((value :initarg :value :reader holder-value
          :documentation "What the holder prints.")
   (render :initarg :render :reader holder-render
           :documentation "A function of the value that returns its text."))
  (:documentation "An object whose printer has the text of what it holds made first."))

(defmethod print-object ((object buffering-holder) stream)
  (print-unreadable-object (object stream :type t)
    (write-string (funcall (holder-render object) (holder-value object)) stream)))

(deftest sanitize-error-message-ends-however-a-report-buffers
  (let ((tail (list 1 2))
        (head (list nil))
        (vector (vector 1 nil))
        (quoted (list 'quote nil))
        (bindings (list 'let (list (list 'a 1)) 'b))
        ;; Each makes the whole text before the report writes any of it, so no limit
        ;; on the report's output can end it.
        (renders (list (lambda (object) (format nil "~20S" object))
                       (lambda (object) (format nil "~20A" object))
                       (lambda (object) (format nil "~20<~S~>" object))
                       ;; This lifts the bounds on level and length as well.
                       (lambda (object) (format nil "~@W" object)))))
    (setf (cddr tail) tail
          (car head) head
          (cdr head) head
          (aref vector 1) vector
          (second quoted) quoted
          (cdr (second bindings)) (second bindings))
    (flet ((message (render object)
             (let ((condition (make-condition
                               'simple-error
                               :format-control (lambda (stream)
                                                 (format stream "bad ~A: cause"
                                                         (funcall render object))))))
               (handler-case (sb-ext:with-timeout 10 (sanitize-condition-text condition))
                 ((or storage-condition sb-ext:timeout) (e) (string (type-of e)))))))
      (testing "a circular object ends"
        (dolist (render renders)
          (dolist (object (list tail head vector quoted bindings))
            (let ((text (message render object)))
              (ok (search "#1=" text) text)
              (ok (search ": cause" text) text)))))
      (testing "so does one in an object's own printer, even without the pretty printer"
        (dolist (render (cons (lambda (object)
                                (write-to-string object :pretty nil :length nil :level nil))
                              renders))
          (dolist (object (list tail head vector quoted bindings))
            (let ((text (message #'prin1-to-string
                                 (make-instance 'buffering-holder :value object
                                                                  :render render))))
              (ok (search "BUFFERING-HOLDER" text) text)
              (ok (search ": cause" text) text))))))))

(deftest sanitize-condition-text-prints-a-logical-block-as-any-report
  (flet ((message (control &rest arguments)
           (handler-case
               (sb-ext:with-timeout 10
                 (sanitize-condition-text (make-condition 'simple-error
                                                          :format-control control
                                                          :format-arguments arguments)))
             ((or storage-condition sb-ext:timeout) (e) (string (type-of e))))))
    (testing "a circular argument ends wherever the block has it"
      (let ((knot (list nil))
            (ring (loop for i below 60 collect i))
            (nested (list 'top)))
        (setf (car knot) knot
              (cdr knot) knot
              (cdr (last ring)) ring
              (cdr nested) (list (let ((deep nested))
                                   (loop repeat 10 do (setf deep (list 'in deep)))
                                   deep)))
        (let ((text (message "~@<Invalid options: ~{~S~^, ~}~:@>"
                             (append (loop for i below 55 collect i) (list knot)))))
          (ok (search "54, #1=(#1# . #1#)" text) text))
        (dolist (object (list knot ring nested))
          (dolist (control '("~@<bad ~@W: cause~:>" "~@<bad ~S: cause~:@>"
                             "~@<bad ~20S: cause~:@>"))
            (let ((text (message control object)))
              ;; The bounds on level and length can end it before a label does.
              (ok (eql 0 (search "bad " text)) text)
              (ok (search "cause" text) text))))
        (testing "or if the block does not have it"
          (let ((text (message (lambda (stream)
                                 (pprint-logical-block (stream (list "x"))
                                   (format stream "bad ~S: ~S" (pprint-pop) knot))))))
            (ok (string= "bad \"x\": #1=(#1# . #1#)" text) text)))
        (testing "or if the report turns the pretty printer off"
          (let ((text (message (lambda (stream)
                                 (let ((*print-pretty* nil))
                                   (format stream "bad ~S" knot))))))
            (ok (search "bad ((((" text) text)))))
    (testing "each argument is printed on its own"
      (let ((condition (make-condition 'type-error :datum 5 :expected-type 'string))
            (name (copy-seq "enble")))
        (dolist (control '("~@<Unexpected error ~S: ~A~:@>" "Unexpected error ~S: ~A"))
          (dolist (text (list (message control condition condition)
                              (message "Pool error: ~A"
                                       (make-condition 'simple-error
                                                       :format-control control
                                                       :format-arguments
                                                       (list condition condition)))))
            (ok (search ": The value 5 is not of type STRING" text) text)
            (ok (null (search "#1" text)) text)))
        (ok (string= "Unknown \"enble\"; did you mean enble?"
                     (message "~@<Unknown ~S; did you mean ~A?~:@>" name name)))
        (let ((text (message "~@<In ~S: unknown option ~S~:@>"
                             (make-route :from name
                                         :to (make-string 300 :initial-element #\x))
                             name)))
          (ok (search "unknown option \"enble\"" text) text))))
    (testing "conditions that report one another end"
      (let* ((arguments (list nil))
             (inner (make-condition 'simple-error :format-control "inner ~A"
                                                  :format-arguments arguments)))
        (setf (first arguments) (make-condition 'simple-error
                                                :format-control "outer ~A"
                                                :format-arguments (list inner)))
        (let ((text (message "~A" inner)))
          (ok (search "inner outer #<" text) text)))
      (let ((condition (make-condition 'simple-error :format-control "the cause")))
        (loop repeat 20000
              do (setf condition (make-condition 'simple-error
                                                 :format-control "x ~A"
                                                 :format-arguments (list condition))))
        (let ((text (message "~A" condition)))
          (ok (search "x x #<" text) text))))))

(defvar *links-printed* 0
  "How many times the printer of LINK has been called.")

(defclass link ()
  ((next :initarg :next :reader link-next
         :documentation "The next link, or NIL."))
  (:documentation "A link of a chain that prints the whole rest of the chain."))

(defmethod print-object ((object link) stream)
  (incf *links-printed*)
  (format stream "(link . ~S)" (link-next object)))

(defclass block-writer () ()
  (:documentation "An object whose printer goes on without end in a logical block."))

(defmethod print-object ((object block-writer) stream)
  (pprint-logical-block (stream nil)
    (loop (write-string "more " stream))))

(deftest sanitize-error-message-prints-each-argument-on-its-own
  (testing "one printed with ~S and ~A reads right in both places"
    (let* ((condition (make-condition 'type-error :datum 5 :expected-type 'string))
           (text (report-with "Unexpected error ~S: ~A" condition condition))
           (name (copy-seq "enble")))
      (ok (search "TYPE-ERROR" text) text)
      (ok (search ": The value 5 is not of type STRING" text) text)
      (ok (string= "Unknown \"enble\"; did you mean enble?"
                   (report-with "Unknown ~S; did you mean ~A?" name name)))))
  (testing "circle notation labels only what one argument repeats"
    (let* ((part (list 1 2))
           (both (list part part)))
      (ok (string= "(1 2) and (1 2)" (report-with "~S and ~S" part part)))
      (ok (string= "(#1=(1 2) #1#), (1 2)" (report-with "~S, ~S" both part)))))
  (testing "a value a summarized object was first to print is written out"
    (let* ((name (copy-seq "enble"))
           (long (make-route :from name :to (make-string 300 :initial-element #\x)))
           (ring (list 1)))
      (setf (cdr ring) ring)
      (let ((text (report-with "In ~S: unknown option ~S of ~S" long name ring)))
        (ok (search "unknown option \"enble\" of #1=(1 . #1#)" text) text))))
  (testing "sharing that would double the text at every level ends soon"
    (let ((object (list 1)))
      (loop repeat 40 do (setf object (list object object)))
      (let ((text (handler-case (sb-ext:with-timeout 5 (report-with "bad ~S: cause" object))
                    (sb-ext:timeout () "timeout"))))
        (ok (search "bad (" text) text))))
  (testing "text that looks like a label is left alone"
    (let ((part (list 1 2)))
      (ok (string= "see #1# and #1=x: (1 2) (1 2)"
                   (report-with "see ~A: ~S ~S" "#1# and #1=x" part part))))))

(deftest sanitize-error-message-survives-a-long-chain
  (testing "objects that print one another by the thousand do not use up the stack"
    (let ((chain nil))
      (loop repeat 20000 do (setf chain (make-instance 'link :next chain)))
      (dolist (render (list #'sanitize-error-message #'sanitize-condition-text))
        (let ((text (progn
                      (setf *links-printed* 0)
                      (funcall render (make-condition 'simple-error
                                                      :format-control "bad ~S: cause"
                                                      :format-arguments (list chain))))))
          ;; Running out of stack can end the process, so it must not come to that.
          (ok (< *links-printed* 1000) (format nil "~D links printed" *links-printed*))
          (ok (search "LINK {" text) text)
          (ok (search ": cause" text) text)))))
  (testing "a short chain prints whole"
    (ok (string= "bad (link . (link . NIL)): cause"
                 (report-with "bad ~S: cause"
                              (make-instance 'link :next (make-instance 'link :next nil)))))))

(deftest sanitize-error-message-ignores-the-right-margin
  (testing "line breaks do not make a short object long"
    (let* ((route (make-route :from (loop for i from 100 below 120 collect i) :to 1))
           (texts (loop for margin in (list nil 20 200 most-positive-fixnum)
                        collect (let ((*print-right-margin* margin))
                                  (report-with "no way along ~S: cause" route)))))
      (ok (search "118 119" (first texts)) (first texts))
      (ok (every (lambda (text) (string= text (first texts))) texts))))
  (testing "a printer that goes on in a logical block is stopped"
    (let ((text (handler-case
                    (sb-ext:with-timeout 10
                      (let ((*print-right-margin* most-positive-fixnum))
                        (report-with "bad ~S: cause" (make-instance 'block-writer))))
                  (sb-ext:timeout () "timeout"))))
      (ok (search "BLOCK-WRITER" text) text)
      (ok (search ": cause" text) text))))

(deftest sanitize-condition-text-takes-long-blank-text
  (testing "looking for the Stream: section does not rescan blank text"
    (flet ((message (condition)
             (handler-case (sb-ext:with-timeout 5 (sanitize-condition-text condition))
               (sb-ext:timeout () :timed-out))))
      (dolist (character '(#\Newline #\Space))
        (ok (equal "reader failure"
                   (message (make-condition 'simple-error
                                            :format-control "reader ~A failure"
                                            :format-arguments
                                            (list (make-string 20000
                                                               :initial-element character)))))))
      (ok (stringp (message (make-condition 'filled-stream-error
                                            :stream (make-string-input-stream
                                                     (make-string 20000
                                                                  :initial-element #\Space)))))))))

(deftest sanitize-error-message-ignores-the-line-limit
  (testing "the session's *PRINT-LINES* does not cut a report short"
    (let ((condition (make-condition 'type-error :datum 1 :expected-type 'string))
          (*print-lines* 1))
      (dolist (pretty '(nil t))
        (let ((*print-pretty* pretty))
          (ok (string= "The value 1 is not of type STRING"
                       (sanitize-error-message condition)))))
      (let ((text (report-with "~S: ~A" (make-string 600 :initial-element #\x) "cause")))
        (ok (= 500 (length text)) text)))))

(deftest sanitize-error-message-drops-only-the-reader-stream-section
  (testing "an object that says Stream: about itself keeps it, and the cause"
    (dolist (value '("Stream:results" "Stream: #<OUT {1}>"))
      (let ((text (report-with "Invalid ~S: unknown option"
                               (make-instance 'config :value value))))
        (ok (search (concatenate 'string "owner=" value) text) text)
        (ok (search "unknown option" text) text))))
  (testing "so does text"
    (ok (string= "UpStream: closed" (sanitize-error-message "UpStream: closed"))))
  (testing "SBCL's own section goes, for a string and for a file alike"
    (dolist (render (list #'sanitize-error-message #'sanitize-condition-text))
      (let ((text (handler-case (read-from-string "nopkg-601::x")
                    (error (e) (funcall render e)))))
        (ok (string= "Package NOPKG-601 does not exist." text) text)))
    (uiop:with-temporary-file (:stream out :pathname path :direction :output)
      (write-string "(a #<b>" out)
      :close-stream
      (let ((text (with-open-file (in path)
                    (handler-case (read in)
                      (error (e) (sanitize-condition-text e))))))
        (ok (search "illegal sharp macro character" text) text)
        (ok (null (search "Stream:" text)) text)))))

(deftest sanitize-condition-text-finds-the-stream-across-a-line-break
  (let ((text (let ((*print-right-margin* 70))
                (sanitize-condition-text
                 (make-condition 'filled-stream-error
                                 :stream (make-string-input-stream "x"))))))
    (ok (null (search "STRING-INPUT-STREAM" text)) text)
    (ok (search "ended too early" text) text)))

(deftest sanitize-error-message-summarizes-long-objects
  (let ((long (make-instance 'config :value (make-string 700 :initial-element #\x))))
    (testing "a long object gives way to the cause, nested in a list as well"
      (let ((text (report-with "Invalid ~A in ~S: unknown option 'enble'" long (list long))))
        (ok (search "CONFIG" text) text)
        (ok (null (search "owner=" text)) text)
        (ok (search "unknown option 'enble'" text) text)
        (ok (<= (length text) 500))))
    (testing "a short object beside it is kept"
      (let ((text (report-with "~S: ~S" long (make-route :from 1 :to 2))))
        (ok (search ":FROM 1 :TO 2" text) text)))
    (testing "a value the long object holds is written out where the report repeats it"
      (let* ((option (copy-seq "enble"))
             (route (make-route :from (make-string 200 :initial-element #\x) :to option))
             (text (report-with "Invalid ~S: unknown option ~S" route option)))
        (ok (search "unknown option \"enble\"" text) text)))
    (testing "the session printer outside the report is unchanged"
      (ok (search "owner=" (prin1-to-string long)))))
  (testing "a printer that goes on, or signals, leaves the type and the cause"
    (let* ((chatty (make-instance 'chatty))
           (text (report-with "Invalid ~S: unknown option" chatty)))
      (ok (search "CHATTY" text) text)
      (ok (search "unknown option" text) text)
      (ok (< (chatty-writes chatty) 1000) "and is stopped soon after the limit"))
    (let ((text (report-with "Invalid ~S: unknown option" (make-instance 'config))))
      (ok (search "CONFIG" text) text)
      (ok (search "unknown option" text) text)))
  (testing "circular objects end, whatever their printer does"
    (let ((route (make-route :from 1))
          (cons (list nil))
          (node (make-instance 'silent-node)))
      (setf (route-to route) route
            (car cons) cons
            (cdr cons) cons
            (node-next node) node)
      (loop for (object name) in `((,route "ROUTE") (,(make-route :from cons) "ROUTE")
                                   (,node "#1=#1#>") (,cons "#1="))
            for text = (report-with "Invalid ~S: unknown option" object)
            do (ok (search name text) text)
               (ok (search "unknown option" text) text)))))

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

(deftest sanitize-condition-text-leaves-out-the-string-stream
  (flet ((reader-text (source)
           (handler-case (with-input-from-string (in source) (read in))
             (error (e) (sanitize-condition-text e)))))
    (testing "a reader error on a string says what was wrong, not which stream"
      (ok (string= "unexpected end of input" (reader-text "(a")))
      (ok (string= "unexpected end of file after reading a colon" (reader-text "foo::")))
      (ok (string= "unexpected end of file after escape" (reader-text "#\\")))
      (let ((text (reader-text "1/0")))
        (ok (search "failed to build ratio" text) text)
        (ok (null (search "STRING-INPUT-STREAM" text))))
      ;; A stream cannot be printed readably; asking for that must not signal.
      (ok (string= "unexpected end of file after reading a colon"
                   (let ((*print-readably* t)) (reader-text "foo::"))))
      ;; A stream still alive when the report is printed prints another way.
      (let ((in (make-string-input-stream "foo::")))
        (ok (string= "unexpected end of file after reading a colon"
                     (handler-case (read in)
                       (error (e) (sanitize-condition-text e))))))))
  (testing "a stream on a file names the file, so it stays"
    (uiop:with-temporary-file (:pathname path :stream out)
      (write-string "foo::" out)
      (finish-output out)
      (let ((text (handler-case (with-open-file (in path) (read in))
                    (error (e) (sanitize-condition-text e)))))
        (ok (search (uiop:native-namestring path) text) text)
        (ok (search "after reading a colon" text)))))
  (testing "an object that is not a stream stays"
    (let ((account (make-instance 'sanitize-test-account)))
      (ok (search (prin1-to-string account)
                  (handler-case (sanitize-test-area account)
                    (error (e) (sanitize-condition-text e))))))))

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
