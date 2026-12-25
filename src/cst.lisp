;;;; src/cst.lisp

(defpackage #:cl-mcp/src/cst
  (:use #:cl)
  (:import-from #:cl-mcp/src/source-lexer #:mask-script-header)
  (:import-from #:cl-mcp/src/source-document
                #:make-source-document #:document-nodes #:document-read-error
                #:line-number-at #:make-source-span #:wrapper-name-p)
  (:import-from #:eclector.parse-result
                #:make-expression-result
                #:make-skipped-input-result)
  (:import-from #:cl-mcp/src/package-context
                #:call-with-file-package-context
                #:call-with-package-context)
  (:import-from #:cl-mcp/src/utils/lenient-read
                #:call-with-lenient-packages #:with-source-package-recovery)
  (:import-from #:cl-mcp/src/source-reader
                #:read-time-evaluation-p
                #:source-featurep
                #:source-parse-client
                #:source-read
                #:source-readtable)
  (:import-from #:cl-mcp/src/utils/nesting
                #:check-lisp-nesting
                #:lisp-too-deep-p)
  ;; Load the real macro before reading source that refers to it.
  (:import-from #:named-readtables #:in-readtable)
  (:export #:cst-node
           #:cst-node-kind
           #:cst-node-value
           #:cst-node-children
           #:cst-node-start
           #:cst-node-end
           #:cst-node-start-line
           #:cst-node-end-line
           #:parse-top-level-forms
           #:parse-source-document
           #:source-form-child
           #:source-form-body
           #:node-span
           #:wrapper-definitions
           #:text-reached-in-readtable
           #:unterminated-source
           #:stray-right-parenthesis
           #:readtable-unavailable
           #:readtable-unavailable-designator
           #:readtable-unavailable-origin
           #:*standard-readtable*
           ;; Exported for lisp-edit-form's content check, which reads with
           ;; the CL reader and needs the same structural stray-) evidence.
           #:%skip-whitespace-and-comments
           ;; Exported for cl-mcp/src/lisp-macroexpand, which has to answer
           ;; the same question this file answers while parsing: which
           ;; IN-PACKAGE is in effect at a given point in the file.
           #:%in-package-form-p
           #:%in-readtable-form-p
           ;; Exported for lisp-edit-form, which checks a content's own
           ;; feature expressions by the grammar the parse holds a file to.
           #:%feature-expression-problem))

(in-package #:cl-mcp/src/cst)

(defstruct cst-node
  kind
  value
  children
  (start 0 :type fixnum)
  (end 0 :type fixnum)
  (start-line 1 :type fixnum)
  (end-line 1 :type fixnum))

(declaim (type (simple-array fixnum (*)) *line-table*))
(defvar *line-table* (make-array 1 :element-type 'fixnum :initial-element 0))

(defvar *standard-readtable* (copy-readtable nil)
  "A pristine standard readtable, the reference that a file's active readtable
is compared against (by macro function) to decide whether ; #| ) and
whitespace still mean what the structural checks assume. Never modified.")

(defun %pos->line (pos)
  (line-number-at *line-table* pos))

(defun source-form-child (node)
  "Return the child carrying NODE's value at its end, if one exists.
The end distinguishes a conditional's body from an equal feature expression."
  (find-if (lambda (child)
             (and (eq (cst-node-kind child) :expr)
                  (= (cst-node-end node) (cst-node-end child))
                  (eq (cst-node-value node) (cst-node-value child))))
           (cst-node-children node)))

(defun source-form-body (node)
  "Follow active reader conditionals to the form under their prefixes."
  (loop for child = (source-form-child node)
        while child do (setf node child))
  node)

(defun node-span (node &key body)
  "Return NODE's exact source range. BODY selects the form under active prefixes."
  (let ((target (if body (source-form-body node) node)))
    (make-source-span :start (cst-node-start target) :end (cst-node-end target)
                      :start-line (cst-node-start-line target)
                      :end-line (cst-node-end-line target))))

(defun wrapper-definitions (node)
  "Return direct definition candidates inside an active wrapper, in source order.
Each child keeps its own feature prefixes. A skipped or opaque node contributes none."
  (flet ((head (node)
           (when (and (typep node 'cst-node) (eq (cst-node-kind node) :expr))
             (let ((value (cst-node-value node)))
               (and (consp value) (symbolp (car value)) (symbol-name (car value)))))))
    (let ((wrapper (head node)))
      (when (and wrapper (wrapper-name-p wrapper))
        (loop for child in (cst-node-children (source-form-body node))
              for name = (head child)
              when (and name (consp (cdr (cst-node-value child))) (not (wrapper-name-p name)))
                collect child)))))

(defun %in-readtable-form-p (form)
  "Return FORM's IN-READTABLE designator, or NIL if it is not a declaration.
A second value identifies a literal NIL reset to the standard readtable.
Unloaded source can name the macro through a temporary symbol."
  (and (consp form)
       (let ((head (car form)))
         (and (symbolp head)
              (string= (symbol-name head) "IN-READTABLE")
              (or (eq head 'in-readtable) (not (fboundp head)))
              (consp (cdr form))
              (let ((designator (second form)))
                (values (or designator :standard) (null designator)))))))

(defun text-reached-in-readtable (text)
  "Return the designator of the first IN-READTABLE form reached by reading
TEXT's top-level forms in order with the standard readtable, or NIL when none
is reached before the first form that fails to read. This is the evidence
PARSE-TOP-LEVEL-FORMS switches readtables on (%IN-READTABLE-FORM-P), for a
text that may be broken: only a top-level form counts (a quoted
'(in-readtable ...) is data), comments anywhere are whitespace, the word in a
string or comment is not a form, and a declaration after the point where the
reader stops is never reached. Until an IN-READTABLE is reached the text is
standard syntax by definition, so the standard reader is the right one.

A literal NIL designator is returned as :STANDARD. To tell a readtable that
keeps standard syntax from one that changes it, use
%NONSTANDARD-READTABLE-P, as lisp-edit-form does, and treat a designator that
does not resolve as nonstandard. A designator written as an unqualified,
non-keyword symbol is read into the scratch package below, which is deleted,
so it does not resolve.

*READ-EVAL* is off and unknown package prefixes are read leniently. The forms
are read into a temporary package that is deleted afterwards, so no symbol is
left behind; any read error ends the scan with NIL, and so does text nested
too deeply to read safely (LISP-TOO-DEEP-P)."
  (when (lisp-too-deep-p text)
    (return-from text-reached-in-readtable nil))
  (let ((scratch (make-package (string (gensym "CL-MCP-IN-READTABLE-PROBE-")) :use '())))
    (unwind-protect
         (let ((*readtable* (copy-readtable *standard-readtable*))
               (*read-eval* nil)
               (*package* scratch))
           (handler-case
               (call-with-lenient-packages
                (lambda ()
                  (with-input-from-string (stream text)
                    (loop for form = (source-read stream nil stream)
                          until (eq form stream)
                          thereis (%in-readtable-form-p form)))))
             (error () nil)))
      (delete-package scratch))))

(defun %in-package-form-p (form)
  "Return the package designator string if FORM is an IN-PACKAGE form, NIL otherwise."
  (and (consp form)
       (let ((head (car form)))
         (and (symbolp head)
              (string= (symbol-name head) "IN-PACKAGE")
              (consp (cdr form))
              (let ((designator (second form)))
                (cond ((stringp designator) designator)
                      ((symbolp designator) (symbol-name designator))
                      (t nil)))))))

(defun %try-switch-readtable (designator)
  "Try to get the named readtable for DESIGNATOR.
Returns the readtable if found, NIL if it is not registered in this image.

This file depends on named-readtables, so NIL means \"not registered\" and
nothing else.  It used to also mean \"the library is not loaded\", and the two
cannot be told apart after the fact: CALL-WITH-LENIENT-PACKAGES answers a
qualified named-readtables:in-readtable with a temporary stub package, so
FIND-PACKAGE succeeds on a name nothing registered."
  (let ((pkg (or (find-package :named-readtables)
                 (find-package :editor-hints.named-readtables))))
    (when pkg
      (let ((find-fn (find-symbol "FIND-READTABLE" pkg)))
        (when (and find-fn (fboundp find-fn))
          (funcall find-fn designator))))))

(defun %skip-whitespace-and-comments (stream readtable)
  "Advance STREAM past whitespace, line comments and (nested) block comments,
so the next character is the start of a form, a stray delimiter, or end of
input. Only comment syntax that READTABLE still defines the standard way is
skipped: when READTABLE redefines ; or #| (compared by macro function against
a standard readtable) the scan stops there and leaves the character to READ.
A lone # that does not open a block comment is left in place.
Returns NIL normally, or an UNTERMINATED-SOURCE condition when input ended
inside a block comment: that is a delimiter-class failure the caller must
report, not a successfully skipped comment. For a string stream, a second
value then identifies the opening #| by its position in the stream."
  (let* ((standard *standard-readtable*)
         (line-comment-p (eq (get-macro-character #\; readtable)
                             (get-macro-character #\; standard)))
         (block-comment-p (eq (ignore-errors (get-dispatch-macro-character #\# #\| readtable))
                              (get-dispatch-macro-character #\# #\| standard))))
    (loop
      (let ((ch (peek-char nil stream nil :eof)))
        (cond
          ((and (characterp ch)
                (member ch '(#\Space #\Tab #\Newline #\Return #\Page))
                ;; A readtable may turn a whitespace character into a macro
                ;; character (indentation-sensitive readers); then READ owns it.
                (null (get-macro-character ch readtable)))
           (read-char stream))
          ((and line-comment-p (eql ch #\;))
           ;; Consume up to, not including, the terminating newline: if the
           ;; readtable makes Newline a macro character, READ must see it.
           (loop for c = (peek-char nil stream nil :eof)
                 until (or (eq c :eof) (char= c #\Newline))
                 do (read-char stream)))
          ((and block-comment-p (eql ch #\#))
           (read-char stream)
           (if (eql (peek-char nil stream nil :eof) #\|)
               (progn
                 (read-char stream)
                 ;; Nested block comment: track depth until the matching |#.
                 (let ((depth 1)
                       (opener (and (typep stream 'string-stream)
                                    (- (file-position stream) 2))))
                   (loop for c = (read-char stream nil :eof)
                         until (eq c :eof)
                         do (cond
                              ((and (char= c #\|)
                                    (eql (peek-char nil stream nil :eof) #\#))
                               (read-char stream)
                               (when (zerop (decf depth)) (return)))
                              ((and (char= c #\#)
                                    (eql (peek-char nil stream nil :eof) #\|))
                               (read-char stream)
                               (incf depth))))
                   (when (plusp depth)
                     (return
                       (values (make-condition
                                'unterminated-source
                                :stream stream
                                :message (format nil "Reader error: end of input inside a #| ~
block comment (~D level~:P still open). Close it with |#." depth))
                               opener)))))
               (progn (unread-char #\# stream) (return nil))))
          (t (return nil)))))))

(defun %classify-cl-read-error (condition stream text start-pos standard-close-p)
  "Return CONDITION, or a STRAY-RIGHT-PARENTHESIS when READ failed on an
unmatched \")\" while STANDARD-CLOSE-P (\")\" still terminates lists in the
active readtable). This catches a stray \")\" that the structural pre-check
could not see because a whitespace-like reader macro returning no values
consumed the text before it within the same READ call. The evidence uses the
active readtable itself, not standard syntax: the text READ consumed since
START-POS must end in \")\", and everything before that \")\" must read as no
object at all under *READTABLE* (only whitespace and value-less macros).
A macro such as #S(...) that reads a balanced list and then signals stops
right after \")\" too, but the text before that \")\" does not read cleanly
to its end, so it keeps its own error. End-of-file conditions are left
alone: they already classify as delimiter failures."
  (let ((pos (file-position stream)))
    (flet ((nothing-before-close-p ()
             (handler-case
                 (with-input-from-string (s text :start start-pos :end (1- pos))
                   (loop (when (eq (read s nil :eof) :eof) (return t))))
               (error () nil))))
      (if (and standard-close-p
               (not (typep condition 'end-of-file))
               (integerp pos)
               (< start-pos pos (1+ (length text)))
               (char= (char text (1- pos)) #\))
               (nothing-before-close-p))
          (make-condition
           'stray-right-parenthesis
           :stream stream
           :message (format nil "Unmatched closing parenthesis character ). ~
Remove the extra \")\" (lisp-check-parens reports its line and column)."))
          condition))))

(defun %feature-expression-problem (expression &optional (depth 0))
  "Return why EXPRESSION, a feature expression as read, breaks the grammar of
CLHS 24.1.2.1 -- a symbol, or a proper list headed by AND, OR or NOT, NOT with
exactly one argument, whose arguments are feature expressions in turn -- or NIL
when it keeps it.  Operators are compared by name, so :NOT and a NOT read in
another package both count, as readers accept both.  Nothing is evaluated: a
condition false in this process is as valid as a true one.  Shared by the
CL-reader pass (%PASS-FEATURE-CONDITIONALS), which reports a file's malformed
expression as SBCL's reader does, and lisp-edit-form, which refuses content
carrying one."
  (cond
    ((> depth 64) "it is nested too deeply")
    ((symbolp expression) nil)
    ;; #. in a feature expression: SOURCE-FEATUREP decides it without
    ;; evaluating it.
    ((read-time-evaluation-p expression) nil)
    ((not (and (consp expression) (ignore-errors (list-length expression))))
     ;; Not a proper list: it may be circular, as #+#1=(and . #1#) reads.
     (let ((*print-circle* t))
       (format nil "~S is neither a symbol nor a proper list" expression)))
    ((not (and (symbolp (first expression))
               (member (symbol-name (first expression)) '("AND" "OR" "NOT")
                       :test #'string=)))
     ;; By name: its package may be a reader's scratch one, deleted by now.
     (format nil "~A is not AND, OR or NOT"
             (let ((operator (first expression)))
               (if (symbolp operator)
                   (symbol-name operator)
                   (let ((*print-circle* t)) (prin1-to-string operator))))))
    ((and (string= (symbol-name (first expression)) "NOT")
          (/= 1 (length (rest expression))))
     "NOT takes exactly one feature expression")
    (t (some (lambda (argument) (%feature-expression-problem argument (1+ depth)))
             (rest expression)))))

(defun %standard-feature-dispatch-p (readtable)
  "True when READTABLE reads #+ and #- as the standard readtable does."
  (flet ((same-p (sub-char)
           (eq (ignore-errors (get-dispatch-macro-character #\# sub-char readtable))
               (get-dispatch-macro-character #\# sub-char *standard-readtable*))))
    (and (same-p #\+) (same-p #\-))))

(defun %read-cl-form (stream eof-error-p eof-value)
  "Read at the current position with package restarts still in scope."
  (with-source-package-recovery
    (read-preserving-whitespace stream eof-error-p eof-value)))

(defun %pass-feature-conditionals (stream readtable)
  "Read the #+/#- feature expressions STREAM is at, as the standard reader does
-- in the KEYWORD package, held to the grammar of CLHS 24.1.2.1 and evaluated
against this process's *FEATURES* -- and return how the form they guard reads:

  NIL                      STREAM is at no #+ or #-; nothing was read.
  :ACTIVE                  every expression holds; STREAM is left at the form.
  (values :SKIPPED REASON) one does not: the form it guards was read with
                           *READ-SUPPRESS* on, as the reader skips it, and
                           REASON is (:SHARPSIGN-PLUS . EXPRESSION) or
                           (:SHARPSIGN-MINUS . EXPRESSION), as the Eclector
                           pass records a skipped form.
  (values :ERROR CONDITION) the text could not be read that way: a malformed
                           expression, or the input ended before a form.

READ itself consumes a false #+ and its form without a trace, so without this
the CL-reader pass (a READTABLE argument, or after an IN-READTABLE) returned no
node for the skipped form and started the next form's span at its #: a replace
of that form overwrote both.  READTABLE must read #+ and #- the standard way
(%STANDARD-FEATURE-DISPATCH-P)."
  (flet ((no-form ()
           (values :error
                   (make-condition 'unterminated-source
                                   :stream stream
                                   :message (concatenate
                                             'string
                                             "Reader error: end of input after a #+ or #- "
                                             "feature expression, with no form after it.")))))
    (let ((passed nil))
      (loop
        (unless (eql (peek-char nil stream nil :eof) #\#)
          (return))
        (read-char stream)
        (let ((sign (peek-char nil stream nil :eof)))
          (unless (member sign '(#\+ #\-))
            (unread-char #\# stream)
            (return))
          (read-char stream)
          (let* ((expression (handler-case (let ((*package* (find-package "KEYWORD"))
                                                 (*read-suppress* nil))
                                             (%read-cl-form stream t nil))
                               (error (e) (return-from %pass-feature-conditionals
                                            (values :error e)))))
                 (problem (%feature-expression-problem expression)))
            (when problem
              (return-from %pass-feature-conditionals
                (values :error (make-condition 'simple-error
                                               :format-control "Reader error: malformed ~
                                                                feature expression after #~A: ~A"
                                               :format-arguments (list sign problem)))))
            (let ((holds (handler-case (source-featurep expression)
                           ;; An operator UIOP does not take: CL:AND rather than
                           ;; the keyword, which Eclector refuses as well.
                           (error ()
                             (return-from %pass-feature-conditionals
                               (values :error
                                       (make-condition
                                        'simple-error
                                        :format-control "Reader error: the feature expression ~
                                                         after #~A uses an operator that is ~
                                                         not the keyword :AND, :OR or :NOT: ~A"
                                        :format-arguments
                                        (list sign
                                              ;; Package-qualified and on one line, so
                                              ;; COMMON-LISP:AND shows what is wrong.
                                              (let ((*package* (find-package "KEYWORD"))
                                                    (*print-pretty* nil))
                                                (prin1-to-string expression))))))))))
              (when (char= sign #\-)
                (setf holds (not holds)))
              (unless holds
                (handler-case (let ((*read-suppress* t))
                                (%read-cl-form stream t nil))
                  (end-of-file () (return-from %pass-feature-conditionals (no-form)))
                  (error (e) (return-from %pass-feature-conditionals (values :error e))))
                ;; Behind expressions that held, the outer one still takes the
                ;; next form, so input that ends here is as short of a form as
                ;; after a single expression that holds.
                (when passed
                  (let ((end (file-position stream))
                        (comment-error (%skip-whitespace-and-comments stream readtable)))
                    (when comment-error
                      (return-from %pass-feature-conditionals (values :error comment-error)))
                    (when (eq (peek-char nil stream nil :eof) :eof)
                      (return-from %pass-feature-conditionals (no-form)))
                    (file-position stream end)))
                (return-from %pass-feature-conditionals
                  (values :skipped (cons (if (char= sign #\+) :sharpsign-plus :sharpsign-minus)
                                         expression))))
              (setf passed t)
              (let ((comment-error (%skip-whitespace-and-comments stream readtable)))
                (when comment-error
                  (return-from %pass-feature-conditionals (values :error comment-error))))))))
      (cond
        ((not passed) nil)
        ((eq (peek-char nil stream nil :eof) :eof) (no-form))
        (t :active)))))

(defun %split-swallowed-twins (node text)
  "Return a list of NODE, an :EXPR node the Eclector pass returned from TEXT,
preceded by a :SKIPPED node for each form it swallowed.  Behind stacked
expressions whose first holds and a later one does not -- #+sbcl #+ecl (defun
impl ...) on SBCL -- the reader skips the guarded form and the outer expression
takes the next form instead, so the next definition came back as one node
starting at the skipped one's #, with the skipped form only as a child: a
replace of it overwrote both, and nothing listed the skipped form.  Each such
form becomes a :SKIPPED node of its own, as the CL-reader pass makes it
(%PASS-FEATURE-CONDITIONALS), and NODE then starts at its own expressions.
NODE is returned alone, unchanged, when it starts at no #+ or #-, swallowed
nothing, or its expressions cannot be read again."
  (let ((start (cst-node-start node)))
    (if (not (and (< (1+ start) (length text))
                  (char= (char text start) #\#)
                  (member (char text (1+ start)) '(#\+ #\-))))
        (list node)
        (with-input-from-string (stream text :start start :end (cst-node-end node))
          (let ((skipped '())
                (form-start start))
            (loop
              (let ((pos (+ start (file-position stream))))
                (multiple-value-bind (state reason)
                    (%pass-feature-conditionals stream *readtable*)
                  (case state
                    (:skipped
                     (let ((end (+ start (file-position stream))))
                       (push (make-cst-node :kind :skipped
                                            :value reason
                                            :children nil
                                            :start pos
                                            :end end
                                            :start-line (%pos->line pos)
                                            :end-line (%pos->line end))
                             skipped))
                     (when (%skip-whitespace-and-comments stream *readtable*)
                       (return-from %split-swallowed-twins (list node))))
                    (:error (return-from %split-swallowed-twins (list node)))
                    (t (setf form-start pos)
                       (return))))))
            (if (null skipped)
                (list node)
                (progn
                  (setf (cst-node-start node) form-start
                        (cst-node-start-line node) (%pos->line form-start))
                  (append (nreverse skipped) (list node)))))))))

(defun %source-readtable-unavailable (designator)
  "Report the readtable missing at a top-level IN-READTABLE declaration."
  (make-condition 'readtable-unavailable
                  :designator designator
                  :origin :source
                  :message
                  (format nil "The file declares (in-readtable ~S), and that readtable is not ~
registered in the cl-mcp server process, which is where files are parsed."
                          designator)))

(defun %read-remaining-with-cl-reader (stream nodes custom-readtable text &key follow-readtables)
  "Read remaining forms from STREAM (a string stream over TEXT) using the
standard CL reader with CUSTOM-READTABLE.
With FOLLOW-READTABLES, each top-level IN-READTABLE switches the reader.
Returns two values: the complete list of nodes (including previously collected
NODES) and the read error that stopped reading early, or NIL when the stream
was consumed to its end. A \")\" met where a form should start is reported as
STRAY-RIGHT-PARENTHESIS without consulting the implementation's reader, so the
classification does not depend on any implementation's error wording; a
\")\" that READ itself trips over (behind a whitespace-like macro) is
recognised structurally by %CLASSIFY-CL-READ-ERROR.
A form behind a #+ or #- whose expression is false here is returned as a
:SKIPPED node, as the Eclector pass returns it (%PASS-FEATURE-CONDITIONALS),
and a form behind expressions that hold starts its span at their first #.
Reading stays lenient so a partially broken file can still be displayed, but
callers that need to know the file is unparseable (lisp-edit-form, the
fs-write-file overwrite guard) inspect the second value."
  ;; SOURCE-READTABLE: #. and #S read as the Eclector pass reads them.
  (let ((*readtable* (source-readtable custom-readtable))
        (*read-eval* nil)
        ;; The structural stray-")" check below assumes ")" still terminates
        ;; lists. A readtable that redefines ")" (constituent, or another
        ;; macro) must interpret it itself, so the check is skipped for it.
        (standard-close-p (eq (get-macro-character #\) custom-readtable)
                              (get-macro-character #\) *standard-readtable*)))
        ;; A readtable that redefines #+ or #- reads them itself.
        (feature-dispatch-p (%standard-feature-dispatch-p custom-readtable)))
    (loop
      (let ((start-pos (file-position stream)))
        ;; Skip whitespace and comments, so a stray ")" behind a comment is
        ;; still seen by the structural check below. An unterminated block
        ;; comment is reported instead of being mistaken for a clean EOF.
        (let ((comment-error (%skip-whitespace-and-comments stream custom-readtable)))
          (when comment-error
            (return (values (nreverse nodes) comment-error))))
        (setf start-pos (file-position stream))
        (when (and standard-close-p
                   (eql (peek-char nil stream nil :eof) #\)))
          (return (values (nreverse nodes)
                          (make-condition
                           'stray-right-parenthesis
                           :stream stream
                           :message (format nil "Unmatched closing parenthesis ~
character ). Remove the extra \")\" (lisp-check-parens reports its line and column).")))))
        (multiple-value-bind (state detail)
            (and feature-dispatch-p (%pass-feature-conditionals stream custom-readtable))
          (case state
            (:error
             (return (values (nreverse nodes)
                             (%classify-cl-read-error detail stream text start-pos
                                                      standard-close-p))))
            ;; READ would have consumed the form without a trace, and the
            ;; next form's span would have started at this one's #.
            (:skipped
             (let ((end-pos (file-position stream)))
               (push (make-cst-node :kind :skipped
                                    :value detail
                                    :children nil
                                    :start start-pos
                                    :end end-pos
                                    :start-line (%pos->line start-pos)
                                    :end-line (%pos->line end-pos))
                     nodes)))
            (t
             ;; READ-PRESERVING-WHITESPACE keeps END immediately after the form,
             ;; matching Eclector's spans.
             (let ((form (handler-case (%read-cl-form stream nil :eof)
                           (error (e)
                             ;; On read error, return what we have so far and
                             ;; report the error as the second value,
                             ;; normalised to STRAY-RIGHT-PARENTHESIS when READ
                             ;; tripped over a ")" that the structural check
                             ;; could not see.
                             (return (values (nreverse nodes)
                                             (%classify-cl-read-error
                                              e stream text start-pos
                                              standard-close-p)))))))
               (when (eq form :eof)
                 (return (values (nreverse nodes) nil)))
               (let* ((end-pos (file-position stream))
                      (node (make-cst-node :kind :expr
                                           :value form
                                           :children nil
                                           :start start-pos
                                           :end end-pos
                                           :start-line (%pos->line start-pos)
                                           :end-line (%pos->line end-pos))))
                 ;; Track in-package to activate local-nicknames
                 (let ((pkg-name (%in-package-form-p form)))
                   (when pkg-name
                     (let ((pkg (find-package pkg-name)))
                       (when pkg
                         (setf *package* pkg)))))
                 (push node nodes)
                 (let ((designator (and follow-readtables (%in-readtable-form-p form))))
                   (when (and designator (not (eq designator :current)))
                     (let ((next (%try-switch-readtable designator)))
                       (unless next
                         (return (values (nreverse nodes)
                                         (%source-readtable-unavailable designator))))
                       (setf custom-readtable next
                             *readtable* (source-readtable next)
                             standard-close-p (eq (get-macro-character #\) next)
                                                  (get-macro-character #\) *standard-readtable*))
                             feature-dispatch-p (%standard-feature-dispatch-p next))))))))))))))

;; Eclector's MAKE-SKIPPED-INPUT-RESULT generic function changed shape
;; between releases:
;;   - Eclector <= 0.10 (and the Feb-2024 release vendored under
;;     local-projects): (client stream reason source)           -- 4 args
;;   - Eclector >= 0.11 (Quicklisp 2024-10-12 and later):
;;     (client stream reason children source)                   -- 5 args
;;
;; Rather than committing to one API and breaking the other, we inspect
;; the installed generic function at compile time and push the feature
;; :CL-MCP-ECLECTOR-SKIPPED-HAS-CHILDREN when the 5-argument signature is
;; in effect. The reader conditional below then emits the matching
;; DEFMETHOD. Note that we push the feature inside EVAL-WHEN with
;; :COMPILE-TOPLEVEL so the reader sees it on the *next* top-level form
;; in the same file.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (let* ((gf (fdefinition 'make-skipped-input-result))
         (ll (#+sbcl sb-mop:generic-function-lambda-list
              #+ccl ccl:generic-function-lambda-list
              #+(or ecl clasp) clos:generic-function-lambda-list
              #-(or sbcl ccl ecl clasp) closer-mop:generic-function-lambda-list
              gf))
         (required (loop for p in ll
                         until (and (symbolp p)
                                    (member p lambda-list-keywords))
                         count 1)))
    (cond
      ((= required 5)
       (pushnew :cl-mcp-eclector-skipped-has-children *features*))
      ((= required 4)
       (setf *features* (remove :cl-mcp-eclector-skipped-has-children *features*)))
      (t
       (warn "Unexpected arity ~D for ECLECTOR.PARSE-RESULT:MAKE-SKIPPED-INPUT-RESULT; ~
              cl-mcp/src/cst assumes 4 or 5 required arguments."
             required)))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defmethod make-expression-result ((client source-parse-client)
                                     result children source)
    (declare (ignore client))
    (destructuring-bind (start . end) source
      (make-cst-node :kind :expr
                     :value result
                     :children children
                     :start start
                     :end end
                     :start-line (%pos->line start)
                     :end-line (%pos->line end))))

  #+cl-mcp-eclector-skipped-has-children
  (defmethod make-skipped-input-result ((client source-parse-client)
                                        stream reason children source)
    (declare (ignore client stream children))
    (destructuring-bind (start . end) source
      (make-cst-node :kind :skipped
                     :value reason
                     :children nil
                     :start start
                     :end end
                     :start-line (%pos->line start)
                     :end-line (%pos->line end))))

  #-cl-mcp-eclector-skipped-has-children
  (defmethod make-skipped-input-result ((client source-parse-client)
                                        stream reason source)
    (declare (ignore client stream))
    (destructuring-bind (start . end) source
      (make-cst-node :kind :skipped
                     :value reason
                     :children nil
                     :start start
                     :end end
                     :start-line (%pos->line start)
                     :end-line (%pos->line end)))))

(define-condition unterminated-source (end-of-file)
  ((message :initarg :message :reader unterminated-source-message))
  (:report (lambda (c s) (write-string (unterminated-source-message c) s)))
  (:documentation "Signaled when the reader hit end of input inside a form.
Carries the same explanatory message as other reader errors but stays a
subtype of END-OF-FILE, because %DELIMITER-FAILURE-P in lisp-edit-form-core
tests for END-OF-FILE to classify the failure as a recoverable delimiter
problem -- for the editing tools and lisp-read-file alike."))

(define-condition stray-right-parenthesis (reader-error)
  ((message :initarg :message :reader stray-right-parenthesis-message))
  (:report (lambda (c s) (write-string (stray-right-parenthesis-message c) s)))
  (:documentation "Signaled when the reader met a \")\" with no open form.
Like UNTERMINATED-SOURCE this keeps the failure identifiable as a delimiter
problem, which no readtable can fix, so the fs-write-file overwrite guard can
tell it apart from reader-macro failures that a readtable might resolve."))

(define-condition readtable-unavailable (error)
  ((designator :initarg :designator
               :reader readtable-unavailable-designator
               :documentation "The named-readtable designator that did not resolve.")
   (origin :initarg :origin
           :reader readtable-unavailable-origin
           :documentation
           ":SOURCE when a top-level (in-readtable ...) the parser actually
reached named it, :ARGUMENT when a caller passed it as the readtable
argument.  The two need different advice, so they are told apart here rather
than guessed at from the message.")
   (message :initarg :message :reader readtable-unavailable-message))
  (:report (lambda (c s) (write-string (readtable-unavailable-message c) s)))
  (:documentation "Signaled or returned when a named readtable is not registered
in this process.

A readtable lives in an image, and files are parsed in the cl-mcp SERVER
process while load-system and repl-eval load into the session's WORKER, so a
project whose sources need a readtable its own systems register leaves the
server unable to read them.

With :ORIGIN :SOURCE the parser had already read the declaration as a real
top-level form, which is what makes it evidence: a mention inside a comment,
a string or a quoted list is not one, and neither is a declaration further
down the file than the reader ever got.  Parsing stops there rather than
carrying on with the standard reader, because an unknown readtable may have
changed what quote, case or a macro character mean -- a file that happens to
read without it has not been shown to read correctly."))

(defun %parse-top-level-forms-core (text readtable)
  "Parse TEXT into CST nodes assuming *PACKAGE* and *LINE-TABLE* are already bound."
  (if readtable
      (let ((custom-rt (%try-switch-readtable readtable)))
        (if custom-rt
            (call-with-lenient-packages
             (lambda ()
               (with-input-from-string (stream text)
                 (%read-remaining-with-cl-reader stream nil custom-rt text))))
            (error 'readtable-unavailable
                   :designator readtable
                   :origin :argument
                   :message
                   (format nil "Readtable ~S is not registered in the cl-mcp ~
                                server process, which is where files are ~
                                parsed. load-system and repl-eval load into ~
                                the session's worker, so registering it there ~
                                does not reach this process."
                           readtable))))
      ;; SOURCE-READTABLE: the CL reads inside this pass (%SPLIT-SWALLOWED-TWINS
      ;; reading feature expressions again) read #. as the client does.
      (let ((*readtable* (source-readtable (copy-readtable)))
            (*read-eval* nil)
            (nodes '())
            (active-unquote nil)
            (client (make-instance 'source-parse-client)))
        (with-input-from-string (stream text)
          (handler-case
              (call-with-lenient-packages
               (lambda ()
                 (handler-bind
                     ;; Check *READ-SUPPRESS* before unwinding out of a
                     ;; feature conditional. A comma in a skipped branch
                     ;; is no evidence against the active source.
                     ((eclector.reader:unquote-not-inside-backquote
                        (lambda (e) (unless *read-suppress* (setf active-unquote e))))
                      (error (lambda (condition)
                               (%recover-reader-error condition))))
                 (loop
                   (multiple-value-bind (result orphan-results)
                       (eclector.parse-result:read client stream nil :eof)
                     (dolist (orphan orphan-results)
                       (push orphan nodes))
                     (when (eq result :eof)
                       (return (nreverse nodes)))
                     (if (and (typep result 'cst-node)
                              (eq (cst-node-kind result) :expr))
                         (dolist (node (%split-swallowed-twins result text))
                           (push node nodes))
                         (push result nodes))
                     (when (and (typep result 'cst-node)
                                (eq (cst-node-kind result) :expr))
                       (let ((pkg-name (%in-package-form-p
                                        (cst-node-value result))))
                         (when pkg-name
                           (let ((pkg (find-package pkg-name)))
                             (when pkg
                               (setf *package* pkg)))))
                       (multiple-value-bind (designator standard-reset)
                           (%in-readtable-form-p (cst-node-value result))
                         (when standard-reset
                           ;; Eclector already reads standard syntax with child positions.
                           (setf *readtable* (source-readtable *standard-readtable*)))
                         (when (and designator (not standard-reset))
                           (let ((custom-rt (%try-switch-readtable designator)))
                             (if custom-rt
                                 (return
                                   (%read-remaining-with-cl-reader
                                    stream nodes custom-rt text :follow-readtables t))
                                 ;; Fail closed.  Carrying on with the standard
                                 ;; reader would hand back a CST built under the
                                 ;; wrong syntax whenever the rest of the file
                                 ;; happens to read without the readtable -- and
                                 ;; an unknown readtable may have changed what
                                 ;; quote, case or a macro character mean, so
                                 ;; "it read" is not "it read correctly".  The
                                 ;; forms already read stay editable; the rest
                                 ;; does not exist as far as this parse is
                                 ;; concerned.
                                 (return
                                   (values
                                    (nreverse nodes)
                                    (%source-readtable-unavailable designator)))))))))))))
            (reader-error (e)
              (progn
                (cond
                  ;; Keep the type for the overwrite guard. Other reader
                  ;; errors may be custom syntax (for instance, #?).
                  ((eq e active-unquote) (error e))
                  ((typep e 'eclector.reader:invalid-context-for-right-parenthesis)
                   ;; A ")" with no open form: a delimiter failure no
                   ;; readtable can fix, kept identifiable for the overwrite
                   ;; guard in lisp-edit-form-core.
                   (error 'stray-right-parenthesis
                          :stream stream
                          :message (format nil "Reader error: ~A~%~%Remove the extra \")\" ~
(lisp-check-parens reports its line and column)."
                                           e)))
                  ((typep e 'end-of-file)
                   ;; Keep the END-OF-FILE type: %delimiter-failure-p in
                   ;; lisp-edit-form-core tests for it to classify this as a
                   ;; recoverable delimiter problem, for the editing tools and
                   ;; lisp-read-file alike.
                   (error 'unterminated-source
                          :stream stream
                          :message (format nil "Reader error: ~A~%~%If this file uses custom ~
reader macros (e.g., cl-interpol's #?), specify the 'readtable' parameter with the ~
named-readtable designator (e.g., readtable: \"interpol-syntax\")."
                                           e)))
                  (t
                   (error
                    "Reader error: ~A~%~%If this file uses custom reader macros ~
(e.g., cl-interpol's #?), specify the 'readtable' parameter with the ~
named-readtable designator (e.g., readtable: \"interpol-syntax\")."
                    e))))))))))

(defvar *recover-reader-errors* nil
  "True while PARSE-TOP-LEVEL-FORMS reads with RECOVER: a reader error the
Eclector pass can recover from (an unknown dispatch macro such as #@, say) is
recovered from -- the offending syntax skipped -- instead of ending the
parse.  For display only: a form read that way may not be the form the file
means, so nothing that edits uses it.")

(defun %recover-reader-error (condition)
  "Invoke Eclector's RECOVER restart for CONDITION while *RECOVER-READER-ERRORS*
is true.  A package or symbol the image lacks is left to the lenient handlers,
which read it as a stub's symbol or a stand-in; recovering instead would read a
different object (an uninterned symbol, or NIL) than the parse without RECOVER."
  (when (and *recover-reader-errors*
             (not (typep condition '(or eclector.reader:package-does-not-exist
                                        eclector.reader:symbol-does-not-exist
                                        eclector.reader:symbol-is-not-external))))
    (let ((restart (find-restart 'eclector.reader:recover condition)))
      (when restart
        (invoke-restart restart)))))

(defun parse-source-document (text &key readtable source-path initial-package recover)
  "Index TEXT and read its CST using the context and recovery of PARSE-TOP-LEVEL-FORMS.
Preserve skipped input and any partial read error alongside the original text.
A script interpreter line is whitespace for the readers only."
  (let ((input (mask-script-header text)))
    (check-lisp-nesting input)
    (make-source-document
     text :parser
     (lambda (starts)
       (let ((*line-table* starts)
             (*package* *package*)
             (*recover-reader-errors* recover))
         (flet ((parse () (%parse-top-level-forms-core input readtable)))
           (cond
             (initial-package
              (call-with-package-context initial-package #'parse :source-path source-path))
             (source-path
              (call-with-file-package-context source-path #'parse :text input))
             (t (parse)))))))))

(defun parse-top-level-forms (text &key readtable source-path initial-package recover)
  "Parse TEXT into CST-NODE values. When READTABLE is provided, use that named readtable.
Unknown packages are handled with temporary stubs or SBCL's restart for
reading a qualified token as an uninterned symbol.
When an IN-PACKAGE form is encountered, *PACKAGE* is updated so that
package-local-nicknames activate for subsequent forms.
Returns a second value: the read error that stopped the lenient CL-reader
pass early (after an IN-READTABLE switch or when READTABLE is given), or NIL.
In that mode a malformed later form does not signal; the nodes read so far
are returned and the error is reported here instead.
Text nested deeper than +MAX-LISP-NESTING+ is refused with an ERROR before
any reader sees it (see CHECK-LISP-NESTING).
With RECOVER, the Eclector pass recovers from the reader errors it can
(*RECOVER-READER-ERRORS*), for a listing that must show what follows them."
  (let ((doc (parse-source-document text :readtable readtable :source-path source-path
                                         :initial-package initial-package :recover recover)))
    (values (document-nodes doc) (document-read-error doc))))
