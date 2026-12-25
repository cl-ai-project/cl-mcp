;;;; src/source-lexer.lisp

(defpackage #:cl-mcp/src/source-lexer
  (:use #:cl)
  (:documentation "Standard-syntax source traversal without invoking the Lisp reader.")
  (:export #:mask-script-header #:script-header-end
           #:map-code-characters
           #:prefix-needs-object-p))

(in-package #:cl-mcp/src/source-lexer)

(defun script-header-end (text)
  "Return the index of the LF ending a leading #! line, or EOF, else NIL."
  (when (uiop:string-prefix-p "#!" text)
    (or (position #\Newline text) (length text))))

(defun mask-script-header (text)
  "Return a parser view of TEXT with a leading #! line replaced by spaces.
Only call this at the start of a source file. Keep character offsets and
line numbers valid for slices and edits of the original, unmodified text."
  (let ((end (script-header-end text)))
    (if end (fill (copy-seq text) #\Space :end end) text)))

(defun prefix-needs-object-p (ch before)
  "Return T when CH, read as code, needs an object after it, so that a )
placed right after it would not read: a quote, backquote, comma or single
escape always; an @ only as the second half of ,@ (a lone @ is a symbol
constituent, so bar@ is a symbol); a # only when it starts a token (BEFORE,
the preceding character, is NIL at the start of the text, or whitespace, a
paren, a prefix or a string quote -- the terminating characters, ) among
them, since (g x)# starts a dispatch too), since # is non-terminating and
bar# is a symbol. Used for partial scans and repair hints."
  (case ch
    ((#\' #\` #\, #\\) t)
    (#\@ (eql before #\,))
    (#\# (or (null before)
             (and (member before '(#\Space #\Tab #\Newline #\Return
                                   #\( #\) #\' #\` #\, #\"))
                  t)))
    (t nil)))

(defun map-code-characters (text function &key end state-fn)
  "Call FUNCTION with (CH IDX LINE COL) for every character of TEXT that is
outside strings, line comments, block comments, character literals,
single-escaped characters (a \\ outside a string makes the next character
part of a symbol, so \\) is not a delimiter) and |...| multiple-escape
symbols (whose parentheses are symbol text). LINE and COL are 1-based.
When STATE-FN is given it is called with (IDX STATE) for every position the
scan visits, STATE being the lexical state in effect just before IDX; this
lets a caller classify many positions in one pass instead of rescanning.
Scanning stops at END (default: the length of TEXT). Return the state there
(:code, :string, :string-escape, :symbol, :symbol-escape, :line-comment,
:block-comment or :pending), the block-comment nesting depth, the 1-based
line at END, and the zero-based opening offset of any unfinished string
or outer block comment. Nothing at or past END is consulted. A construct that would
need the character at END (\\x, #\\x, #|, |#, or a reader prefix such as
' ` , @ # that needs a following object) is reported as :pending instead."
  (let ((len (min (length text) (or end (length text))))
        (idx 0) (line 1) (col 1)
        (opener nil) (in-string nil) (in-symbol nil) (escape nil) (line-comment nil)
        (block-depth 0) (pending nil) (in-token nil) (prefix-end nil))
    (flet ((state ()
             (cond (pending :pending)
                   (line-comment :line-comment)
                   ((and in-string escape) :string-escape)
                   (in-string :string)
                   ((and in-symbol escape) :symbol-escape)
                   (in-symbol :symbol)
                   ((plusp block-depth) :block-comment)
                   (t :code))))
      (loop while (< idx len)
            do (let* ((ch (char text idx))
                      (last-p (>= (1+ idx) len))
                      (next (and (not last-p) (char text (1+ idx)))))
                 (when state-fn
                   (funcall state-fn idx (state)))
                 (cond
                   (line-comment
                    (when (char= ch #\Newline) (setf line-comment nil)))
                   (in-string
                    (cond (escape (setf escape nil))
                          ((char= ch #\\) (setf escape t))
                          ((char= ch #\") (setf in-string nil))))
                   (in-symbol
                    ;; |...|: \ escapes the next character, an unescaped |
                    ;; ends the symbol, everything else is symbol text.
                    (cond (escape (setf escape nil))
                          ((char= ch #\\) (setf escape t))
                          ((char= ch #\|) (setf in-symbol nil))))
                   ((plusp block-depth)
                    (cond ((and last-p (or (char= ch #\|) (char= ch #\#)))
                           ;; |# or a nested #| would need the character at END.
                           (setf pending t)
                           (return))
                          ((and (char= ch #\|) next (char= next #\#))
                           (decf block-depth) (incf idx) (incf col))
                          ((and (char= ch #\#) next (char= next #\|))
                           (incf block-depth) (incf idx) (incf col))))
                   (prefix-end
                    ;; The numeric argument and sub-character of a dispatch macro
                    ;; (or the @ or . after comma) belong to the reader prefix.
                    (when (= idx prefix-end)
                      (when (and last-p (prefix-needs-object-p ch (char text (1- idx))))
                        (setf pending t)
                        (return))
                      (setf prefix-end nil
                            in-token (find ch ":*bBoOxXrR")))
                    (funcall function ch idx line col))
                   ((and last-p
                         (if (char= ch #\#)
                             (not in-token)
                             (prefix-needs-object-p ch (and (plusp idx) (char text (1- idx))))))
                    ;; A two-character construct or a reader prefix would reach
                    ;; past END: stop here and report the token as pending
                    ;; instead of consulting text the caller asked us not to.
                    ;; The same rule %ANY-FIX-OUTSIDE-CODE-P applies mid-text,
                    ;; so bar@ and bar# at END stay symbols, not prefixes.
                    (setf pending t)
                    (return))
                   ((char= ch #\;) (setf line-comment t in-token nil))
                   ((char= ch #\") (setf in-string t in-token nil opener idx))
                   ((char= ch #\\)
                    ;; The escaped character is part of a token, even when it is whitespace.
                    (setf in-token t)
                    (incf idx)
                    (if (char= next #\Newline)
                        (setf line (1+ line) col 0)
                        (incf col)))
                   ((and (char= ch #\#) (not in-token))
                    ;; # is nonterminating inside a token: in pre#|a| the
                    ;; bars escape symbol characters. Only an initial # dispatches.
                    (let* ((sub (position-if-not #'digit-char-p text :start (1+ idx) :end len))
                           (sub-char (and sub (char text sub))))
                      (case sub-char
                        ((nil) (setf pending t) (return))
                        (#\|
                         (setf opener idx)
                         (incf block-depth)
                         (incf col (- sub idx))
                         (setf idx sub))
                        (#\\
                         (let ((literal (1+ sub)))
                           (when (>= literal len) (setf pending t) (return))
                           (let* ((ch (char text literal))
                                  (last (if (alpha-char-p ch)
                                            (1- (or (position-if-not #'alpha-char-p text
                                                                     :start literal :end len)
                                                    len))
                                            literal)))
                             (if (char= ch #\Newline)
                                 (setf line (1+ line) col 0)
                                 (incf col (- last idx)))
                             (setf idx last))))
                        (otherwise
                         (setf prefix-end sub)
                         (funcall function ch idx line col)))))
                   ((char= ch #\|)
                    ;; Multiple escape (checked after #| above).
                    (setf in-symbol t in-token t))
                   (t
                    (setf in-token (not (member ch '(#\Space #\Tab #\Newline #\Return #\Page
                                                     #\( #\) #\' #\` #\,))))
                    (when (and (char= ch #\,) (member next '(#\@ #\.)))
                      (setf prefix-end (1+ idx)))
                    (funcall function ch idx line col)))
                 (if (char= ch #\Newline)
                     (setf line (1+ line) col 1)
                     (incf col))
                 (incf idx)))
      (when state-fn
        (funcall state-fn len (state)))
      (values (state) block-depth line (and (or in-string (plusp block-depth)) opener)))))
