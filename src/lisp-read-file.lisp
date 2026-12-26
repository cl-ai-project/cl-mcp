;;;; src/lisp-read-file.lisp

(defpackage #:cl-mcp/src/lisp-read-file
  (:use #:cl)
  (:import-from #:cl-mcp/src/source-document
                #:document-nodes #:document-read-error)
  (:import-from #:cl-mcp/src/cst
                #:parse-top-level-forms
                #:cst-node
                #:cst-node-kind
                #:cst-node-value
                #:cst-node-start
                #:cst-node-end
                #:cst-node-start-line
                #:parse-source-document
                #:wrapper-definitions
                #:cst-node-end-line
                #:readtable-unavailable
                #:readtable-unavailable-origin
                #:%in-package-form-p
                #:*standard-readtable*)
  (:import-from #:cl-mcp/src/package-context
                #:extract-in-package-name-from-text)
  (:import-from #:cl-mcp/src/fs
                #:fs-read-file
                #:fs-resolve-read-path)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result #:rpc-error #:text-content #:json-bool
                #:arg-validation-error #:validation-message #:tool-error)
  (:import-from #:cl-mcp/src/tools/define-tool
                #:define-tool)
  (:import-from #:cl-mcp/src/state
                #:protocol-version)
  (:import-from #:cl-mcp/src/utils/lenient-read
                #:*homeless-due-to-teardown*)
  (:import-from #:cl-mcp/src/source-reader
                #:stand-in-symbol-package-name)
  (:import-from #:cl-mcp/src/utils/paths
                #:normalize-path-for-display)
  (:import-from #:cl-mcp/src/utils/sanitize
                #:encode-json-text
                #:sanitize-for-json
                #:sanitize-condition-text
                #:sanitize-error-message)
  (:import-from #:cl-mcp/src/utils/nesting #:lisp-nesting-limit)
  (:import-from #:cl-mcp/src/utils/strings
                #:ensure-trailing-newline)
  (:import-from #:cl-mcp/src/lisp-edit-form-core
                #:%symbol-name-text #:%flatten-symbol-lines
                #:%downcase-name #:%collapse-whitespace
                #:%feature-prefix-end
                #:%skipped-feature-node-p
                #:%wrapper-head-p
                #:%ffi-definer-head-p
                #:feature-verdict
                #:%skip-blank-and-comments
                #:%parse-readtable-designator
                #:file-unparseable-error
                #:file-unparseable-message
                #:file-unparseable-diagnosis
                #:make-file-unparseable-condition
                #:%delimiter-failure-p
                #:file-unparseable-unreadable-dispatch)
  (:import-from #:cl-ppcre
                #:scan
                #:create-scanner)
  (:import-from #:uiop
                #:ensure-pathname
                #:pathname-type)
  (:import-from #:cl-mcp/src/utils/printing
                #:circular-p)
  (:export #:lisp-read-file
           #:lisp-source-path-p))

(in-package #:cl-mcp/src/lisp-read-file)

(defparameter *lisp-source-extensions*
  '("lisp" "lsp" "cl" "asd" "ros")
  "File extensions treated as Lisp source.")

(defparameter *default-line-limit* 500
  "Default maximum number of lines to return when LIMIT is not supplied.")

(defparameter *text-context-lines* 5
  "Number of surrounding lines to include for text filtering with patterns.")

(defvar *quasiquote-depth* 0
  "Backquote nesting depth in effect while printing a source form.

%QUASIQUOTE-PRINTER binds this to one more than its current value around the
argument of a quasiquote; %UNQUOTE-PRINTER binds it to one less around the
argument of an unquote.  That is the same bookkeeping the reader does, and it
is what makes `,' and `,@' convertible only where the reader would accept
them: at depth zero a comma is outside every backquote, which CL:READ rejects
outright, so a cons that merely looks like reader output is printed as an
ordinary list instead.

Unlike *SOURCE-PPRINT-DISPATCH*, DEFVAR is correct here: the entire value is
the literal 0, so nothing is lost when a reload skips the initializer.")

(defun %print-homeless-symbol-name (stream name)
  "Write NAME to STREAM with reader escapes and without a package prefix."
  (write-string (%symbol-name-text name *print-case*) stream))

(defun %print-source-symbol (stream sym)
  "Pprint-dispatch handler for symbols in lisp-read-file output.

A symbol with no home package is either:
  (a) genuinely uninterned in the source — e.g. written as `#:foo'.
      In that case it is NOT in *HOMELESS-DUE-TO-TEARDOWN*, and we
      preserve the `#:' prefix so the display remains a faithful
      reproduction of the source.
  (b) homeless only because a synthesized package was torn down
      after reading. In that case it IS in the teardown set, and we
      strip the `#:' so expanded views are readable.

Interned symbols (keywords, ordinary package symbols) fall through
to the default printer with *PRINT-CIRCLE* forced to NIL. Rebinding
*PRINT-CIRCLE* avoids a subtle interaction with the pretty printer
that would otherwise label shared symbol objects with `#1=#1#'
self-references when the outer tree is walked under *PRINT-PRETTY*."
  (cond
    ((stand-in-symbol-package-name sym)
     ;; A token whose package this process has but whose symbol it lacks.
     (%print-homeless-symbol-name stream (stand-in-symbol-package-name sym))
     (write-char #\: stream)
     (%print-homeless-symbol-name stream (symbol-name sym)))
    ((and (symbolp sym) (null (symbol-package sym)))
     (unless (gethash sym *homeless-due-to-teardown*)
       (write-string "#:" stream))
     (%print-homeless-symbol-name stream (symbol-name sym)))
    (t
     (let ((*print-pprint-dispatch* (copy-pprint-dispatch nil))
           (*print-circle* nil))
       (prin1 sym stream)))))

(defun %print-plain-list (stream form)
  "Print FORM as an ordinary list, recursing through the current dispatch table.
Serves as the fallback for %QUASIQUOTE-PRINTER and %UNQUOTE-PRINTER whenever a
cons headed by one of the Eclector backquote symbols must not be converted to
reader syntax -- because its shape is not what the reader produces, or because
a comma would land outside every backquote.
PPRINT-POP handles dotted tails and honors *PRINT-LEVEL* / *PRINT-LENGTH*."
  (pprint-logical-block (stream form :prefix "(" :suffix ")")
    (pprint-exit-if-list-exhausted)
    (loop (write (pprint-pop) :stream stream)
          (pprint-exit-if-list-exhausted)
          (write-char #\Space stream)
          (pprint-newline :fill stream))))

(defun %reader-macro-cons-p (form)
  "Return true when FORM has the exact (SYM ARG) shape the Eclector reader builds.

A cons headed by one of the Eclector backquote symbols but shaped differently
-- no argument, extra arguments, or a dotted tail -- is source data that
happens to start with that symbol rather than reader output, so it has to be
printed as an ordinary list."
  (and (consp (cdr form)) (null (cddr form))))

(defun %quasiquote-printer (stream form)
  "Pprint-dispatch handler printing (ECLECTOR.READER:QUASIQUOTE ARG) as a backquote.

Eclector reads backquote syntax into plain conses headed by
ECLECTOR.READER:QUASIQUOTE, ECLECTOR.READER:UNQUOTE and
ECLECTOR.READER:UNQUOTE-SPLICING.  Without a handler those conses are printed
literally, so every macro body is displayed in a shape that does not match the
file and does not read back to the same object.

A backquote is valid in any position, so this conversion is unconditional and
only the shape is checked.  ARG is emitted with WRITE, which re-enters the
dispatch table in effect, so nested quasiquotes render at every level.  The
nesting depth is raised around ARG so that unquotes below it convert; see
*QUASIQUOTE-DEPTH*.

Known limitation: a list written literally as '(ECLECTOR.READER:QUASIQUOTE X)
in the source is indistinguishable from reader output here, and is displayed
as '`X.  That text is readable, but CL:READ turns it into an SB-INT:QUASIQUOTE
structure rather than the Eclector symbol, so it is not the same object.
Telling the two apart would need reader-origin information the CST does not
carry, so it is left alone."
  (if (%reader-macro-cons-p form)
      (progn
        (write-string "`" stream)
        (let ((*quasiquote-depth* (1+ *quasiquote-depth*)))
          (write (second form) :stream stream)))
      (%print-plain-list stream form)))

(defun %unquote-printer (prefix)
  "Return a handler printing (SYM ARG) as PREFIX followed by ARG.

PREFIX is a comma or a comma-at.  Unlike a backquote, a comma is only valid
inside one, so the conversion applies only while *QUASIQUOTE-DEPTH* is
positive.  At depth zero the cons is source data that merely looks like reader
output -- for example '(ECLECTOR.READER:UNQUOTE VALUE) -- and converting it
would emit ',VALUE, which is (QUOTE (UNQUOTE VALUE)) and which the reader
rejects outright.  Such a cons is printed as an ordinary list instead, so the
tool cannot emit text that fails to read back.

The depth is lowered around ARG, again matching the reader: each comma
consumes one level of backquote nesting.

At a positive depth a literal '(ECLECTOR.READER:UNQUOTE X) in the source is
still indistinguishable from reader output and is displayed as ',X.  That is
the same residual %QUASIQUOTE-PRINTER documents, and it is harmless in the
same way: because the depth is only positive inside the argument of a
backquote this printer itself emitted, every comma it writes lands inside
that backquote, so the text always reads back."
  (lambda (stream form)
    (if (and (plusp *quasiquote-depth*) (%reader-macro-cons-p form))
        (progn
          (write-string prefix stream)
          (let ((*quasiquote-depth* (1- *quasiquote-depth*)))
            (write (second form) :stream stream)))
        (%print-plain-list stream form))))

;;; Use DEFPARAMETER so reloading this file registers every dispatch entry
;;; again and picks up any changes to the table.
(defparameter *source-pprint-dispatch*
  (let ((table (copy-pprint-dispatch nil)))
    (set-pprint-dispatch 'symbol #'%print-source-symbol 0 table)
    (set-pprint-dispatch '(cons (member eclector.reader:quasiquote))
                         #'%quasiquote-printer 0 table)
    (set-pprint-dispatch '(cons (member eclector.reader:unquote))
                         (%unquote-printer ",") 0 table)
    (set-pprint-dispatch '(cons (member eclector.reader:unquote-splicing))
                         (%unquote-printer ",@") 0 table)
    table)
  "Pprint dispatch used by %FORM->STRING, and the base of *SIGNATURE-PPRINT-DISPATCH*.

Must stay a DEFPARAMETER; see the comment above the form.

Symbols go through %PRINT-SOURCE-SYMBOL so homeless-due-to-teardown symbols
render without `#:' while genuine uninterned source symbols keep theirs.

Conses headed by the three Eclector backquote symbols go through
%QUASIQUOTE-PRINTER and %UNQUOTE-PRINTER so a macro body is displayed with the
backquote, `,' and `,@' reader syntax that appears in the file instead of the
expanded cons form Eclector reads it into.

(COPY-PPRINT-DISPATCH NIL) returns a copy of the *initial* value of
*PRINT-PPRINT-DISPATCH*, not an empty table, and that is deliberate: the
inherited standard entries are what keep PPRINT-QUOTE abbreviating (QUOTE X)
to 'X and PPRINT-DEFUN laying out definitions.  The four entries here are
overrides, not the whole table.  The SYMBOL entry displaces the default
symbol printer, and each CONS entry names one head symbol, so it displaces
SB-PRETTY::PPRINT-CALL-FORM for that head alone and leaves every other
standard entry intact.

%FORM->STRING binds *PRINT-PPRINT-DISPATCH* to this value at call time, and
*SIGNATURE-PPRINT-DISPATCH* is rebuilt from it by the same load that rebuilds
this one, so a rebuilt table takes effect on the next call; nothing captures
the table object across a reload.")

(defun %pprint-signature-cons (stream form)
  "Pprint-dispatch handler laying every cons out with PPRINT-FILL.

PPRINT-FILL emits only fill newlines, which the pretty printer suppresses for
as long as the text fits inside *PRINT-RIGHT-MARGIN*.  The standard layouts it
displaces do not behave that way: the entries (COPY-PPRINT-DISPATCH NIL)
inherits for IF, LET, LET* and LOOP emit *mandatory* newlines, which no margin
can suppress -- the output is identical at margin 200, at
MOST-POSITIVE-FIXNUM and at NIL.  A collapsed signature is a single
line-numbered line, so a lambda list default or an initial value containing one
of those heads would otherwise spill unnumbered continuation lines into the
collapsed view."
  (pprint-fill stream form))

(defun %make-signature-pprint-dispatch (base)
  "Return a copy of BASE in which every cons is laid out by PPRINT-FILL.

The blanket CONS entry is registered at priority 1 so it displaces the standard
special-form layouts inherited from (COPY-PPRINT-DISPATCH NIL).  Everything
that must survive that displacement is re-registered at priority 2, where the
more specific type specifier also wins:

  - (QUOTE X), (FUNCTION X) and (SB-INT:QUASIQUOTE X).  The blanket entry alone
    regresses the first two to (quote x) and (function x); for the third it is
    far worse, because PPRINT-FILL descends into the SB-IMPL::COMMA structures a
    standard-reader backquote expands into and recurses until the control stack
    is exhausted -- a fatal SBCL error, not a catchable condition.  SBCL's
    initial table maps all three heads to one PPRINT-QUOTE entry, so restoring
    that single handler -- read out of a fresh standard table rather than named
    as an implementation-internal symbol -- covers them together.  Files read
    through the READTABLE argument go through CL:READ rather than Eclector, so
    their backquotes arrive as SB-INT:QUASIQUOTE and take exactly this path.
  - The three Eclector backquote heads, so a signature keeps the backquote,
    `,' and `,@' rendering %QUASIQUOTE-PRINTER and %UNQUOTE-PRINTER give a
    macro body.  Their entries in BASE sit at priority 0 and would lose to the
    blanket entry; SET-PPRINT-DISPATCH matches type specifiers with EQUAL, so
    these calls replace those entries rather than adding duplicates."
  (let ((table (copy-pprint-dispatch base))
        (quote-printer (pprint-dispatch '(quote x) (copy-pprint-dispatch nil))))
    (set-pprint-dispatch 'cons #'%pprint-signature-cons 1 table)
    (set-pprint-dispatch '(cons (member quote function sb-int:quasiquote))
                         quote-printer 2 table)
    (set-pprint-dispatch '(cons (member eclector.reader:quasiquote))
                         #'%quasiquote-printer 2 table)
    (set-pprint-dispatch '(cons (member eclector.reader:unquote))
                         (%unquote-printer ",") 2 table)
    (set-pprint-dispatch '(cons (member eclector.reader:unquote-splicing))
                         (%unquote-printer ",@") 2 table)
    table))

(defparameter *signature-pprint-dispatch*
  (%make-signature-pprint-dispatch *source-pprint-dispatch*)
  "Pprint dispatch used by %COLLAPSE-DEF-FORM to render a signature on one line.

Derived from *SOURCE-PPRINT-DISPATCH*, so homeless-due-to-teardown symbols and
the Eclector backquote heads render exactly as they do in an expanded view; the
only difference is that no cons can force a newline the right margin cannot
suppress.  See %MAKE-SIGNATURE-PPRINT-DISPATCH.

MUST NOT become a DEFVAR, for the reason spelled out above
*SOURCE-PPRINT-DISPATCH*, and doubly so here: this table is rebuilt from that
one, so a DEFVAR would also pin it to a table built from a stale base.")

(defun lisp-source-path-p (path)
  "Return T when PATH designator refers to a Lisp source file by extension."
  (let* ((pn (uiop:ensure-pathname path :want-relative nil))
         (type (pathname-type pn)))
    (and type (member (string-downcase type) *lisp-source-extensions*
                      :test #'string=))))

(defun %compile-scanner (pattern param-name)
  "Compile PATTERN into a CL-PPCRE scanner.
Returns NIL for NIL or empty PATTERN.  Raises ARG-VALIDATION-ERROR when
PATTERN is a non-empty string that is not valid regex syntax."
  (when (and (stringp pattern) (plusp (length pattern)))
    (handler-case (create-scanner pattern)
      (ppcre:ppcre-syntax-error (e)
        (error 'arg-validation-error
               :arg-name param-name
               :message (format nil "invalid regex: ~A" e))))))

(defun %docstring-first-line (string)
  (when (stringp string)
    (let* ((pos (or (position #\Newline string) (length string)))
           (slice (subseq string 0 pos)))
      (string-trim '(#\Space #\Tab) slice))))

(defun %truncate-doc (docstring)
  (let ((line (%docstring-first-line docstring)))
    (when line
      (if (> (length line) 80)
          (concatenate 'string (subseq line 0 77) "...")
          line))))

(defun %definition-name-text (name)
  "Return the spelling shared by name_pattern and the collapsed signature.
A symbol omits its package and retains the escapes needed to name it again.
In a list, keep whitespace inside escapes, and keep the source printer's
distinction between an uninterned symbol and a temporary package. For a
multiline list also return its old one-line spelling for name_pattern."
  (cond
    ;; A literal line break cannot appear in a single-line outline. Retain
    ;; the old flattened display for these names and for string designators.
    ((symbolp name)
     (let ((text (symbol-name name)))
       (if (or (find #\Newline text) (find #\Return text))
           (%flatten-symbol-lines text)
           (%symbol-name-text text))))
    ((stringp name)
     (string-downcase (%collapse-whitespace-runs (prin1-to-string name))))
    (t
     (let* ((*print-case* :downcase)
            (*print-circle* (circular-p name))
            (*print-pprint-dispatch* *signature-pprint-dispatch*)
            (*print-right-margin* most-positive-fixnum)
            (printed (write-to-string name :pretty t :escape t :case :downcase))
            (text (%downcase-name (%collapse-whitespace printed))))
       ;; A break left inside an escape is data. Flattening it could show
       ;; another writer's exact (SETF |X Y|) selector. Give the JSON string
       ;; the caller can use as form_name, including the escaped line break.
       (if (or (find #\Newline text) (find #\Return text))
           (values (format nil "#<multiline name ~A>" (encode-json-text text))
                   (%downcase-name (%collapse-whitespace-runs printed)))
           text)))))

(defun %ffi-lisp-name (head name)
  "Return the Lisp name an FFI definer gives the definition named NAME, or NIL:
the symbol of a (\"c_name\" lisp-name) or (lisp-name \"c_name\") list -- CFFI's
defcfun, defcvar and the like -- or, for a plain C name string after a HEAD
naming one (CFUN, CVAR or FOREIGN in its name), the name CFFI derives from it
(lower case, _ made -), when the string is a C identifier.  code-find knows
such a definition by that name, so name_pattern does too."
  (cond
    ((not (%ffi-definer-head-p head)) nil)
    ((and (consp name) (consp (cdr name)) (null (cddr name)))
     (let ((symbol (find-if (lambda (part) (and part (symbolp part))) name))
           (string (find-if #'stringp name)))
       (and symbol string (not (keywordp symbol))
            (%symbol-name-text (symbol-name symbol)))))
    ((and (stringp name) (plusp (length name))
          (every (lambda (ch) (or (alphanumericp ch) (char= ch #\_))) name)
          (not (digit-char-p (char name 0))))
     (substitute #\- #\_ (string-downcase name)))))

(defun %definition-names (form)
  "Return a list of stringified definition names for FORM, when applicable:
the text %DEFINITION-NAME-TEXT gives its second element when its head is a
symbol starting with DEF or DEFINE- -- plus the Lisp name of an FFI definer
(%FFI-LISP-NAME), as code-find knows it -- or, for any other head, its second
element when that is a symbol (not a keyword): FiveAM's (test name ...), (in-suite
name), serapeum's (-> name ...).  So the collapsed view names such a form and
name_pattern finds it (issue #322)."
  (when (and (consp form) (consp (cdr form)))
    (let ((head (car form))
          (name (second form)))
      (when (symbolp head)
        (let ((n (symbol-name head)))
          (cond
            ((or (and (>= (length n) 3) (string= n "DEF" :end1 3))
                 (and (>= (length n) 7) (string= n "DEFINE-" :end1 7)))
             (multiple-value-bind (text flat) (%definition-name-text name)
               (remove-duplicates (remove nil (list text flat (%ffi-lisp-name head name)))
                                  :test #'string= :from-end t)))
            ;; Not a COMMON-LISP operator -- (setf *x* ...), (format t ...) are
            ;; calls, not definitions -- nor in-package.
            ((and name (symbolp name) (not (keywordp name))
                  (not (%wrapper-head-p head))
                  (not (eq (symbol-package head) (find-package "COMMON-LISP")))
                  (string/= n "IN-PACKAGE"))
             (list (%definition-name-text name)))))))))

(defun %form->string (form)
  "Return FORM printed as Lisp source text for display.
Uses *SOURCE-PPRINT-DISPATCH* so symbols made homeless by a
synthesized package's teardown print without the `#:' prefix, while
symbols that were genuinely uninterned in the source (e.g., `#:foo'
inside a `defpackage') retain their prefix.

Forces *PRINT-CIRCLE* to NIL because the CST reader may intern a
single symbol object once and share it across multiple positions in
the form tree. Under *PRINT-CIRCLE* T, that would cause the pretty
printer to label the first occurrence with `#1=' and emit `#1#' on
reuse — producing nonsense like `(in-package #1=#1#)' when the
shared symbol is the sole argument of a form.  A form that is really circular
-- #n= is standard syntax, so '#1=(a . #1#) is a valid literal -- is printed
with *PRINT-CIRCLE* T all the same: without it the printing never ends.  In
such a form a repeated symbol of a package the file names but this image lacks
is labelled too (#1=x ... #1#), so content_pattern sees those labels."
  (let ((*print-pretty* t)
        (*print-case* :downcase)
        (*print-right-margin* 80)
        (*print-circle* (circular-p form))
        (*print-pprint-dispatch* *source-pprint-dispatch*))
    (with-output-to-string (out)
      (write form :stream out :pretty t :right-margin 80))))

(defun %body-docstring (body)
  "Return the docstring of BODY, the forms after a lambda list: a string among
its leading declarations and strings that is not BODY's last form.  A string
that is the last form is the value returned (CLHS 3.4.11)."
  (loop for (form . rest) on body
        while (or (stringp form)
                  (and (consp form) (eq (car form) 'declare)))
        when (and (stringp form) rest)
          return form))

(defun %definition-docstring (form kind)
  "Return the docstring of FORM, a definition %COLLAPSE-DEF-FORM summarizes,
from the position its definer gives one, or NIL.  The first string after the
name is not it: that is a variable's value when the value is a string, and the
only form of a function that returns one."
  (case kind
    ((defvar defparameter defconstant)
     (let ((doc (fourth form))) (and (stringp doc) doc)))
    ((defstruct)
     (let ((doc (third form))) (and (stringp doc) doc)))
    ((defun defmacro)
     (%body-docstring (cdddr form)))
    ((defmethod)
     (%body-docstring (rest (member-if #'listp (cddr form)))))
    (otherwise nil)))

(defparameter *variable-value-max-chars* 80
  "Characters of a defvar's, defparameter's or defconstant's value shown in its
collapsed signature.")

(defparameter *variable-value-print-length* 20
  "*PRINT-LENGTH* for a variable's value in its collapsed signature.  Only
*VARIABLE-VALUE-MAX-CHARS* of it are shown, and printing a long literal table
whole at an unbounded right margin took seconds per read.")

(defparameter *variable-value-print-level* 8
  "*PRINT-LEVEL* for a variable's value in its collapsed signature, for the
same reason as *VARIABLE-VALUE-PRINT-LENGTH*.")

(defun %collapse-def-form (form &optional (kind (car form)))
  "Collapse a definition form to a signature line.
KIND selects the CL syntax. Print the actual head, which may shadow it.
For defmethod, includes qualifiers like :before, :after, :around.
Uses *SIGNATURE-PPRINT-DISPATCH* so homeless-due-to-teardown symbols
print without a spurious `#:' prefix while genuinely uninterned
source symbols keep theirs, and so no cons can emit a mandatory
newline: the caller prefixes only the first line with a line number,
so a signature that spilled onto a second line would corrupt the
collapsed view. Forces *PRINT-CIRCLE* to NIL to avoid spurious
`#1=#1#' self-references when the CST reader shares a single symbol
object across multiple positions in the form tree.  The name and the lambda
list or value are each printed with circle notation only when that piece is
circular, where printing without it would never end; a cycle elsewhere in the
body leaves them unlabelled.  A variable's value is printed only to
*VARIABLE-VALUE-PRINT-LENGTH* elements and *VARIABLE-VALUE-PRINT-LEVEL*
levels, since no more of it is shown.  FORM must be a proper list: the
qualifiers and the docstring are found by walking its spine."
  (let* ((*print-case* :downcase)
         (*print-circle* nil)
         (*print-pprint-dispatch* *signature-pprint-dispatch*)
         (head (car form))
         (name (second form))
         (variable-p (member kind '(defvar defparameter defconstant)))
         (qualifiers
           (when (eq kind 'defmethod)
             (loop for part in (cddr form)
                   while (and part (symbolp part))
                   collect part)))
         (args
           (case kind
             ((defmethod) (or (find-if #'listp (cddr form)) (third form)))
             ;; A defstruct has no lambda list: its docstring, when it has
             ;; one, is shown as the docstring, and its first slot here.
             ((defstruct) (if (stringp (third form)) (fourth form) (third form)))
             (otherwise (third form))))
         (args-display
           (let ((text (if args
                           (with-output-to-string (out)
                             (let ((*print-right-margin* most-positive-fixnum)
                                   (*print-circle* (circular-p args))
                                   (*print-length* (and variable-p
                                                        *variable-value-print-length*))
                                   (*print-level* (and variable-p
                                                       *variable-value-print-level*)))
                               (write args :stream out :pretty t :case :downcase)))
                           "()")))
             ;; A variable's initial value can be any length; a signature
             ;; summarizes it, bounded as the docstring beside it is.  The
             ;; signature's own " ..." follows, so no marker of its own.
             (if (and variable-p
                      (> (length text) *variable-value-max-chars*))
                 (string-right-trim " " (subseq text 0 *variable-value-max-chars*))
                 text)))
         (doc (%truncate-doc (%definition-docstring form kind)))
         ;; Use ~S to preserve colon for keyword qualifiers
         (qual-str (when qualifiers (format nil "~{~S~^ ~}" qualifiers)))
         (spelling (if name (%definition-name-text name) "")))
    (format nil "(~(~A~) ~A ~@[~A ~]~A ...~@[ ;; ~A~])"
            head spelling qual-str args-display doc)))

(defparameter *definition-name-max-chars* 80
  "Characters of a definition's name shown in the collapsed line that
%COLLAPSE-NAMED-FORM gives it; a name can be a list of any length.")

(defun %collapse-named-form (form)
  "Collapse FORM, a definition whose head is not one of the nine
%COLLAPSE-DEF-FORM knows, to (HEAD NAME ...): deftest, define-condition,
deftype, defpackage, a project's define-* and the like (issue #261).  They are
the forms %DEFINITION-NAMES names, and NAME is the same text, so what the
overview shows is what name_pattern matches.  Only for those nine is the third
element known to be a lambda list, so nothing after the name is shown.  A name
longer than *DEFINITION-NAME-MAX-CHARS* is cut at the last space before the
limit, so the cut never leaves part of a token that reads as another; the
signature's own \" ...\" follows, so the cut gets no marker of its own."
  (let* ((text (%definition-name-text (second form)))
         (shown (if (> (length text) *definition-name-max-chars*)
                    (let ((space (position #\Space text :from-end t
                                                         :end *definition-name-max-chars*)))
                      (subseq text 0 (if (and space (plusp space))
                                         space
                                         *definition-name-max-chars*)))
                    text)))
    (format nil "(~(~A~) ~A ...)" (car form) shown)))

(defun %collapse-generic (form)
  "Summarize FORM, a top-level form that is not a definition: a list by its
head, anything else printed whole -- with circle notation when it is circular,
as a head such as #1=(a . #1#) or a vector #1=#(a #1#) can be."
  (let ((*print-circle* (circular-p form)))
    (cond
      ((consp form)
       (format nil "(~(~A~) ...)" (car form)))
      (t (prin1-to-string form)))))

(defun %comment-node-p (node)
  (and (typep node 'cst-node)
       (eq (cst-node-kind node) :skipped)
       (let ((reason (cst-node-value node)))
         (or (eq reason :block-comment)
             (eq reason :s-expression-comment)
             (and (consp reason) (eq (car reason) :line-comment))))))

(defun %node-source-text (node text)
  "Return NODE's own span of TEXT, exactly as it appears in the file."
  (subseq text (cst-node-start node) (cst-node-end node)))

(defun %comment-text (node text)
  "Return the text of comment NODE as it appears in TEXT."
  (%node-source-text node text))

(defun %line-number-width (line-count)
  (max 1 (length (write-to-string line-count))))

(defun %add-line-numbers (text start-line width)
  (with-output-to-string (out)
    (with-input-from-string (stream text)
      (loop for line = (read-line stream nil nil)
            while line
            for idx from start-line do
              (format out "~VD: ~A~%" width idx line)))))

(defun %collapse-whitespace-runs (text)
  "Return TEXT with each run of whitespace made a single space, trimmed."
  (string-trim " " (cl-ppcre:regex-replace-all "\\s+" text " ")))

(defun %feature-spans-text (text spans)
  "Return the feature expressions SPANS, (START . END) pairs into TEXT, each as
written with its whitespace made single spaces, separated by a space."
  (format nil "~{~A~^ ~}"
          (mapcar (lambda (span)
                    (%collapse-whitespace-runs (subseq text (car span) (cdr span))))
                  spans)))

(defun %feature-prefix-display (text start &optional end)
  "Return the #+/#- feature expressions written in front of the form at START in
TEXT, each as written (its whitespace made single spaces) and separated by a
space, or NIL when there are none.  A form read under them carries no trace of
them, so a collapsed signature printed from it would read as unconditional.
With END, the end of the node the form is read as, they are the expressions of
the form that ends there.  Both parse passes split a skipped form off the node
after it (%SPLIT-SWALLOWED-TWINS, %PASS-FEATURE-CONDITIONALS), but not where
they cannot -- under a readtable that reads #+ its own way, or behind an
expression that does not read again -- so a node can still start at the # of a
skipped form; the forms after it are then walked to the one that is the node's,
whose own expressions they are (NIL when it has none)."
  (flet ((suppressed-end (from)
           (ignore-errors
            (let ((*read-suppress* t)
                  (*read-eval* nil)
                  (*readtable* *standard-readtable*))
              (nth-value 1 (read-from-string text t nil
                                             :start from
                                             :preserve-whitespace t))))))
    (loop
      (multiple-value-bind (form-start spans) (%feature-prefix-end text start)
        (when (null end)
          (return (and spans (%feature-spans-text text spans))))
        (let ((form-end (suppressed-end form-start)))
          (cond ((or (null form-end) (> form-end end)) (return nil))
                ((= form-end end)
                 (return (and spans (%feature-spans-text text spans))))
                ;; A skipped form, not the node's: walk on to the next one.
                (t (let ((next (%skip-blank-and-comments text form-end)))
                     (when (>= next end) (return nil))
                     (setf start next)))))))))

(defparameter *skipped-form-max-chars* 80
  "Characters of a form the reader skipped shown in its collapsed line.")

(defun %format-skipped-feature-form (node source-text line-width)
  "Return the collapsed line for NODE, a form skipped for its feature expression
(%SKIPPED-FEATURE-NODE-P): its expressions and the start of its text, said to be
unread.  It was never read, so it has no signature to print, only its text."
  (let* ((start (cst-node-start node))
         (form-start (%feature-prefix-end source-text start))
         (form-text (%collapse-whitespace-runs
                     (subseq source-text (min form-start (cst-node-end node))
                             (cst-node-end node)))))
    (format nil "~VD: ~@[~A ~]~A  [not read: its feature expression is false in this ~
                 server~@[, whose *features* ~A~]]"
            line-width (cst-node-start-line node)
            (%feature-prefix-display source-text start)
            (if (> (length form-text) *skipped-form-max-chars*)
                (concatenate 'string
                             (string-right-trim
                              " " (subseq form-text 0 (- *skipped-form-max-chars* 4)))
                             " ...")
                form-text)
            (feature-verdict (cst-node-value node)))))

(defun %indent-numbered-lines (text)
  "Return TEXT, lines numbered \"N: ...\", with two spaces put after each
number's colon: a definition listed inside a wrapper, under it."
  (format nil "~{~A~^~%~}"
          (mapcar (lambda (line)
                    (let ((colon (search ": " line)))
                      (if colon
                          (concatenate 'string (subseq line 0 (+ colon 2)) "  "
                                       (subseq line (+ colon 2)))
                          line)))
                  (uiop:split-string (string-right-trim '(#\Newline) text)
                                     :separator '(#\Newline)))))

(defun %format-lisp-form (node source-text name-scanner content-scanner
                          line-width)
  "Return three values: display string, whether NODE (or a definition listed
inside it) was expanded, and whether a name of it matched NAME-SCANNER.

A wrapper (*WRAPPER-HEADS*: eval-when, progn, macrolet, with-upgradability ...)
shown collapsed is followed by the definitions directly inside it, one line
each, indented under it and named as top-level ones are, so name_pattern finds
them and expands the one that matches (issue #322).

An expanded form is echoed from SOURCE-TEXT rather than re-printed from the
CST, because three things depend on the text being what is on disk:

  - lisp-patch-form matches old_text as raw, whitespace-sensitive text, so an
    agent copying an expanded line out of here has to get the file's own
    characters back or the patch reports \"not found\";
  - the per-line numbers only line up with the file while the line breaks do,
    and a re-print reflows them, silently shifting every number after the
    reflow onto the wrong line;
  - comments sitting inside a form survive, where re-printing dropped them.

Collapsed forms are still printed, since a signature is a summary rather than
a quotation, and so is the CONTENT-SCANNER's subject: matching runs against the
printed form so that content_pattern keeps matching structure rather than
whitespace."
  (let* ((form (cst-node-value node))
         (head (and (consp form) (car form)))
         ;; A package may shadow a defining macro. Select the display convention
         ;; by name, just as %DEFINITION-NAMES does. Keep the CST untouched.
         (signature-head (and (symbolp head)
                              (find head '(defun defmacro defvar defparameter defconstant
                                           defclass defstruct defgeneric defmethod)
                                    :test #'string=)))
         (names (%definition-names form))
         (full-string nil)
         (name-match (and name-scanner
                          (some (lambda (n) (scan name-scanner n)) names)))
         (content-match (and content-scanner
                             (let ((repr (or full-string
                                             (setf full-string (%form->string form)))))
                               (scan content-scanner repr))))
         (expand? (or name-match content-match (eq head 'in-package)))
         (start-line (cst-node-start-line node))
         ;; An expanded form is echoed with its prefix; a collapsed one is
         ;; printed from the form as read, which has none.
         (prefix (and (not expand?)
                      (%feature-prefix-display source-text (cst-node-start node)
                                               (cst-node-end node))))
         (display (cond
                    (expand?
                     (%add-line-numbers (%node-source-text node source-text)
                                        start-line line-width))
                    ;; %COLLAPSE-DEF-FORM walks the form's spine, so a dotted
                    ;; (defun . foo) or a circular (defmethod m . #1=(:a . #1#))
                    ;; is summarized below instead.
                    ((and signature-head (consp (cdr form)) (ignore-errors (list-length form)))
                     (format nil "~VD: ~@[~A ~]~A" line-width start-line prefix
                             (%collapse-def-form form signature-head)))
                    ((eq head 'in-package)
                     (%form->string form))
                    ;; Any other definition is named, as name_pattern sees it.
                    (names
                     (format nil "~VD: ~@[~A ~]~A" line-width start-line prefix
                             (%collapse-named-form form)))
                    (t (format nil "~VD: ~@[~A ~]~A" line-width start-line prefix
                               (%collapse-generic form)))))
         (child-expanded nil)
         (child-matched nil))
    (when (and (not expand?) (%wrapper-head-p head))
      (let ((lines
              (loop for child in (wrapper-definitions node)
                    when (%definition-names (cst-node-value child))
                      collect (multiple-value-bind (line expanded matched)
                                  (%format-lisp-form child source-text name-scanner
                                                     content-scanner line-width)
                                (when expanded (setf child-expanded t))
                                (when matched (setf child-matched t))
                                ;; An expanded child is echoed verbatim, so its
                                ;; text can be copied into a patch's old_text;
                                ;; only a collapsed line is indented under the
                                ;; wrapper.
                                (if expanded
                                    (string-right-trim '(#\Newline) line)
                                    (%indent-numbered-lines line))))))
        (when lines
          (setf display (format nil "~A~{~%~A~}" display lines)))))
    (values display (or expand? child-expanded) (or name-match child-matched))))

(defun %line-stats (text)
  "Return three values: source lines, comment lines, and blank lines for TEXT."
  (let ((source 0)
        (comment 0)
        (blank 0))
    (with-input-from-string (stream text)
      (loop for line = (read-line stream nil nil)
            while line do
              (incf source)
              (let* ((trimmed (string-trim '(#\Space #\Tab #\Return #\Newline) line))
                     (empty? (string= trimmed "")))
                (cond
                  (empty? (incf blank))
                  ((and (> (length trimmed) 0)
                        (or (char= (char trimmed 0) #\;)
                            (and (>= (length trimmed) 2)
                                 (char= (char trimmed 0) #\#)
                                 (char= (char trimmed 1) #\|))
                            (and (>= (length trimmed) 2)
                                 (char= (char trimmed 0) #\|)
                                 (char= (char trimmed 1) #\#))))
                   (incf comment))))))
    (values source comment blank)))

(defun %format-forms-read-past (text start source-path name-scanner content-scanner
                                line-width &key package-name)
  "List the forms of TEXT after START, the end of an (in-readtable ...) form
naming a readtable this process lacks, reading them without it: the standard
syntax, with the reader errors Eclector can recover from recovered from (an
unknown dispatch macro such as #@ is skipped).  Returns (DISPLAY COUNT), or NIL
when nothing after START reads even so.  The forms keep their file line
numbers: TEXT before START is blanked rather than cut.  They are read and
printed in PACKAGE-NAME, the package in effect at START (the blanked text
holds no IN-PACKAGE to find it by), or in the package SOURCE-PATH's text
declares when START is 0.  They may be shown inexactly, which DISPLAY's first
line says, and no editing tool reaches them -- the editing tools stop at the
declaration.  When the recovered read itself stops again (a second unknown
in-readtable, a reader error recovery cannot pass), DISPLAY ends saying where."
  (let ((padded (let ((copy (copy-seq text)))
                  (loop for i from 0 below (min start (length copy))
                        unless (char= (char copy i) #\Newline)
                          do (setf (char copy i) #\Space))
                  copy)))
    (multiple-value-bind (nodes again)
        (handler-case
            (if package-name
                ;; SOURCE-PATH too: the file's own defpackage is found through
                ;; it, which the walk under the project root does not reach for
                ;; a file outside it.
                (parse-top-level-forms padded :initial-package package-name
                                              :source-path source-path :recover t)
                (parse-top-level-forms padded :source-path source-path :recover t))
          (error (e) (values nil e)))
      (let* ((count 0)
             ;; Symbols print as the main listing prints them: in the file's
             ;; package, followed through its IN-PACKAGE forms.
             (*package* (or (let ((name (or package-name
                                            (extract-in-package-name-from-text text))))
                              (and name (find-package name)))
                            *package*))
             (last-node nil)
             (display
               (with-output-to-string (out)
                 (dolist (node nodes)
                   (cond
                     ((and (typep node 'cst-node) (eq (cst-node-kind node) :expr))
                      (incf count)
                      (setf last-node node)
                      (let ((package (find-package
                                      (or (%in-package-form-p (cst-node-value node)) ""))))
                        (when package
                          (setf *package* package)))
                      (write-string (ensure-trailing-newline
                                     (%format-lisp-form node text name-scanner
                                                        content-scanner line-width))
                                    out))
                     ((%skipped-feature-node-p node)
                      (write-string (ensure-trailing-newline
                                     (%format-skipped-feature-form node text line-width))
                                    out)))))))
        (when (plusp count)
          (list (format nil "--- Read ~:[past the in-readtable without it~;with recovery~] ~
                             (unknown reader macros skipped), so these may be shown ~
                             inexactly; lisp-edit-form cannot reach them ---~%~A~
                             ~@[~%--- The listing stops again after line ~D: ~A ---~]"
                        (zerop start)
                        (string-right-trim '(#\Newline) display)
                        (and again (cst-node-end-line last-node))
                        (and again (sanitize-condition-text again)))
                count))))))

(defun %format-lisp-file (text name-scanner content-scanner include-comments
                          comment-context &key readtable source-path)
  "Render TEXT, the Lisp source at SOURCE-PATH, in collapsed form.
Returns two values: the display string and the meta hash.
A file whose parse signals (the Eclector pass yields no forms at all from a
file that does not parse) is reported through SIGNAL-FILE-UNPARSEABLE, so the
caller sees the same delimiter diagnosis and recovery path as the editing
tools. When the lenient CL-reader pass (after an IN-READTABLE switch, or under
READTABLE) stops early instead, PARSE-TOP-LEVEL-FORMS returns the forms it
read plus the error as a second value: those forms are rendered, and the same
guidance is appended below them, because a prefix shown without a word about
where it stops would read as the whole file. Meta then carries \"unparseable\"
and, when the diagnosis names it, \"unparseable_from_line\"."
  ;; Ignore only a leading byte order mark in the collapsed view. The raw
  ;; reader still returns it and subsequent lines keep their source numbers.
  (when (and (plusp (length text)) (char= (char text 0) (code-char #xfeff)))
    (setf text (subseq text 1)))
  (multiple-value-bind (source-lines-count comment-lines blank-lines)
      (%line-stats text)
    (let ((document
            (handler-case
                (parse-source-document text :readtable readtable :source-path source-path)
              (error (e)
                (let ((condition (make-file-unparseable-condition source-path text e
                                                                  :readtable readtable
                                                                  :read-only t)))
                  ;; Recovery can list forms past a comma error even when
                  ;; the write guard allows a repair. A delimiter failure
                  ;; loses structure and an over-deep file cannot be read.
                  (unless (or readtable (%delimiter-failure-p e) (typep e 'lisp-nesting-limit))
                    (let ((past (%format-forms-read-past text 0 source-path name-scanner
                                                         content-scanner
                                                         (%line-number-width
                                                          source-lines-count))))
                      (when past
                        (let ((meta (make-hash-table :test #'equal)))
                          (setf (gethash "total_forms" meta) 0
                                (gethash "expanded_forms" meta) 0
                                (gethash "comment_lines" meta) comment-lines
                                (gethash "blank_lines" meta) blank-lines
                                (gethash "source_lines" meta) source-lines-count
                                (gethash "unparseable" meta) t
                                (gethash "forms_read_past" meta) (second past))
                          ;; Where the parse stopped, when that is known.
                          (let ((line (or (getf (file-unparseable-diagnosis condition) :line)
                                          (first (file-unparseable-unreadable-dispatch
                                                  condition)))))
                            (when line
                              (setf (gethash "unparseable_from_line" meta) line)))
                          (return-from %format-lisp-file
                            (values (format nil "NOTE: the file does not parse as written, so ~
                                                 it is listed read with recovery; why is said ~
                                                 at the end.~%~A~%~%~A~%"
                                            (first past) (file-unparseable-message condition))
                                    meta))))))
                  (error condition))))))
      (let* ((nodes (document-nodes document))
             (swallowed (document-read-error document))
             (line-width (%line-number-width source-lines-count))
             (expanded 0)
             (name-matches 0)
             (total-forms 0)
             (*package* *package*)
             (display
              (with-output-to-string (out)
                (let ((pending-comments nil))
                  (dolist (node nodes)
                    (cond
                      ((and include-comments (%comment-node-p node))
                       (let ((comment
                              (ensure-trailing-newline
                               (%comment-text node text))))
                         (cond
                           ((string= comment-context "all")
                            (write-string comment out))
                           ((string= comment-context "preceding")
                            (push comment pending-comments)))))
                      ((and (typep node 'cst-node)
                            (eq (cst-node-kind node) :expr))
                       (incf total-forms)
                       (when (and include-comments pending-comments)
                         (dolist (comment (nreverse pending-comments))
                           (write-string comment out))
                         (setf pending-comments nil))
                       (multiple-value-bind (line expanded? name-matched?)
                           (%format-lisp-form node text name-scanner
                                              content-scanner line-width)
                         (when expanded? (incf expanded))
                         (when name-matched? (incf name-matches))
                         (write-string (ensure-trailing-newline line) out))
                       ;; Track in-package to set *package* for correct
                       ;; symbol printing of subsequent forms.
                       (let* ((form (cst-node-value node))
                              (head (and (consp form) (car form))))
                         (when (and (symbolp head)
                                    (string= (symbol-name head) "IN-PACKAGE")
                                    (consp (cdr form)))
                           (let* ((designator (second form))
                                  (pkg-name
                                   (cond ((stringp designator) designator)
                                         ((symbolp designator)
                                          (symbol-name designator)))))
                             (when pkg-name
                               (let ((pkg (find-package pkg-name)))
                                 (when pkg
                                   (setf *package* pkg))))))))
                      ;; Not read, so not counted, but listed: a definition
                      ;; for another implementation is still in the file.
                      ((%skipped-feature-node-p node)
                       (when (and include-comments pending-comments)
                         (dolist (comment (nreverse pending-comments))
                           (write-string comment out))
                         (setf pending-comments nil))
                       (write-string (ensure-trailing-newline
                                      (%format-skipped-feature-form node text line-width))
                                     out))
                      (t (setf pending-comments nil))))
                  (when (and include-comments
                             (string/= comment-context "none")
                             pending-comments)
                    (dolist (comment (nreverse pending-comments))
                      (write-string comment out))))))
             (meta (make-hash-table :test #'equal)))
        (setf (gethash "total_forms" meta) total-forms
              (gethash "expanded_forms" meta) expanded
              (gethash "name_matches" meta) name-matches
              (gethash "comment_lines" meta) comment-lines
              (gethash "blank_lines" meta) blank-lines
              (gethash "source_lines" meta) source-lines-count)
        (if swallowed
            ;; The lenient pass stopped early: say so under what it could
            ;; show, with the same guidance the editing tools give.
            (let* ((condition (make-file-unparseable-condition
                               source-path text swallowed
                               :readtable readtable
                               :editable-prefix (and nodes t)
                               :read-only t))
                   (diagnosis (file-unparseable-diagnosis condition))
                   (from-line (or (getf diagnosis :unclosed-form-line)
                                  (getf diagnosis :line)))
                   (last-node (car (last nodes)))
                   (stop-line (or from-line
                                  (if last-node (1+ (cst-node-end-line last-node)) 1)))
                   ;; Recover the remaining outline without the unavailable readtable.
                   (past (and (typep swallowed 'readtable-unavailable)
                              (eq (readtable-unavailable-origin swallowed) :source)
                              last-node
                              (%format-forms-read-past
                               text (cst-node-end last-node) source-path
                               name-scanner content-scanner line-width
                               ;; The package in effect where the listing
                               ;; stopped: the last IN-PACKAGE read before it.
                               :package-name
                               (let ((name nil))
                                 (dolist (node nodes name)
                                   (when (and (typep node 'cst-node)
                                              (eq (cst-node-kind node) :expr))
                                     (let ((in (%in-package-form-p (cst-node-value node))))
                                       (when in (setf name in))))))))))
              (setf (gethash "unparseable" meta) t
                    (gethash "unparseable_from_line" meta) stop-line)
              (when past
                (setf (gethash "forms_read_past" meta) (second past)))
              (values (format nil "~A~%~A~@[~%~%~A~]~%~%~A~%"
                              ;; At the top: a listing that stops partway must
                              ;; not read as the whole file.
                              (format nil "NOTE: the parse stops at line ~D of ~D, so ~
                                           ~:[the forms after it are not listed~;~
                                           the forms after it are listed below, read ~
                                           without the readtable~]; why is said at ~
                                           the end."
                                      stop-line source-lines-count past)
                              (string-right-trim '(#\Newline) display)
                              (and past (first past))
                              (file-unparseable-message condition))
                      meta))
            (values (if (and (zerop total-forms) (zerop (length display)))
                        (format nil "No top-level forms in this file.~%")
                        display)
                    meta))))))

(defun %read-lines-slice (pathname offset limit)
  "Return three values: sliced text, truncated?, and total line count."
  (with-open-file (in pathname :direction :input :element-type 'character)
    (let ((lines '())
          (count 0)
          (line-idx 0)
          (hit-limit nil))
      (loop for line = (read-line in nil :eof)
            until (eq line :eof) do
              (when (>= line-idx offset)
                (when (or (null limit) (< count limit))
                  (push line lines)
                  (incf count))
                (when (and limit (>= count limit))
                  (setf hit-limit t)
                  (return)))
              (incf line-idx))
      (when hit-limit
        (incf line-idx)
        (loop for line = (read-line in nil :eof)
              until (eq line :eof) do (incf line-idx)))
      (let ((total line-idx))
        (values (format nil "~{~A~%~}" (nreverse lines))
                total)))))

(defun %text-filter-with-context (pathname scanner limit)
  "Return two values: filtered text and truncated flag."
  (with-open-file (in pathname :direction :input :element-type 'character)
    (let ((lines (coerce (loop for line = (read-line in nil :eof)
                               until (eq line :eof)
                               collect line)
                         'vector)))
      (let ((len (length lines))
            (context *text-context-lines*)
            (selected '())
            (seen (make-hash-table :test #'eql))
            (truncated nil))
        (loop for idx from 0 below len
              for line = (aref lines idx) do
                (when (and (not truncated) (scan scanner line))
                  (loop for j from (max 0 (- idx context))
                        below (min len (+ idx context 1)) do
                          (unless (gethash j seen)
                            (setf (gethash j seen) t)
                            (push (format nil "~4D: ~A" (1+ j) (aref lines j)) selected)
                            (when (and limit (>= (length selected) limit))
                              (setf truncated t)
                              (return))))))
        (values (format nil "~{~A~%~}" (nreverse selected)) truncated)))))

(defun %lisp-read-file-content (resolved collapsed name-scanner content-scanner offset line-limit
                                 include-comments comment-context &key readtable)
  "Return three values for RESOLVED: the content string, the meta hash and the
mode name. The collapsed Lisp branch refuses a read cut at the fs cap (a
prefix of a valid file would only yield a misleading delimiter diagnosis) and
otherwise defers to %FORMAT-LISP-FILE, which signals FILE-UNPARSEABLE-ERROR
for a file that does not parse."
  (cond
    ((and collapsed (lisp-source-path-p resolved))
     (multiple-value-bind (text truncated file-length) (fs-read-file resolved)
       (when truncated
         (error "~A exceeds the read limit (~@[~D bytes, ~]only ~D characters read), ~
                 so the collapsed view cannot be built from it. Read a region with ~
                 collapsed=false (offset and limit are lines), or split the file."
                (file-namestring resolved) file-length (length text)))
       (multiple-value-bind (display meta-table)
           (%format-lisp-file text name-scanner content-scanner include-comments
                              comment-context
                              :source-path resolved
                              :readtable readtable)
         (values display meta-table "lisp-collapsed"))))
    ((not collapsed)
     (multiple-value-bind (text total)
         (%read-lines-slice resolved (or offset 0) line-limit)
       (let* ((meta (make-hash-table :test #'equal))
              (start-line (1+ (or offset 0)))
              (end-line (min (+ (or offset 0) line-limit) total))
              (footer (when (< end-line total)
                        (format nil "[Showing lines ~D-~D of ~D. ~
                                     Use offset=~D to read more.]~%"
                                start-line end-line total end-line)))
              (eof-msg (when (and (string= text "") (> (or offset 0) 0))
                         (format nil "[Offset ~D is past end of file (~D total line~:P).]~%"
                                 (or offset 0) total)))
              (content (cond
                         (footer (concatenate 'string text footer))
                         (eof-msg eof-msg)
                         (t text))))
         (setf (gethash "truncated" meta) (if footer t nil)
               (gethash "total_lines" meta) total)
         (values content meta "raw"))))
    ((and content-scanner (not (lisp-source-path-p resolved)))
     (multiple-value-bind (text truncated)
         (%text-filter-with-context resolved content-scanner line-limit)
       (let ((meta (make-hash-table :test #'equal)))
         (setf (gethash "truncated" meta) truncated)
         (values text meta "text-filtered"))))
    (t
     (multiple-value-bind (text total)
         (%read-lines-slice resolved (or offset 0) line-limit)
       (let* ((meta (make-hash-table :test #'equal))
              (start-line (1+ (or offset 0)))
              (end-line (min (+ (or offset 0) line-limit) total))
              (footer (when (< end-line total)
                        (format nil "[Showing lines ~D-~D of ~D. ~
                                     Use offset=~D to read more.]~%"
                                start-line end-line total end-line)))
              (content (if footer
                           (concatenate 'string text footer)
                           text)))
         (setf (gethash "truncated" meta) (if footer t nil)
               (gethash "total_lines" meta) total)
         (values content meta
                 (if (lisp-source-path-p resolved)
                     "lisp-snippet"
                     "text-snippet")))))))

(defun lisp-read-file (path &key (collapsed t) name-pattern content-pattern offset limit
                            (include-comments nil) (comment-context "preceding") readtable)
  "Read PATH with Lisp-aware collapsed formatting.
When COLLAPSED is true, NAME-PATTERN or CONTENT-PATTERN expand matching forms,
and INCLUDE-COMMENTS controls whether preceding or all comments are kept based
on COMMENT-CONTEXT.

READTABLE, if provided, specifies a named-readtable designator (e.g., :interpol-syntax)
to use for parsing the file. This is useful for files that use custom reader macros
without an explicit IN-READTABLE form.

Returns a hash-table payload with keys \"content\", \"path\", \"mode\", and \"meta\"."
  (unless (stringp path)
    (error 'arg-validation-error :arg-name "path" :message "path must be a string"))
  (when (zerop (length path))
    (error 'arg-validation-error :arg-name "path" :message "path must not be empty"))
  (unless (member collapsed '(t nil))
    (error 'arg-validation-error :arg-name "collapsed" :message "collapsed must be boolean"))
  (unless (member include-comments '(t nil))
    (error 'arg-validation-error :arg-name "include_comments"
           :message "include-comments must be boolean"))
  (unless (member comment-context '("preceding" "all" "none") :test #'string=)
    (error 'arg-validation-error :arg-name "comment_context"
           :message "comment-context must be \"preceding\", \"all\", or \"none\""))
  (when (and offset (not (integerp offset)))
    (error 'arg-validation-error :arg-name "offset"
           :message "offset must be an integer when provided"))
  (when (and offset (< offset 0))
    (error 'arg-validation-error :arg-name "offset" :message "offset must be non-negative"))
  (when (and limit (not (integerp limit)))
    (error 'arg-validation-error :arg-name "limit"
           :message "limit must be an integer when provided"))
  (when (and limit (<= limit 0))
    (error 'arg-validation-error :arg-name "limit"
           :message "limit must be a positive integer when provided"))
  (let ((resolved (fs-resolve-read-path path))
        (line-limit (or limit *default-line-limit*))
        (name-scanner (%compile-scanner name-pattern "name_pattern"))
        (content-scanner (%compile-scanner content-pattern "content_pattern")))
    (multiple-value-bind (content meta mode)
        (%lisp-read-file-content resolved collapsed name-scanner content-scanner
                                 offset line-limit include-comments comment-context
                                 :readtable readtable)
      (let ((payload (make-hash-table :test #'equal)))
        ;; Distinguish a name pattern with no matches from the unfiltered outline.
        (when (and name-pattern (hash-table-p meta)
                   (eql 0 (gethash "name_matches" meta)))
          (setf content (format nil "NOTE: no definition's name matches name_pattern ~S; ~
                                     the whole outline follows.~%~A"
                                name-pattern content)))
        (setf (gethash "content" payload) content
              (gethash "path" payload) (normalize-path-for-display resolved)
              (gethash "mode" payload) mode
              (gethash "meta" payload) meta)
        payload))))

(define-tool "lisp-read-file"
  :description "Read a file with Lisp-aware collapsed view to save context window tokens.
ALWAYS prefer this tool over 'fs-read-file' when reading .lisp or .asd files,
unless you need exact raw bytes.
Use 'name_pattern' to locate specific definitions (e.g., functions, classes)
without reading the entire file.
Use 'collapsed=true' (default) to see only signatures, or 'collapsed=false'
for full source.
A form expanded by name_pattern or content_pattern is echoed from the file
verbatim, comments inside it included, and each 'NNN:' prefix is that line of
the file -- so text copied out of an expanded form can be used directly as
lisp-patch-form's 'old_text', which matches raw text exactly. Collapsed
signature lines are printed rather than quoted, as is the form
content_pattern matches against.  A collapsed line starts with the #+/#- feature
expressions written in front of its form, a variable's value is cut at 80
characters, and a form the reader skipped because its feature expression is
false in the server (the other implementation's twin) is listed by the start of
its text, marked [not read ...]; it is never expanded and not counted in
total_forms.  Read it with collapsed=false.  This holds for a file read by the
CL reader too (with readtable, or after an in-readtable), as long as its
readtable reads #+ and #- the standard way.
When reading in raw mode (collapsed=false) and output is truncated, a
'[Showing lines A-B of N. Use offset=B to read more.]' footer is appended
to guide pagination. Use the suggested offset value in a follow-up call.
A file that does not parse cannot be collapsed: the error names the broken
form, the likely fix and the recovery path (the same diagnosis lisp-check-parens
and lisp-edit-form give). Raw mode still works on such a file."
  :args ((path :type :string :required t
               :description "Project-relative path, or an absolute path under the project,
a registered ASDF source tree or a dependency loaded with load-system in
this session's live worker")
         (collapsed :type :boolean :default t
                    :description "When true (default) collapse Lisp definitions to signatures")
         (name_pattern :type :string
                       :description "Regex to match definition names to expand (CL-PPCRE syntax),
matched against the displayed name. Ordinary symbols are lowercase, escaped ones keep their
case and bars. A string name keeps its double quotes, so (define-tool \"x\"
...) is matched by ^\"x\"$, and a list name is matched as the collapsed line shows it, so
(defun (setf foo) ...) is matched by ^\\(setf foo\\)$. Ignored when collapsed=false")
         (content_pattern :type :string
                          :description "Regex to match form bodies or text lines to expand. Ignored
when collapsed=false")
         (offset :type :integer
                 :description "0-based line offset; used when collapsed=false, and for a non-Lisp
file read without content_pattern")
         (limit :type :integer
                :description "Maximum lines to return; defaults to 500. The collapsed view of a Lisp
file is not limited")
         (readtable :type :string
                    :description "Named-readtable designator for files using custom reader macros.
Supports both keyword style ('interpol-syntax') and package-qualified style
('pokepay-syntax:pokepay-syntax'). NOTE: When specified, the standard CL reader
is used instead of Eclector, which means comments are NOT preserved."))
  :body
  ;; Mirrors lisp-macroexpand's tool body: a file that does not parse is an
  ;; expected operational failure whose guidance is multi-line and long, so
  ;; it is presented as its own message instead of behind define-tool's
  ;; generic "Internal error during ..." wrapper, which reads as a cl-mcp bug
  ;; and invites a retry.
  ;;
  ;; ARG-VALIDATION-ERROR is a subtype of ERROR and MUST stay listed first:
  ;; HANDLER-CASE takes the first matching clause, so the ERROR clause below
  ;; would otherwise catch validation failures and strip them of the
  ;; protocol-aware treatment define-tool's own handler gives them.
  (handler-case
      (let ((file-result
              (lisp-read-file path
                              :collapsed collapsed
                              :name-pattern name_pattern
                              :content-pattern content_pattern
                              :offset offset
                              :limit limit
                              :readtable (%parse-readtable-designator readtable))))
        ;; Preserve the Lisp API's NIL flag and the collapsed view's absent key.
        (let ((meta (gethash "meta" file-result)))
          (multiple-value-bind (truncated present-p) (gethash "truncated" meta)
            (when present-p
              (setf (gethash "truncated" meta) (json-bool truncated))))
          (result id
                  (make-ht "content" (text-content (gethash "content" file-result))
                           "text" (gethash "content" file-result)
                           "path" (gethash "path" file-result)
                           "mode" (gethash "mode" file-result)
                           "meta" meta))))
    (arg-validation-error (e)
      (tool-error id (validation-message e)
                  :protocol-version (protocol-version state)))
    (file-unparseable-error (e)
      (tool-error id (sanitize-for-json (princ-to-string e))
                  :protocol-version (protocol-version state)))
    (error (e)
      (let ((msg (sanitize-for-json
                  (sanitize-error-message (format nil "~A" e)))))
        (if (and (protocol-version state)
                 (string>= (protocol-version state) "2025-11-25"))
            (result id (make-ht "content" (text-content msg) "isError" t))
            (rpc-error id -32603 msg))))))
