;;;; src/utils/sanitize.lisp

(defpackage #:cl-mcp/src/utils/sanitize
  (:use #:cl)
  (:import-from #:cl-ppcre
                #:regex-replace-all)
  (:import-from #:yason)
  (:import-from #:cl-mcp/src/utils/bounded-stream
                #:call-with-output-prefix)
  (:import-from #:cl-mcp/src/utils/printing
                #:bounded-princ-to-string)
  (:export #:sanitize-for-json
           #:sanitize-error-message
           #:sanitize-condition-text
           #:transport-safe-json
           #:write-json-control-escape
           #:decode-json-text
           #:encode-json-text
           #:encode-json-line
           #:json-encoding-error
           #:copy-stack-string
           #:json-number-p))

(in-package #:cl-mcp/src/utils/sanitize)

(defun %string-needs-sanitizing-p (string)
  "Return true if STRING contains a C0 control to filter or DEL."
  (declare (type string string) (optimize (speed 3) (safety 1)))
  (loop for i fixnum from 0 below (length string)
        for code fixnum = (char-code (char string i))
        thereis (or (and (< code 32)
                         (not (= code 9))   ; tab
                         (not (= code 10))  ; newline
                         (not (= code 13))) ; carriage return
                    (= code 127))))

(defun sanitize-for-json (string)
  "Filter terminal controls from STRING for display.
Strips ANSI/ECMA-48 escape sequences (CSI, OSC, DCS, SOS, PM, APC, and
2-byte sequences like SS2/SS3), C0 controls except tab, newline and carriage
return, and DEL. Preserves supplementary Unicode characters in display text.
Returns NIL when given NIL. Non-string inputs are converted via
princ-to-string then sanitized."
  (when (null string) (return-from sanitize-for-json nil))
  (unless (stringp string)
    (return-from sanitize-for-json
      (sanitize-for-json (princ-to-string string))))
  ;; Fast path: if string has no problematic characters, return as-is
  (unless (%string-needs-sanitizing-p string)
    (return-from sanitize-for-json string))
  (let ((result
         (make-array (length string) :element-type 'character :fill-pointer 0
                     :adjustable t))
        (i 0)
        (len (length string)))
    (loop while (< i len)
          do (let* ((char (char string i))
                    (code (char-code char)))
               (cond
                ;; ESC (0x1B) — dispatch on the byte following ESC per ECMA-48:
                ;;   ESC [         CSI   — params + final byte (0x40-0x7E)
                ;;   ESC ]         OSC   — until BEL or ST (ESC \)
                ;;   ESC P/X/^/_   DCS/SOS/PM/APC — until ST (ESC \)
                ;;   ESC 0x40-0x5F other 2-byte (SS2, SS3, etc.)
                ;;   ESC + non-ASCII      — preserve char, strip ESC
                ;;   ESC + other ASCII    — strip ESC only
                ((= code 27)
                 (let ((next-i (1+ i)))
                   (if (>= next-i len)
                       ;; Bare ESC at end of string — strip it
                       (incf i)
                       (let* ((next-char (char string next-i))
                              (next-code (char-code next-char)))
                         (cond
                          ;; CSI: ESC [ — consume params + final byte (0x40-0x7E)
                          ;; Non-ASCII bytes (>= 0x80) are NOT CSI parameters per ECMA-48
                          ((char= next-char #\[)
                           (setf i (+ next-i 1))
                           (loop while (and (< i len)
                                            (let ((c (char-code (char string i))))
                                              (and (< c #x80)
                                                   (not (<= #x40 c #x7e)))))
                                 do (incf i))
                           ;; Skip the final byte only if it is actually a CSI final byte
                           (when (and (< i len)
                                      (let ((c (char-code (char string i))))
                                        (<= #x40 c #x7e)))
                             (incf i)))
                          ;; OSC: ESC ] — consume until BEL (0x07) or ST (ESC \)
                          ((char= next-char #\])
                           (setf i (+ next-i 1))
                           (loop while (< i len)
                                 do (cond
                                     ((= (char-code (char string i)) 7)
                                      (incf i) (return))
                                     ((and (= (char-code (char string i)) 27)
                                           (< (1+ i) len)
                                           (char= (char string (1+ i)) #\\))
                                      (incf i 2) (return))
                                     (t (incf i)))))
                          ;; DCS/SOS/PM/APC: ESC P, ESC X, ESC ^, ESC _
                          ;; Consume until ST (ESC \)
                          ((member next-char '(#\P #\X #\^ #\_))
                           (setf i (+ next-i 1))
                           (loop while (< i len)
                                 do (cond
                                     ((and (= (char-code (char string i)) 27)
                                           (< (1+ i) len)
                                           (char= (char string (1+ i)) #\\))
                                      (incf i 2) (return))
                                     (t (incf i)))))
                          ;; Other 2-byte sequences: ESC + byte in 0x40-0x5F
                          ;; Includes SS2 (ESC N), SS3 (ESC O), etc.
                          ((<= #x40 next-code #x5f)
                           (setf i (+ next-i 1)))
                          ;; Non-ASCII after ESC — preserve the non-ASCII char,
                          ;; strip only the ESC
                          ((>= next-code #x80)
                           (incf i))
                          ;; Unknown ASCII after ESC — strip ESC only
                          (t (incf i)))))))
                ;; Preserve allowed whitespace
                ((member char '(#\Tab #\Newline #\Return))
                 (vector-push-extend char result) (incf i))
                ;; Strip control characters (0-31)
                ((< code 32) (incf i))
                ;; Strip DEL (127)
                ((= code 127) (incf i))
                ;; Pass through everything else
                (t (vector-push-extend char result) (incf i)))))
    (coerce result 'string)))

(defconstant +message-limit+ 500
  "How many characters SANITIZE-ERROR-MESSAGE returns at most.")

(defconstant +report-object-limit+ 120
  "How many characters one object may take in an error report. It fits the names
objects usually print (a method, an ASDF component), and leaves most of the 500
characters of a message to the cause.")

(defconstant +report-scan-limit+ 1000
  "How many characters an object may write before its printer is stopped. More than
+REPORT-OBJECT-LIMIT+, to have what a label inside it stands for (*CUT-TEXTS*).")

(defconstant +object-start+ (code-char #xFDD0)
  "Marks where a printed object starts: a code point Unicode keeps for such use.")

(defconstant +object-end+ (code-char #xFDD1)
  "Marks where a printed object ends.")

(defvar *mark-objects* nil
  "True while a report is printed with its objects between the two marks.")

(defvar *cut-texts* '()
  "While objects are marked, what the objects shown by type and identity wrote. The
report can label a value there and refer to it elsewhere.")

(defparameter *standard-dispatch* (copy-pprint-dispatch nil)
  "The printers %PRINT-MARKED hands over to.")

(defun %call-marked (stream function)
  "Call FUNCTION, which prints one object, between the marks if they are wanted."
  (when *mark-objects* (write-char +object-start+ stream))
  (funcall function)
  (when *mark-objects* (write-char +object-end+ stream)))

(defun %unmarked (text)
  "Return TEXT without the marks."
  (remove-if (lambda (char) (or (char= char +object-start+) (char= char +object-end+)))
             text))

(defun %print-marked (stream object)
  "Print OBJECT as the standard pretty printer does, marked."
  (%call-marked stream (lambda ()
                         (funcall (pprint-dispatch object *standard-dispatch*)
                                  stream object))))

(defun %print-report-object (stream object)
  "Print OBJECT as it prints itself, unless that takes more than
+REPORT-OBJECT-LIMIT+ characters or fails: then print its type and identity.
A class, generic function, package or file stream always keeps its name."
  (%call-marked
   stream
   (lambda ()
     (if (or (typep object '(or class generic-function package file-stream))
             ;; ~A of a condition is a report, bounded with the one it is part of.
             (and (typep object 'condition) (not *print-escape*)))
         (print-object object stream)
         (let* ((failed nil)
                (text (call-with-output-prefix
                       +report-scan-limit+
                       (lambda (out)
                         ;; PRINT-OBJECT, not WRITE: the report's circle notation
                         ;; has already met OBJECT, and would print it as a label.
                         (handler-case (print-object object out)
                           ((or error storage-condition) () (setf failed t)))))))
           (cond ((and (not failed)
                       (<= (length (%unmarked text)) +report-object-limit+))
                  (write-string text stream))
                 (t
                  (when *mark-objects* (push text *cut-texts*))
                  (print-unreadable-object (object stream :type t :identity t)))))))))

(defparameter *report-dispatch*
  (let ((table (copy-pprint-dispatch nil)))
    ;; Whatever circle notation can label.
    (set-pprint-dispatch '(not (or symbol number character)) #'%print-marked 1 table)
    (set-pprint-dispatch '(or standard-object structure-object condition)
                         #'%print-report-object 2 table)
    ;; SBCL's structure for the comma of a backquoted form, which only the standard
    ;; pretty printer shows as a comma.
    (set-pprint-dispatch 'sb-impl::comma #'%print-marked 3 table)
    table)
  "The printer of error reports only: the session's own is left alone.")

(defparameter *label-scanner*
  (cl-ppcre:create-scanner (format nil "#(\\d+)(#|=~C?)" +object-start+))
  "Matches #1#, and #1= with the mark of the object it labels, if that follows.")

(defun %next-label (text start)
  "Return the start and end of the next label in TEXT, its number, and whether it is
the #1= that comes with the object rather than the #1# that stands for it. NIL when
there is none. SBCL writes the #1= of a list inside the marks, and any other before
them. One with no mark on either side was printed past the report's own printer, and
where its object ends is not known: it is not returned."
  (loop
    (multiple-value-bind (from to registers register-ends)
        (cl-ppcre:scan *label-scanner* text :start start)
      (unless from (return nil))
      (let ((labelled-p (char/= #\# (char text (1- to)))))
        (when (or (not labelled-p)
                  (char= +object-start+ (char text (1- to)))
                  (and (plusp from) (char= +object-start+ (char text (1- from)))))
          (return (values from to
                          (parse-integer text :start (aref registers 0)
                                              :end (aref register-ends 0))
                          labelled-p))))
      (setf start to))))

(defun %note-labels (text labels)
  "Record in LABELS, by number, the printed text of each object labelled in TEXT."
  (loop with position = 0
        do (multiple-value-bind (from to number labelled-p) (%next-label text position)
             (unless from (return))
             (when labelled-p
               (let ((end (loop with depth = 1
                                for index from to below (length text)
                                for char = (char text index)
                                do (cond ((char= char +object-start+) (incf depth))
                                         ((char= char +object-end+) (decf depth)))
                                when (zerop depth) return index
                                finally (return (length text)))))
                 (setf (gethash number labels) (subseq text to end))))
             (setf position to))))

(defun %write-out-labels (text labels)
  "Return TEXT with the object itself wherever a label stands for it, or NIL if an
object holds itself or the result is longer than +MESSAGE-LIMIT+ characters."
  (let ((room +message-limit+)
        (steps 0))
    (with-output-to-string (out)
      (labels ((put (text start end)
                 (let ((part (%unmarked (subseq text start end))))
                   (when (minusp (decf room (length part)))
                     (return-from %write-out-labels nil))
                   (write-string part out)))
               (walk (text open)
                 (loop with position = 0
                       do (multiple-value-bind (from to number labelled-p)
                              (%next-label text position)
                            (unless from
                              (put text position (length text))
                              (return))
                            (put text position from)
                            (setf position to)
                            (let ((object (gethash number labels)))
                              (cond ((null object) (put text from to))
                                    ((or (member number open)
                                         (> (incf steps) +message-limit+))
                                     (return-from %write-out-labels nil))
                                    (t
                                     (walk object (cons number open))
                                     (when labelled-p
                                       (incf position (length object))))))))))
        (walk text '())))))

(defun %keep-labels (text labels)
  "Return TEXT with its labels, and with the start of the object for one whose object
is not in TEXT, having been in an object shown by type and identity."
  (let ((present (make-hash-table)))
    (%note-labels text present)
    (%unmarked
     (cl-ppcre:regex-replace-all
      "#(\\d+)#" text
      (lambda (match digits)
        (let* ((number (parse-integer digits))
               (object (and (not (gethash number present)) (gethash number labels))))
          (if object
              (let ((shown (%unmarked object)))
                (if (<= (length shown) +report-object-limit+)
                    shown
                    (concatenate 'string (subseq shown 0 +report-object-limit+) "...")))
              match)))
      :simple-calls t))))

(defun %labelled-report (object)
  "Print OBJECT's report, in which circle notation labelled something, once more, and
return it with every label written out, or with the labels if that has no end or
takes more than +MESSAGE-LIMIT+ characters."
  (let ((*mark-objects* t)
        (*cut-texts* '()))
    (let ((text (bounded-princ-to-string object))
          (labels (make-hash-table)))
      (dolist (part (cons text *cut-texts*))
        (%note-labels part labels))
      (or (%write-out-labels text labels)
          (%keep-labels text labels)))))

(defun %without-stream-section (report)
  "Return REPORT without the Stream: section SBCL appends to a reader error, and all
after it. The section has a line of its own. An object that says \"Stream:\" about
itself does not start one."
  (loop for start = (search "Stream: #<" report)
          then (search "Stream: #<" report :start2 (1+ start))
        while start
        do (let ((before (position-if-not (lambda (char) (find char '(#\Space #\Tab #\Return)))
                                          report :end start :from-end t)))
             (when (and before (char= #\Newline (char report before)))
               (return (subseq report 0 before))))
        finally (return report)))

(defun %report-text (object &key omit-unnamed-stream)
  "Return OBJECT's report, with each object it prints at length summarized and
without the Stream: section SBCL appends to a reader error.
This has to happen while the report prints: once it is text, an object's
delimiters cannot be told from those in a name.
Circle notation stays on throughout. Without it a circular object need not end,
whatever else bounds the printing: a directive with padding writes nothing until it
has printed its argument whole, and a report can lift every other bound (~@W does).
What it labels only because the report prints it twice is written out afterwards."
  (let* ((*print-pretty* t)
         (*print-readably* nil)
         ;; The session's limit on lines would cut the report short.
         (*print-lines* nil)
         (*print-pprint-dispatch* *report-dispatch*)
         (*mark-objects* nil)
         (report (bounded-princ-to-string object))
         (text (%without-stream-section
                (if (cl-ppcre:scan "#\\d+[=#]" report)
                    (%labelled-report object)
                    report))))
    (if omit-unnamed-stream
        (%without-unnamed-stream text object)
        text)))

(defun %message-line (text)
  "Return TEXT as one line of at most +MESSAGE-LIMIT+ characters, with each
#P\"...\" pathname unwrapped to the path itself."
  (let* ((paths (cl-ppcre:regex-replace-all "#P\"([^\"]*)\"" text "\\1"))
         (line (string-trim " " (cl-ppcre:regex-replace-all "\\s+" paths " "))))
    (if (> (length line) +message-limit+)
        (concatenate 'string (subseq line 0 (- +message-limit+ 3)) "...")
        line)))

(defun sanitize-error-message (msg)
  "Return MSG as one line of at most 500 characters for an error response.
Unwraps #P\"...\" pathnames, drops the Stream: section SBCL appends to reader
errors and collapses whitespace. Given a condition rather than its text, an
object that prints at length is reported by type and identity, so that it does
not use up the 500 characters before the cause. This is for legibility and hides
nothing. Text already present in MSG, including #<...> inside a name, is not
parsed as an object."
  (cond ((null msg) "")
        ;; In text the section may have lost its own line.
        ((stringp msg) (%message-line (subseq msg 0 (search "Stream: #<" msg))))
        (t (%message-line (%report-text msg)))))

(defun %without-unnamed-stream (text condition)
  "Return TEXT, CONDITION's report, without the \" on #<...>\" that names the
stream CONDITION is about, unless that is a stream on a file, whose printed form
names the file. Any other stream here is one the server made to read some text,
and says nothing to a client. (The test is not for STRING-STREAM: once its extent
has ended SBCL puts a stand-in of another type in a condition's stream slot.)"
  (let ((stream (and (typep condition 'stream-error)
                     (ignore-errors (stream-error-stream condition)))))
    (if (and (streamp stream) (not (typep stream 'file-stream)))
        ;; A filled report can break the line on either side of "on".
        (let ((name (let ((*print-readably* nil)) (prin1-to-string stream))))
          (cl-ppcre:regex-replace
           (concatenate 'string "(?<!\\s)\\s+on\\s+" (cl-ppcre:quote-meta-chars name))
           text ""))
        text)))

(defun sanitize-condition-text (condition)
  "Return CONDITION's report text fit for a client. The implementation's own
END-OF-FILE (its exact type, not a subtype) is described as \"unexpected end
of input\": its report names only the stream object that was read, often a
string stream of the server's own. A subtype with a report of its own (cst's
UNTERMINATED-SOURCE, which says what is still open) keeps that text, and
anything else reads as SANITIZE-ERROR-MESSAGE gives it, less the stream it was
read from when that is not a file (see %WITHOUT-UNNAMED-STREAM).
The report is printed within bounds (see %REPORT-TEXT): it can print an object
it was given, and one that is circular -- the reader's fixup node in the report
of a #S it could not build, say -- would otherwise print forever."
  (if (eq (type-of condition) 'end-of-file)
      "unexpected end of input"
      (%message-line (%report-text condition :omit-unnamed-stream t))))

(declaim (inline %unsendable-json-char-p))
(defun %unsendable-json-char-p (char)
  "True for a character that must not reach the transport as itself: a UTF-16
surrogate (U+D800-U+DFFF), or a control character below U+0020 other than tab,
newline and carriage return."
  (let ((code (char-code char)))
    (or (<= #xD800 code #xDFFF)
        (and (< code #x20) (/= code 9) (/= code 10) (/= code 13)))))

(defun write-json-control-escape (code stream)
  "Write CODE, a character code below #x20, to STREAM as a JSON \\u00XX escape.
The hex digits are written as characters, not by FORMAT ~X, which goes through
the printer and so through a pprint dispatch entry the session set for integers."
  (write-string "\\u00" stream)
  (write-char (char "0123456789ABCDEF" (ash code -4)) stream)
  (write-char (char "0123456789ABCDEF" (logand code 15)) stream))

(defun transport-safe-json (json)
  "Return JSON, an encoded JSON text, with every character that would break
the transport rewritten; JSON itself when it holds none.

- A lone UTF-16 surrogate (U+D800-U+DFFF) becomes U+FFFD.  Yason escapes a
  character above U+FFFF as a \\uXXXX surrogate pair, which is plain ASCII, but
  writes a lone surrogate as the character itself -- and a UTF-8 stream cannot
  encode one.  The write then signals: a worker writing to the parent died, and
  the parent writing to a client broke the HTTP response, dropped the TCP
  connection, or ended the stdio loop.  A client's JSON \"\\uDFFF\" decodes to
  one, and so does (code-char #xDFFF) in evaluated code.
- A control character below U+0020 becomes its \\u00XX escape.  Yason 0.7.x
  escapes only \\b \\f \\n \\r \\t and writes the others raw, which no JSON
  parser accepts (RFC 8259 section 7): one NUL in a repl-eval result_preview made
  the client drop the connection (#342).  Yason 0.8 escapes them itself, so on
  it this finds nothing.  Tab, newline and carriage return are left alone: every
  yason escapes them inside a string, so raw they are whitespace between tokens.

Applied to the encoded text rather than by changing yason's escaping, so it
holds for every yason version and every field whatever produced it, and leaves
the yason that a user's own code runs in the worker as it was.  It is safe
because yason writes no other character below U+0020 and no surrogate outside a
JSON string, where an escape means the same character.

One scan when there is nothing to rewrite, with the predicate open-coded (a
POSITION-IF would call it for every character); otherwise the text before the
first such character is copied whole and only the rest is gone through."
  (let ((first (loop for index from 0 below (length json)
                     when (%unsendable-json-char-p (char json index))
                       return index)))
    (if (null first)
        json
        (with-output-to-string (out)
          (write-string json out :end first)
          (loop for index from first below (length json)
                for char = (char json index)
                for code = (char-code char)
                do (cond ((<= #xD800 code #xDFFF)
                          (write-char (code-char #xFFFD) out))
                         ((and (< code #x20) (/= code 9) (/= code 10) (/= code 13))
                          (write-json-control-escape code out))
                         (t (write-char char out))))))))

(defun copy-stack-string (string)
  "Return STRING for a JSON value, copying it if its storage ends at unwind.
A displaced string may be a heap view onto a dynamic-extent array. Copy
its visible contents without keeping any part of the displacement chain."
  (if (or (sb-ext:stack-allocated-p string) (array-displacement string))
      (copy-seq string)
      string))

(defun json-number-p (object)
  "True when OBJECT is a number yason writes as a JSON number: an integer, a
finite float, or a ratio whose double-float (what yason writes for it) is
finite.  JSON has no complex, infinity or NaN -- yason has no method for a
complex and writes the other two in Lisp syntax, which no parser reads -- and a
ratio past double range signals while it is written, so a preview gives each of
those as its printed text instead (#417)."
  (flet ((finite-p (float)
           (not (or (sb-ext:float-infinity-p float) (sb-ext:float-nan-p float)))))
    (typecase object
      (integer t)
      (float (finite-p object))
      (ratio (let ((double (ignore-errors (coerce object 'double-float))))
               (and double (finite-p double))))
      (t nil))))

(define-condition json-encoding-error (error)
  ((message :initarg :message :reader json-encoding-error-message))
  (:report (lambda (condition stream)
             (format stream "JSON encoding failed: ~A"
                     (json-encoding-error-message condition))))
  (:documentation "Signalled by ENCODE-JSON-TEXT when yason cannot encode a value.
Its message is text made while the failure was still in progress, so the
condition holds nothing yason was writing to."))

(defun decode-json-text (text &key preserve-json-types key-sources)
  "Decode one JSON value from TEXT using decimal numbers, string keys and vectors.
PRESERVE-JSON-TYPES keeps booleans and null distinct for replies relayed to a client.
With KEY-SOURCES from the client nesting check, also return TEXT paired with a
table mapping each decoded object key to the start of its value in TEXT."
  (with-standard-io-syntax
    (let ((*read-eval* nil)
          ;; Older Yason uses the caller's float format. Newer releases bind their own.
          (*read-default-float-format* 'single-float)
          (yason:*parse-object-as-alist* nil)
          (yason:true 'yason:true)
          (yason:false 'yason:false)
          (value-positions (when key-sources (make-hash-table :test #'eq)))
          (keys-by-container (when key-sources (make-hash-table :test #'equal))))
      (declare (special yason:true yason:false)
               (ignorable yason:true yason:false))
      (with-input-from-string (stream text)
        (flet ((track-key (key)
                 (let ((source (gethash (file-position stream) key-sources)))
                   (if source
                       (let* ((index (cons (car source) key))
                              ;; Older Yason keeps the last value of duplicate keys. Its
                              ;; hash table may keep the first key object, so share that key.
                              (stored-key (or (gethash index keys-by-container)
                                              (setf (gethash index keys-by-container) key))))
                         (setf (gethash stored-key value-positions) (cdr source))
                         stored-key)
                       key))))
          (let ((value (yason:parse stream
                                    :object-key-fn (if key-sources #'track-key #'identity)
                                    :object-as :hash-table
                                    :json-arrays-as-vectors t
                                    :json-booleans-as-symbols preserve-json-types
                                    :json-nulls-as-keyword preserve-json-types)))
            (loop for char = (read-char stream nil)
                  while char
                  unless (find char '(#\Space #\Tab #\Newline #\Return))
                    do (error "Unexpected text after the JSON value"))
            (if key-sources
                (values value (cons text value-positions))
                value)))))))

(defparameter *wire-encoder-bindings*
  ;; Older Yason uses fixed encoders. Resolve the defaults by name only where
  ;; the corresponding setting and its implementation exist.
  (loop with literals = '(yason:true yason:false)
        for (setting encoder) in '(("*LIST-ENCODER*" "ENCODE-PLAIN-LIST-TO-ARRAY")
                                   ("*SYMBOL-ENCODER*" "ENCODE-SYMBOL-ERROR")
                                   ("*SYMBOL-KEY-ENCODER*" "ENCODE-SYMBOL-KEY-ERROR"))
        for variable = (find-symbol setting :yason)
        for default = (find-symbol encoder :yason)
        when (and variable default)
          collect variable into variables
          and collect default into defaults
        finally (return (list (append literals variables) (append literals defaults))))
  "Yason specials and their fixed encoder and literal values for wire JSON.")

(defun encode-json-text (object)
  "Return OBJECT encoded as JSON text using the wire printer and encoder settings.
Signal JSON-ENCODING-ERROR when it cannot be encoded.

yason writes an integer with PRINC, so a *PRINT-BASE* or *PRINT-RADIX* that code
of the session set globally -- a test's (setf *print-base* 16) -- put 2A or #x2A
on the wire, and the parent killed the worker for it (#416); a pprint dispatch
entry for INTEGER did the same while *PRINT-PRETTY* was true.

yason's own error holds the string stream it was writing to, which
WITH-OUTPUT-TO-STRING allocates on the stack: printing that error once the
stream is gone, as every handler of it did, was a memory fault, and the worker
ended instead of answering (#417).  The error is turned into one holding only
its text while the stream still exists."
  (handler-bind ((error (lambda (condition)
                          (unless (typep condition 'json-encoding-error)
                            (error 'json-encoding-error
                                   :message (or (ignore-errors
                                                 (sanitize-condition-text condition))
                                                (string (type-of condition))))))))
    (let ((*print-base* 10)
          (*print-radix* nil)
          ;; PRINC consults the pprint dispatch table when this is true, and
          ;; an entry the session installed for INTEGER wrote 1,234,567.
          (*print-pretty* nil))
      (destructuring-bind (variables defaults) *wire-encoder-bindings*
        (progv variables defaults
          (with-output-to-string (stream) (yason:encode object stream)))))))

(defun encode-json-line (object)
  "Return OBJECT encoded by yason as one line of JSON that every transport can
carry: ENCODE-JSON-TEXT's text through TRANSPORT-SAFE-JSON.  Every line cl-mcp
sends -- to a client, between parent and worker, or to the log -- is made here
(#344), so no send site can leave the safe path out; the parent's answers to a
client go through %ENCODE-JSON in src/protocol.lisp, which adds a fallback for
an object yason cannot encode and ends in TRANSPORT-SAFE-JSON as well."
  (transport-safe-json (encode-json-text object)))
