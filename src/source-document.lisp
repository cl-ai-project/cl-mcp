;;;; src/source-document.lisp

(defpackage #:cl-mcp/src/source-document
  (:use #:cl)
  (:import-from #:cl-mcp/src/source-lexer #:mask-script-header #:map-code-characters)
  (:documentation "Source coordinates and standard-syntax spans for one version of a text.")
  (:export #:source-document #:make-source-document #:document-text
           #:document-nodes #:document-read-error #:document-position
           #:document-line-bounds #:document-list-spans #:document-slice
           #:source-span #:make-source-span #:span-start #:span-end
           #:span-start-line #:span-end-line #:span-unterminated-p
           #:line-starts #:line-number-at #:wrapper-name-p))

(in-package #:cl-mcp/src/source-document)

(defstruct (source-document
            (:conc-name document-)
            (:constructor %make-document (text starts nodes read-error)))
  "One source version. Treat the supplied text and any CST nodes as read-only."
  (text "" :type string :read-only t)
  (starts (make-array 1 :element-type 'fixnum :initial-element 0)
          :type (simple-array fixnum (*)) :read-only t)
  (nodes nil :type list :read-only t)
  (read-error nil :read-only t))

;; DEFSTRUCT has no portable per-slot docstring syntax. Document the readers.
(setf (documentation 'document-text 'function)
      "Original source characters, including any CRLF pairs. Treat as read-only."
      (documentation 'document-starts 'function)
      "Vector of zero-based offsets for the starts of successive lines."
      (documentation 'document-nodes 'function)
      "Top-level CST nodes in source order, or NIL for a lexical document."
      (documentation 'document-read-error 'function)
      "Condition that stopped a partial read, or NIL when no such error was recorded.")

(defstruct (source-span (:conc-name span-))
  "Half-open character range. Line numbers are one-based and inclusive."
  (start 0 :type fixnum :read-only t)
  (end 0 :type fixnum :read-only t)
  (start-line 1 :type fixnum :read-only t)
  (end-line 1 :type fixnum :read-only t)
  (unterminated-p nil :type boolean :read-only t))

(setf (documentation 'span-start 'function)
      "Zero-based character offset at the start of the span."
      (documentation 'span-end 'function)
      "Exclusive character offset at the end of the span."
      (documentation 'span-start-line 'function)
      "One-based line number where the span starts."
      (documentation 'span-end-line 'function)
      "One-based line number of the last line in the span."
      (documentation 'span-unterminated-p 'function)
      "True for a lexical list still open at the end of the document.")

(defun line-starts (text)
  "Return the character offset of each line start, including an empty final line."
  (let ((starts (make-array (1+ (count #\Newline text))
                            :element-type 'fixnum :initial-element 0))
        (line 0))
    (loop for ch across text for i from 0
          when (char= ch #\Newline)
            do (setf (aref starts (incf line)) (1+ i)))
    starts))

(defun line-number-at (starts offset)
  "Find the one-based line containing OFFSET in a LINE-STARTS index."
  (declare (type (simple-array fixnum (*)) starts))
  (let ((lo 0) (hi (length starts)))
    (loop for mid = (floor (+ lo hi) 2)
          while (< (1+ lo) hi)
          do (if (<= (aref starts mid) offset)
                 (setf lo mid)
                 (setf hi mid)))
    (1+ lo)))

(defun make-source-document (text &key parser)
  "Index TEXT without invoking a reader. When supplied by the CST layer, PARSER
receives the line index and returns the nodes and any partial read error."
  (let ((starts (line-starts text)))
    (multiple-value-bind (nodes read-error) (when parser (funcall parser starts))
      (%make-document text starts nodes read-error))))

(defun document-position (document offset)
  "Return the one-based line and column of character OFFSET, including EOF."
  (unless (and (integerp offset) (<= 0 offset (length (document-text document))))
    (error "Offset ~D is outside the document." offset))
  (let* ((starts (document-starts document))
         (line (line-number-at starts offset)))
    (values line (1+ (- offset (aref starts (1- line)))))))

(defun document-line-bounds (document line)
  "Return the start and exclusive end of LINE, excluding its newline."
  (let ((starts (document-starts document)))
    (values (aref starts (1- line))
            (if (< line (length starts))
                (1- (aref starts line))
                (length (document-text document))))))

(defun document-slice (document span)
  "Copy the exact source characters covered by SPAN from DOCUMENT."
  (subseq (document-text document) (span-start span) (span-end span)))

(defun wrapper-name-p (name)
  "True for the uppercase symbol name of a wrapper whose direct definitions we expose."
  (and (member name
               '("EVAL-WHEN" "PROGN" "MACROLET" "SYMBOL-MACROLET" "LET" "LET*"
                 "LOCALLY" "FLET" "LABELS" "WITH-UPGRADABILITY" "COMPILER-LET")
               :test #'string=)
       t))

(defun document-list-spans (document)
  "Return the spans of top-level lists in DOCUMENT, including any unfinished last list.
Use the same standard-syntax traversal as delimiter diagnostics and patch checks."
  (let ((content (mask-script-header (document-text document)))
        (forms nil)
        (depth 0)
        start-pos start-line)
    (flet ((visit (ch idx line col)
             (declare (ignore col))
             (case ch
               (#\(
                (when (zerop depth)
                  (setf start-pos idx start-line line))
                (incf depth))
               (#\)
                (when (and (plusp depth) (zerop (decf depth)))
                  (push (make-source-span :start start-pos :end (1+ idx)
                                          :start-line start-line :end-line line)
                        forms))))))
      (let ((end-line (nth-value 2 (map-code-characters content #'visit))))
        (when (plusp depth)
          ;; As for a closed list, END-LINE is the last line holding content.
          (when (char= (char content (1- (length content))) #\Newline)
            (decf end-line))
          (push (make-source-span :start start-pos :end (length content)
                                  :start-line start-line :end-line end-line
                                  :unterminated-p t)
                forms))))
    (nreverse forms)))
