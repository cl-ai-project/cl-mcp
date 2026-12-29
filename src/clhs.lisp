;;;; src/clhs.lisp --- Common Lisp HyperSpec lookup tool

(uiop:define-package #:cl-mcp/src/clhs
  (:use #:cl)
  (:import-from #:cl-mcp/src/utils/input-error #:reject-input)
  (:import-from #:cl-mcp/extension-api)
  (:import-from #:cl-mcp/src/log
                #:log-event)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result #:text-content)
  (:import-from #:cl-mcp/src/tools/define-tool
                #:define-tool)
  (:export #:clhs-lookup))

(in-package #:cl-mcp/src/clhs)

;;; ---------------------------------------------------------------------------
;;; Symbol Map Cache
;;; ---------------------------------------------------------------------------

(defvar *clhs-symbol-map* nil
  "Hash table mapping uppercase symbol names to relative HyperSpec paths.")

(defvar *clhs-root* nil
  "Cached HyperSpec root directory pathname.")

(defun %ensure-clhs-loaded ()
  "Ensure the :clhs library is loaded. Signals an error on failure."
  (unless (find-package :clhs)
    (cond
      ((find-package :ql)
       (handler-case
           (progn
             (log-event :info "clhs" "action" "loading :clhs library via Quicklisp")
             (funcall (find-symbol "QUICKLOAD" :ql) :clhs :silent t))
         (error (c)
           (error "Failed to load :clhs library via Quicklisp: ~A" c))))
      ((asdf:find-system :clhs nil)
       (handler-case
           (progn
             (log-event :info "clhs" "action" "loading :clhs library via ASDF")
             (asdf:load-system :clhs))
         (error (c)
           (error "Failed to load :clhs library via ASDF: ~A" c))))
      (t
       (error "The :clhs library is not available. ~
               Install it via Quicklisp (ql:quickload :clhs) or ~
               make it findable by ASDF.")))))

(defun %load-symbol-map ()
  "Load the symbol map from HyperSpec Data/Map_Sym.txt.
If the HyperSpec is not installed locally, attempts to install it first."
  (%ensure-clhs-loaded)
  (let* ((root (funcall (find-symbol "HYPERSPEC-ROOT" :clhs)))
         (map-file (merge-pathnames "Data/Map_Sym.txt" root))
         (table (make-hash-table :test 'equalp)))
    ;; If HyperSpec not installed locally, try to install it
    (unless (probe-file map-file)
      (log-event :info "clhs" "action" "HyperSpec not found locally, attempting installation")
      (handler-case
          (let ((install-fn (find-symbol "INSTALL-CLHS-USE-LOCAL" :clhs)))
            (when (and install-fn (fboundp install-fn))
              (funcall install-fn)
              ;; Update root after installation
              (setf root (funcall (find-symbol "HYPERSPEC-ROOT" :clhs))
                    map-file (merge-pathnames "Data/Map_Sym.txt" root))))
        (error (c)
          (log-event :warn "clhs" "action" "auto-install failed" "error" (princ-to-string c)))))
    ;; Final check - error if still not available
    (unless (probe-file map-file)
      (error "HyperSpec symbol map not found at ~A. ~
              Auto-installation failed. Please run (clhs:install-clhs-use-local) ~
              manually in your REPL to install the HyperSpec locally."
             map-file))
    (with-open-file (s map-file)
      (loop for symbol = (read-line s nil)
            for path = (read-line s nil)
            while (and symbol path)
            do (setf (gethash symbol table) path)))
    (setf *clhs-root* root
          *clhs-symbol-map* table)
    (log-event :info "clhs" "action" "loaded symbol map" "count" (hash-table-count table))
    table))

(defun %get-symbol-map ()
  "Return the symbol map, loading it if necessary."
  (or *clhs-symbol-map* (%load-symbol-map)))

(defun %get-clhs-root ()
  "Return the HyperSpec root, ensuring it is loaded."
  (%get-symbol-map)
  *clhs-root*)

(defun %section-parts (section-string)
  "Return the strings between the dots of SECTION-STRING, the empty ones included."
  (uiop:split-string section-string :separator "."))

(defun %section-to-filename (section-string)
  "Convert a section number like '22.3.1' to a filename like '22_ca.htm'.
Each subsection letter corresponds to a=1, b=2, c=3, etc.
Chapter numbers are zero-padded to 2 digits (e.g., 7 -> 07); appendix A is 27.
Returns NIL for a number no section can have, such as '22.0', '22.' or '22..3'."
  (let ((parts (mapcar (lambda (part) (parse-integer part :junk-allowed t))
                       (%section-parts (cl-ppcre:regex-replace
                                        "^A(?=\\.|$)" section-string "27")))))
    (when (and parts
               (every #'identity parts)
               (<= 1 (first parts) 27)
               (every (lambda (n) (<= 1 n 26)) (rest parts)))
      (format nil "~2,'0D_~{~A~}.htm"
              (first parts)
              (mapcar (lambda (n) (code-char (+ (char-code #\a) (1- n))))
                      (rest parts))))))

(defun %section-local-path (section-string)
  "Return the absolute local file path for a section number, or NIL if not found."
  (let ((filename (%section-to-filename section-string))
        (root (%get-clhs-root)))
    (when (and filename root)
      (let ((path (merge-pathnames (format nil "Body/~A" filename) root)))
        (when (probe-file path)
          (namestring path))))))

(defvar *section-titles* nil
  "Cons of a HyperSpec root and its section titles, as %SECTION-TITLES returns them.")

(defun %read-section-title (path)
  "Return (NUMBER . TITLE) from the heading of the section page at PATH, or NIL."
  (with-open-file (s path :external-format :latin-1)
    (loop for line = (read-line s nil)
          while line
          when (cl-ppcre:register-groups-bind (number title)
                   ("^((?:\\d+|A(?=\\.))(?:\\.\\d+)*)\\.? (.*?)</H2>" line)
                 (cons number (cl-ppcre:regex-replace-all "<[^>]+>" title "")))
            return it)))

(defun %section-titles ()
  "Return an alist from section number to title for every local section page."
  (let ((root (%get-clhs-root)))
    (unless (and *section-titles* (equal root (car *section-titles*)))
      (setf *section-titles*
            (cons root
                  (when root
                    (loop for path in (directory (merge-pathnames "Body/*.htm" root))
                          for title = (and (cl-ppcre:scan "^\\d\\d_[a-z]*$"
                                                          (pathname-name path))
                                           (%read-section-title path))
                          when title collect title)))))
    (cdr *section-titles*)))

(defun %describe-section (number)
  "Return NUMBER followed by its title when that is known."
  (format nil "~A~@[ ~A~]" number
          (cdr (assoc number (%section-titles) :test #'string=))))

(defun %section-not-found-message (section-string)
  "Say that SECTION-STRING does not exist and name the sections nearest to it."
  (let* ((parts (%section-parts section-string))
         (parent (loop for count from (1- (length parts)) downto 1
                       for number = (format nil "~{~A~^.~}" (subseq parts 0 count))
                       when (%section-local-path number) return number))
         (children (when parent
                     (loop for n from 1 to 26
                           for number = (format nil "~A.~D" parent n)
                           when (%section-local-path number) collect number))))
    (format nil "Section ~A not found in local HyperSpec index. ~
                 ~:[Chapters are numbered 1 to 26; the appendix is A.~;~
                 ~:*Nearest existing section: ~A~
                 ~:[ (it has no subsections)~;~:*~%Its subsections:~{~%  ~A~}~]~]"
            section-string
            (and parent (%describe-section parent))
            (mapcar #'%describe-section children))))

(defun %section-number-p (string)
  "Return T if STRING looks like a section number (e.g., '22.3', 'A', 'A.1.3')."
  (and (cl-ppcre:scan "^(?:[aA](?:\\.[0-9.]*)?|[0-9][0-9.]*)\\z" string) t))

(defun %canonical-section (section-string)
  "Return SECTION-STRING without final dots and with appendix A numbered as printed.
The appendix is in files numbered 27, so '27.1.3' and 'a.1.3' are both 'A.1.3'."
  (cl-ppcre:regex-replace "^(?:27|[aA])(?=\\.|$)" (string-right-trim "." section-string) "A"))

(defun clhs-lookup-section (section-string &key (include-content t) brief offset note)
  "Look up a section number (e.g., '22.3') in the local HyperSpec.
OFFSET and NOTE are as for %ADD-PAGE-TEXT.  Returns a hash table with:
  - section: The section number, as %CANONICAL-SECTION gives it
  - url: The file:// URL of the page
  - source: 'local'
  - content: Extracted text content (when INCLUDE-CONTENT is true)
A section that does not exist gives an isError result naming the nearest ones."
  (let* ((section (%canonical-section section-string))
         (path (%section-local-path section)))
    (cond
      (path
       (let ((result (make-ht "section" section
                              "url" (format nil "file://~A" path)
                              "source" "local")))
         (when include-content
           (%add-page-text result path :brief brief :offset offset :note note))
         result))
      (t
       (log-event :warn "clhs" "action" "section not found locally"
                  "section" section)
       (make-ht "content" (text-content (%section-not-found-message section))
                "isError" t)))))
;;; ---------------------------------------------------------------------------
;;; URL and Path Resolution
;;; ---------------------------------------------------------------------------

(defun %canonical-name (query)
  "Return the symbol map's name for QUERY, or NIL when it has none.
A quote, a CL package prefix and missing earmuffs do not prevent a match."
  (let* ((table (%get-symbol-map))
         (bare (cl-ppcre:regex-replace "^(?:#?')?(?:(?:CL|COMMON-LISP)::?)?"
                                       (string-upcase (%trim query)) ""))
         (earmuffed (format nil "*~A*" bare)))
    (cond ((string= "" bare) nil)
          ((gethash bare table) bare)
          ((gethash earmuffed table) earmuffed))))

(defun %trim (string)
  "Return STRING without surrounding whitespace."
  (string-trim '(#\Space #\Tab #\Newline #\Return) string))

(defun %symbol-relative-path (symbol-name)
  "Return the relative path (e.g., 'Body/m_loop.htm') for SYMBOL-NAME, or NIL."
  (let* ((name (%canonical-name symbol-name))
         (raw-path (and name (gethash name (%get-symbol-map)))))
    (when raw-path
      ;; Map_Sym.txt contains paths like "../Body/m_loop.htm"
      ;; We need to strip the "../" prefix
      (if (and (>= (length raw-path) 3)
               (string= "../" raw-path :end2 3))
          (subseq raw-path 3)
          raw-path))))

(defun %symbol-local-path (symbol-name)
  "Return the absolute local file path for SYMBOL-NAME, or NIL."
  (let ((relative (%symbol-relative-path symbol-name)))
    (when relative
      (namestring (merge-pathnames relative (%get-clhs-root))))))

(defun %page-url (relative)
  "Return the URL of the page at RELATIVE, a path below the HyperSpec root.
It is a file:// URL for a page that is installed, or an http:// URL otherwise."
  (let ((path (merge-pathnames relative (%get-clhs-root))))
    (if (probe-file path)
        (format nil "file://~A" (namestring path))
        (format nil "http://www.lispworks.com/documentation/HyperSpec/~A" relative))))

;;; ---------------------------------------------------------------------------
;;; Names with several entries
;;; ---------------------------------------------------------------------------

(defparameter *entry-kinds*
  '("Function" "Accessor" "Macro" "Special Operator" "Constant Variable" "Variable"
    "Declaration" "System Class" "Condition Type" "Type" "Type Specifier" "Restart"
    "Symbol" "Glossary Entry")
  "Kinds of HyperSpec entry, the one to show first when a name has several first.")

(defun %name-entries (name)
  "Return the entries of NAME as an alist from kind to relative path.
NIL unless NAME's page is one that only lists links to its entries (Body/a_*.htm),
as for SETF or LIST.  The preferred entry comes first."
  (let* ((relative (%symbol-relative-path name))
         (path (and relative (merge-pathnames relative (%get-clhs-root))))
         (entries '()))
    (when (and path (eql 0 (search "Body/a_" relative)) (probe-file path))
      (cl-ppcre:do-register-groups (file kind)
          ("<LI><A HREF=\"([^\"]+)\">([^<]+)</A>"
           (uiop:read-file-string path :external-format :latin-1))
        (push (cons kind (format nil "Body/~A" file)) entries))
      (stable-sort (nreverse entries) #'<
                   :key (lambda (entry)
                          (or (position (car entry) *entry-kinds* :test #'string=)
                              (length *entry-kinds*)))))))

(defun %entry-query (name kind)
  "Return the query that selects NAME's entry of KIND."
  (format nil "~(~A (~A)~)" name kind))

(defun %split-entry-query (query)
  "Return the name and kind that QUERY, such as 'setf (macro)', selects, or NIL."
  (cl-ppcre:register-groups-bind (word kind)
      ("^(\\S+)\\s+\\(?([^()]+)\\)?$" (%trim query))
    (let* ((name (%canonical-name word))
           (entry (and name (assoc (%trim kind) (%name-entries name)
                                   :test #'string-equal))))
      (when entry
        (values name (car entry))))))

;;; ---------------------------------------------------------------------------
;;; HTML Text Extraction
;;; ---------------------------------------------------------------------------

(defconstant +brief-max-chars+
  1500
  "Character limit for brief mode when no Description heading is found.
Covers Syntax + Arguments for most entries and the introductory
paragraph of section pages.")

(defparameter *page-max-chars* 8000
  "Most characters of a page's text returned by one lookup.")

(defun %extract-text-from-html (path &key brief (start 0))
  "Extract the plain text of the HTML file at PATH, or NIL if there is no file.
When BRIEF is true, stop before the Description section.  If no
Description heading is found (e.g. section pages), the result is the
+BRIEF-MAX-CHARS+ characters of the text from START."
  (unless (probe-file path) (return-from %extract-text-from-html nil))
  (with-open-file (s path :external-format :latin-1)
    (let* ((in-script nil)
           (in-style nil)
           (hit-description nil)
           (text
             (with-output-to-string (out)
               (loop for line = (read-line s nil)
                     while line
                     do (let ((text line))
                          (when (search "<script" text :test #'char-equal)
                            (setf in-script t))
                          (when (search "</script>" text :test #'char-equal)
                            (setf in-script nil)
                            (setf text ""))
                          (when (search "<style" text :test #'char-equal)
                            (setf in-style t))
                          (when (search "</style>" text :test #'char-equal)
                            (setf in-style nil)
                            (setf text ""))
                          (unless (or in-script in-style)
                            (setf text (cl-ppcre:regex-replace-all "<[^>]+>" text ""))
                            (setf text (cl-ppcre:regex-replace-all "&lt;" text "<"))
                            (setf text (cl-ppcre:regex-replace-all "&gt;" text ">"))
                            (setf text (cl-ppcre:regex-replace-all "&amp;" text "&"))
                            (setf text (cl-ppcre:regex-replace-all "&quot;" text "\""))
                            (setf text (cl-ppcre:regex-replace-all "&nbsp;" text " "))
                            (setf text (cl-ppcre:regex-replace-all "&#\\d+;" text ""))
                            ;; Collapse multiple spaces
                            (setf text (cl-ppcre:regex-replace-all "  +" text " "))
                            (let ((trimmed (string-trim '(#\Space #\Tab) text)))
                              ;; In brief mode, stop at Description section
                              (when (and brief
                                         (>= (length trimmed) 12)
                                         (string-equal trimmed "Description:" :end1 12))
                                (setf hit-description t)
                                (return))
                              (when (plusp (length trimmed))
                                (write-line trimmed out)))))))))
      ;; Brief cap: only when no Description heading was found (section pages)
      (if (and brief (not hit-description))
          (subseq text start (min (length text) (+ start +brief-max-chars+)))
          text))))

(defun %window-end (text offset)
  "Return where a lookup of TEXT from OFFSET stops: at a line's end if it is cut."
  (let ((limit (+ offset *page-max-chars*)))
    (if (>= limit (length text))
        (length text)
        (let ((newline (position #\Newline text :start offset :end limit :from-end t)))
          (if newline (1+ newline) limit)))))

(defun %headings-after (text start)
  "Return (HEADING . OFFSET) for each part of a page that begins at or after START."
  (let ((headings '()))
    (cl-ppcre:do-matches (from to "(?m)^(?!For example)[A-Z][A-Za-z]+(?: [A-Za-z]+){0,3}:$" text
                               (nreverse headings)
                               :start start)
      (push (cons (subseq text from (1- to)) from) headings))))

(defun %cut-notice (text offset end)
  "Say which part of TEXT was shown and which offsets lead to the rest."
  (format nil "~%[Showing characters ~D-~D of ~D. Read on with offset=~D.~
               ~@[ Later parts: ~{~A~^, ~}.~]]"
          offset end (length text) end
          (loop for (heading . start) in (%headings-after text end)
                collect (format nil "~A: offset=~D" heading start))))

(defun %add-page-text (result path &key brief offset note (start 0))
  "Set RESULT's content to the text of the page at PATH, and return RESULT.
OFFSET is the caller's place to read from and START the default for it.  NOTE is
put before the text.  When text is left after the part shown, it ends with a
notice and RESULT gets a next_offset.  A BRIEF text ignores OFFSET."
  (let ((text (or (%extract-text-from-html path :brief brief :start start)
                  (return-from %add-page-text result)))
        (offset (cond (brief 0) (offset) (t start))))
    (unless (<= 0 offset (max 0 (1- (length text))))
      (reject-input "offset ~D is ~:[negative~;past the end of this page (~D characters)~]."
                    offset (plusp offset) (length text)))
    (let* ((end (%window-end text offset))
           (cut (< end (length text))))
      (when cut
        (setf (gethash "next_offset" result) end))
      (setf (gethash "content" result)
            (text-content (format nil "~@[~A~%~%~]~A~@[~A~]"
                                  note
                                  (subseq text offset end)
                                  (and cut (%cut-notice text offset end))))))
    result))

;;; ---------------------------------------------------------------------------
;;; Main Lookup Function
;;; ---------------------------------------------------------------------------

(defparameter *loop-keyword-sections*
  '(("6.1.2.1" "for" "as" "and")
    ("6.1.2.1.1" "from" "downfrom" "upfrom" "to" "downto" "upto" "below" "above" "by")
    ("6.1.2.1.2" "in")
    ("6.1.2.1.3" "on")
    ("6.1.2.1.4" "=" "then")
    ("6.1.2.1.5" "across")
    ("6.1.2.1.6" "being" "each" "the" "of" "using"
     "hash-key" "hash-keys" "hash-value" "hash-values")
    ("6.1.2.1.7" "symbol" "symbols" "present-symbol" "present-symbols"
     "external-symbol" "external-symbols")
    ("6.1.2.2" "with")
    ("6.1.3" "collect" "collecting" "append" "appending" "nconc" "nconcing"
     "count" "counting" "into" "maximize" "maximizing" "minimize" "minimizing" "sum" "summing")
    ("6.1.4" "repeat" "while" "until" "always" "never" "thereis")
    ("6.1.5" "do" "doing" "return")
    ("6.1.6" "if" "when" "unless" "else" "end" "it")
    ("6.1.7.1" "named")
    ("6.1.7.2" "initially" "finally")
    ("6.1.1.7" "of-type"))
  "LOOP keywords by the section that describes them.
A keyword that also names a standard symbol (COUNT, WHEN) finds the symbol's page
unless the query has a colon, as in ':count'.")

(defparameter *format-directive-sections*
  '((#\C . "22.3.1.1") (#\% . "22.3.1.2") (#\& . "22.3.1.3") (#\| . "22.3.1.4")
    (#\~ . "22.3.1.5") (#\R . "22.3.2.1") (#\D . "22.3.2.2") (#\B . "22.3.2.3")
    (#\O . "22.3.2.4") (#\X . "22.3.2.5") (#\F . "22.3.3.1") (#\E . "22.3.3.2")
    (#\G . "22.3.3.3") (#\$ . "22.3.3.4") (#\A . "22.3.4.1") (#\S . "22.3.4.2")
    (#\W . "22.3.4.3") (#\_ . "22.3.5.1") (#\I . "22.3.5.3") (#\/ . "22.3.5.4")
    (#\T . "22.3.6.1") (#\< . "22.3.6.2") (#\> . "22.3.6.3") (#\* . "22.3.7.1")
    (#\[ . "22.3.7.2") (#\] . "22.3.7.3") (#\{ . "22.3.7.4") (#\} . "22.3.7.5")
    (#\? . "22.3.7.6") (#\( . "22.3.8.1") (#\) . "22.3.8.2") (#\P . "22.3.8.3")
    (#\; . "22.3.9.1") (#\^ . "22.3.9.2") (#\Newline . "22.3.9.3"))
  "Sections of the FORMAT directives, by the character that names the directive.")

(defun %loop-keyword-section (query)
  "Return the section describing the LOOP keyword QUERY, or NIL."
  (let ((keyword (string-left-trim ":" (%trim query))))
    (car (find-if (lambda (row) (member keyword (rest row) :test #'string-equal))
                  *loop-keyword-sections*))))

(defun %next-format-directive (string start)
  "Return the FORMAT directive at or after START in STRING, or NIL if none is left.
The values are its character, whether it has a colon, and the position after it.
Parameters and the function name of '~/name/' are skipped, so the colon of '~':a',
the second tilde of '~~' and a tilde in such a name do not count."
  (multiple-value-bind (from end group-starts group-ends)
      (cl-ppcre:scan "(?s)~((?:'.|[-+\\d,vV#:@])*)(/[^/]*/?|.)" string :start start)
    (when from
      (let ((prefix (subseq string (aref group-starts 0) (aref group-ends 0))))
        (values (char string (aref group-starts 1))
                (and (find #\: (cl-ppcre:regex-replace-all "(?s)'." prefix "")) t)
                end)))))

(defun %logical-block-p (string start)
  "Return T if the ~< that ends at START in STRING is closed by ~:>, not by ~>."
  (let ((depth 1)
        (position start))
    (loop
      (multiple-value-bind (name colon end) (%next-format-directive string position)
        (case name
          ((nil) (return nil))
          (#\< (incf depth))
          (#\> (when (zerop (decf depth))
                 (return colon))))
        (setf position end)))))

(defun %format-directive-section (query)
  "Return the section describing the FORMAT directive QUERY begins with, or NIL.
'~Newline', as %FORMAT-DIRECTIVE-TABLE prints it, means a tilde and a newline."
  (let ((text (cl-ppcre:regex-replace "(?i)^(~[:@]*)newline\\s*$"
                                      (string-left-trim " " query)
                                      (format nil "\\1~%"))))
    (when (eql 0 (search "~" text))
      (multiple-value-bind (name colon end) (%next-format-directive text 0)
        (cond ((null name) nil)
              ((or (and (char= name #\>) colon)
                   (and (char= name #\<) (%logical-block-p text end)))
               "22.3.5.2")
              (t (cdr (assoc name *format-directive-sections* :test #'char-equal))))))))

(defun %format-directive-table ()
  "Return the table of FORMAT directives that opens FORMAT's own page.
That page refers to section 22.3 as a whole and names no directive's section."
  (flet ((row (directive section)
           ;; A title reads 'Tilde Left-Brace: Iteration'; the directive says the first half.
           (format nil "~A ~A~@[ ~A~]" directive section
                   (let ((title (cdr (assoc section (%section-titles) :test #'string=))))
                     (and title (cl-ppcre:regex-replace "^Tilde [^:]+: " title ""))))))
    (format nil "[FORMAT directives and the sections that describe them. ~
                 Look one up with query='~~{' or query='22.3.7.4'.~{~%~A~}]"
            (loop for (name . section) in *format-directive-sections*
                  collect (row (if (char= name #\Newline) "~Newline" (format nil "~~~C" name))
                               section)
                  when (char= name #\>)
                    collect (row "~:>" "22.3.5.2")))))

(defun %edit-distance (a b)
  "Return the number of single-character edits that turn A into B."
  (let ((row (loop for j from 0 to (length b) collect j)))
    (loop for x across a
          for i from 1
          do (setf row (loop with left = i
                             for y across b
                             for (diagonal above) on row
                             collect left into next
                             do (setf left (min (1+ left) (1+ above)
                                                (+ diagonal (if (char= x y) 0 1))))
                             finally (return (append next (list left))))))
    (car (last row))))

(defun %words (string)
  "Return the words of STRING, upcased; hyphens belong to a word."
  (remove "" (cl-ppcre:split "[^A-Z0-9*+-]+" (string-upcase string)) :test #'string=))

(defun %similar-names (query)
  "Return up to five symbol map names that QUERY may have meant, best first."
  (let* ((words (%words query))
         (joined (format nil "~{~A~^-~}" words))
         (allowed (max 1 (floor (length joined) 4)))
         (scored '()))
    (flet ((offer (name score) (push (cons score name) scored)))
      (when (rest words)
        (dolist (word words)
          (let ((name (and (>= (length word) 4) (%canonical-name word))))
            (when name (offer name 1)))))
      (loop for name being the hash-keys of (%get-symbol-map)
            for distance = (if (<= (abs (- (length name) (length joined))) allowed)
                               (%edit-distance joined name)
                               most-positive-fixnum)
            do (cond ((<= distance allowed) (offer name distance))
                     ((and (>= (length joined) 4) (search joined name))
                      (offer name (+ allowed (- (length name) (length joined))))))))
    (let ((names (remove-duplicates
                  (mapcar #'cdr (sort scored (lambda (a b)
                                               (or (< (car a) (car b))
                                                   (and (= (car a) (car b))
                                                        (string< (cdr a) (cdr b)))))))
                  :test #'string= :from-end t)))
      (subseq names 0 (min 5 (length names))))))

(defun %sections-titled (query)
  "Return up to five section numbers whose titles hold every main word of QUERY."
  (let ((words (remove-if (lambda (word)
                            (or (< (length word) 3)
                                (member word '("AND" "THE" "FOR" "EXAMPLE" "EXAMPLES")
                                        :test #'string=)))
                          (%words query))))
    (when words
      (loop for (number . title) in (%section-titles)
            when (every (lambda (word) (search word title :test #'char-equal)) words)
              collect number into numbers
            finally (return (subseq numbers 0 (min 5 (length numbers))))))))

(defun %reject-unknown-query (query)
  "Signal that QUERY names nothing in the HyperSpec, with what it may have meant."
  (let ((names (%similar-names query))
        (sections (%sections-titled query)))
    (reject-input "No HyperSpec entry found for '~A'.~
                   ~@[ Did you mean ~{'~(~A~)'~^, ~}?~]~
                   ~@[ Sections with these words: ~{~A~^; ~}.~]~
                   ~:[~; Verify it is a standard Common Lisp symbol or valid ~
                   section number.~]"
                  query names (mapcar #'%describe-section sections)
                  (not (or names sections)))))

(defun %lookup-name (name kind &key include-content brief offset)
  "Return the HyperSpec fields of NAME, a symbol map name.
KIND selects one of several entries; without it the preferred one is shown,
with a note naming the others.  FORMAT's page opens with a table of directives."
  (let* ((entries (%name-entries name))
         (entry (if kind (assoc kind entries :test #'string=) (first entries)))
         (relative (if entry (cdr entry) (%symbol-relative-path name)))
         (path (merge-pathnames relative (%get-clhs-root)))
         (local (probe-file path))
         (others (loop for (other) in entries
                       unless (string= other (car entry))
                         collect (%entry-query name other)))
         (result (make-ht "symbol" (string-downcase name)
                          "url" (%page-url relative)
                          "source" (if local "local" "remote"))))
    (when entry
      (setf (gethash "entry" result) (car entry)
            (gethash "other_entries" result) (coerce others 'vector)))
    (when (and include-content local)
      (%add-page-text result path
                      :brief brief :offset offset
                      :start (if (equal (car entry) "Glossary Entry")
                                 (%glossary-term-start path name)
                                 0)
                      :note (cond
                              (offset nil)
                              ((and entry (null kind))
                               (format nil "[~A has several entries. This is the ~A; ~
                                            for the others use ~{query='~A'~^, ~}.]"
                                       name (car entry) others))
                              ((string= name "FORMAT") (%format-directive-table)))))
    result))

(defun %glossary-term-start (path name)
  "Return the offset of NAME's definition in the glossary page at PATH, or 0."
  (or (cl-ppcre:scan (format nil "(?mi)^~A [a-z]+\\."
                             (cl-ppcre:quote-meta-chars name))
                     (%extract-text-from-html path))
      0))

(defun %lookup-query (query &key (include-content t) brief offset)
  "Resolve QUERY and return its HyperSpec fields and optional text content.
An OFFSET of 0, the documented default, is the same as none, and BRIEF ignores it."
  (when (or brief (eql offset 0))
    (setf offset nil))
  (flet ((name (name &optional kind)
           (%lookup-name name kind :include-content include-content
                                   :brief brief :offset offset))
         (section (number &optional note)
           (clhs-lookup-section number :include-content include-content
                                       :brief brief :offset offset
                                       :note (and (null offset) note))))
    (let (found kind)
      (cond
        ((%section-number-p query) (section query))
        ((setf found (%canonical-name query)) (name found))
        ((setf (values found kind) (%split-entry-query query)) (name found kind))
        ((setf found (%format-directive-section query))
         (section found (format nil "[FORMAT directive ~A: section ~A.]"
                                (%trim query) found)))
        ((eql 0 (search "~" (%trim query)))
         (reject-input "No FORMAT directive found in '~A'. Section 22.3 lists them ~
                        (query='22.3')."
                       query))
        ((setf found (%loop-keyword-section query))
         (section found (format nil "[~:@(~A~) is a LOOP keyword: section ~A. ~
                                     query='loop' has the whole syntax.]"
                                (string-left-trim ":" (%trim query)) found)))
        (t (%reject-unknown-query query))))))

;;; ---------------------------------------------------------------------------
;;; Tool Definition
;;; ---------------------------------------------------------------------------

(define-tool "clhs-lookup"
  :group :clhs
  :description "Look up a symbol or section in the Common Lisp HyperSpec (ANSI standard).

Accepts:
- Symbol names: 'loop', 'handler-case', '*print-pretty*'
- Section numbers: '22.3', '3.1.2', 'A.1.3' (auto-detected by digit.digit pattern)
- FORMAT directives: '~A', '~{' and LOOP keywords: 'maximize', 'across'
- One entry of a name that has several: 'list (system class)'

Use this tool when you need:
- Exact syntax for complex macros (LOOP, FORMAT, SETF)
- Standard behavior guarantees and edge cases
- Following cross-references like 'See Section 22.3'

A name with several entries (LIST, SETF, ERROR) returns the operator's page and
names the queries for the others.  'format' opens with a table of its directives
and their sections.  A query that is not found is answered with
similar names and sections.

The page text comes from the local HyperSpec, at most 8000 characters a call.
A longer page ends with a [Showing characters ...] line that gives the offset to
read on from and the offsets of later parts such as Examples. A section number
must exist there (no remote fallback); a symbol missing locally gets only a
remote URL. When there is no page text -- include_content=false, or that remote
case -- the URL is in the JSON 'url' field only, not in the content text."
  :args ((query :type :string :required t
                :description "Symbol name, section number, FORMAT directive or LOOP keyword")
         (include_content :type :boolean :required nil :default t
                          :description "Include extracted text content (default: true)")
         (brief :type :boolean :required nil
                :description "When true, return only Syntax and Arguments sections (compact).
Omits Description, Examples, Notes for token efficiency. A page with no Description
heading (a section page) is cut to 1500 characters instead.")
         (offset :type :integer :required nil
                 :description "0-based character of the page text to start from, as given
by the notice on a page that was cut. Ignored with brief."))
  :body
  (result id (clhs-lookup query :include-content include_content
                                :brief brief :offset offset)))
