(uiop:define-package #:cl-mcp/src/fs-read
  (:use #:cl)
  (:import-from #:cl-mcp/src/utils/input-error #:reject-input)
  (:recycle #:cl-mcp/src/fs-read #:cl-mcp/src/fs)
  (:import-from #:cl-mcp/src/log #:log-event)
  (:import-from #:cl-mcp/src/utils/paths #:allowed-read-path)
  (:import-from #:cl-mcp/src/utils/system #:fd-count)
  (:export #:*fs-read-max-bytes*
           #:*lisp-file-unparseable-hook*
           #:*skip-external-format*
           #:%read-file-string
           #:fs-resolve-read-path
           #:fs-read-file
           #:fs-read-source-octets))

(in-package #:cl-mcp/src/fs-read)

(defparameter *fs-read-max-bytes* 1048576
  "Maximum number of characters allowed for fs-read-file when LIMIT is provided.")

(defparameter *skip-external-format* '(:utf-8 :replacement #\?)
  "External format the prefix before an OFFSET is counted in. An invalid byte
there decodes to one replacement character instead of signalling, so a stray
bad byte before a window neither makes the window unreadable nor shifts it:
%READ-FILE-STRING and FS-WINDOW-START both count with it, and so agree.")

(defun %skip-characters (stream count)
  "Read and discard up to COUNT characters from STREAM; stop early at EOF.
Reads in chunks, so a large offset costs one pass over the prefix and no
buffer of its size."
  (let ((chunk (make-string (min count 65536))))
    (loop with left = count
          while (plusp left)
          do (let ((got (read-sequence chunk stream :end (min left (length chunk)))))
               (when (zerop got)
                 (return))
               (decf left got)))))

(defun %octet-position-after-characters (pn count)
  "Return the octet position in PN that follows its first COUNT characters,
counted in *SKIP-EXTERNAL-FORMAT*, or the file's length when it has fewer."
  (with-open-file (in pn :direction :input :element-type 'character
                         :external-format *skip-external-format*)
    (%skip-characters in count)
    (file-position in)))

(defun %read-file-string (pn offset limit)
  "Read file PN honoring OFFSET and LIMIT (both may be NIL), both counted in
characters.
Returns (VALUES content-string truncated-p file-length remaining-p).
TRUNCATED-P is T when the file was larger than the effective read cap.
FILE-LENGTH is the total size of the file in octets (NIL if unknown).
REMAINING-P is T when input remains past the returned text, whatever stopped
the read (LIMIT or the cap)."
  (when (and offset (< offset 0))
    (reject-input "offset must be non-negative"))
  (when (and limit (< limit 0))
    (reject-input "limit must be non-negative"))
  (when (and limit (> limit *fs-read-max-bytes*))
    (reject-input "limit ~D exceeds maximum ~D" limit *fs-read-max-bytes*))
  (with-open-file (in pn :direction :input :element-type 'character)
    ;; OFFSET counts characters, as LIMIT does: seeking straight to OFFSET
    ;; would land on an octet, which in multibyte text is neither the
    ;; OFFSETth character nor necessarily the start of one.  The prefix is
    ;; counted on a stream of its own, where an invalid byte is one
    ;; replacement character rather than an error, and this stream then
    ;; seeks to where that count ended.
    (when (and offset (plusp offset))
      (file-position in (%octet-position-after-characters pn offset)))
    (let* ((raw-len (ignore-errors (file-length in)))
           (position (ignore-errors (file-position in)))
           (available-octets (and raw-len position (max 0 (- raw-len position))))
           (effective (or limit available-octets *fs-read-max-bytes*))
           (capped (min effective *fs-read-max-bytes*))
           (buf (make-string capped))
           (count (read-sequence buf in :end capped))
           (text (subseq buf 0 count))
           ;; FILE-LENGTH counts octets even on a character stream, so a
           ;; multibyte file can look bigger than the cap and still fit in
           ;; it: report truncation only when the buffer filled and input
           ;; really remains.
           ;; Whether input remains past what was read: the peek decodes one
           ;; character past the buffer; if that byte is not decodable the
           ;; file simply continues. Reported separately from TRUNCATED so a
           ;; caller with a LIMIT can tell a window from a whole file without
           ;; comparing characters to octets.
           (remaining (and (= count capped)
                           (handler-case
                               (not (eq (peek-char nil in nil :eof) :eof))
                             (error () t))))
           ;; Without a known file length (FILE-LENGTH failed) an uncapped
           ;; read that filled the buffer with input remaining is still a
           ;; truncated read.
           (truncated (if raw-len
                          (and (> effective capped) remaining)
                          (and (null limit) remaining))))
      (values text truncated raw-len remaining))))

(defun fs-resolve-read-path (path)
  "Return a canonical pathname for PATH when it is readable per policy.
Signals an error when PATH is outside the allow-list."
  (let ((pn (allowed-read-path path)))
    (unless pn
      (reject-input "Read not permitted for path ~A. For a dependency, call load-system ~
                     on that system in the same session and agent_id." path))
    pn))

(defun fs-read-file (path &key offset limit)
  "Read text file PATH with optional OFFSET and LIMIT.
Returns (VALUES content-string truncated-p file-length remaining-p):
TRUNCATED-P is T when the read was cut at the read cap, FILE-LENGTH is the
file's size in octets, and REMAINING-P is T when input remains past what was
read (so a LIMIT read can be told apart from a whole file)."
  (when (and offset (not (integerp offset)))
    (reject-input "offset must be an integer"))
  (when (and limit (not (integerp limit)))
    (reject-input "limit must be an integer"))
  (let ((pn (fs-resolve-read-path path)))
    ;; ALLOWED-READ-PATH normalizes an existing directory even without a final slash.
    (when (uiop:directory-pathname-p pn)
      (reject-input "Expected a file at ~A. Use fs-list-directory for a directory."
                    (uiop:native-namestring pn)))
    (log-event :debug "fs.read.open"
               "path" (namestring pn)
               "offset" offset
               "limit" limit
               "fd" (fd-count))
    (multiple-value-bind (text truncated file-length remaining)
        ;; Name the path outside the stream object (the sanitizer removes
        ;; that object), and get the external format before the stream closes.
        (handler-bind
            ((sb-int:stream-decoding-error
               (lambda (e)
                 (reject-input "Cannot decode ~A as ~A. Invalid octets: ~S."
                               (uiop:native-namestring pn)
                               (stream-external-format (stream-error-stream e))
                               (sb-int:character-decoding-error-octets e)))))
          (%read-file-string pn offset limit))
      (log-event :debug "fs.read.close"
                 "path" (namestring pn)
                 "fd" (fd-count))
      (values text truncated file-length remaining))))

(defun %read-file-octets (pn)
  "Read the whole file PN as a fresh vector of (UNSIGNED-BYTE 8).

The stream is opened with an octet element type, so the result is the file's
exact bytes: nothing is decoded and no read cap applies.  FS-READ-SOURCE-OCTETS
is the caller-facing entry; this helper does no policy check of its own."
  (with-open-file (in pn :direction :input :element-type '(unsigned-byte 8))
    (let* ((size (or (file-length in) 0))
           (buffer (make-array size :element-type '(unsigned-byte 8)))
           (count (read-sequence buffer in)))
      (if (= count size) buffer (subseq buffer 0 count)))))

(defun fs-read-source-octets (path)
  "Return the whole file at PATH as a fresh vector of (UNSIGNED-BYTE 8).

The octet counterpart of FS-READ-SOURCE-TEXT, for a caller that needs the
file's exact bytes rather than decoded text: CL-MCP/SRC/SOURCE-SNAPSHOT digests
them for an edit guard, and a digest taken over re-encoded text would not
describe the bytes on disk.  Like FS-READ-SOURCE-TEXT the whole file is read
(*FS-READ-MAX-BYTES* caps FS-READ-FILE only) under FS-READ-FILE's read policy:
an error is signalled when ALLOWED-READ-PATH does not permit PATH, and the file
is then never opened.  A file that cannot be opened or read signals as well."
  (let ((pn (allowed-read-path path)))
    (unless pn
      (error "Read not permitted for path ~A" path))
    (log-event :debug "fs.read-source-octets.open"
               "path" (namestring pn)
               "fd" (fd-count))
    (unwind-protect
         (%read-file-octets pn)
      (log-event :debug "fs.read-source-octets.close"
                 "path" (namestring pn)
                 "fd" (fd-count)))))

(defvar *lisp-file-unparseable-hook* nil
  "Predicate of two arguments (an absolute pathname and the file's text, which
%LISP-FILE-UNPARSEABLE-P has read) returning T and a reason when the source
qualifies for an opt-in overwrite. :NO-FORMS means there is no anchor for a
structural edit even though the file parses, so creation needs no warning.
cl-mcp/src/lisp-edit-form-core installs a predicate built on its own parser
(which understands named-readtable declarations); this indirection exists
because fs cannot import that parser without a dependency cycle. When NIL
the guard always holds: there is no weaker fallback definition.")
