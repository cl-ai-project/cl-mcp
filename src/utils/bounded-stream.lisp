;;;; src/utils/bounded-stream.lisp
;;;;
;;;; A character output stream that stops retaining past a limit.
;;;;
;;;; Capturing a test suite's output into a STRING-OUTPUT-STREAM and truncating
;;;; the result afterwards bounds what is *reported* but not what is *held*: a
;;;; suite emitting 40 million characters costs 367 MB of heap to report 50 KB
;;;; of it, and on a worker with a smaller dynamic space the run dies with
;;;; HEAP-EXHAUSTED-ERROR while materializing the string.  A suite can reach
;;;; that in a fraction of a second, so the run deadline does not help.

(defpackage #:cl-mcp/src/utils/bounded-stream
  (:use #:cl)
  (:export #:bounded-output-stream
           #:make-bounded-output-stream
           #:call-with-output-prefix
           #:prin1-string-prefix
           #:bounded-output-string
           #:bounded-output-dropped
           #:bounded-output-tail))

(in-package #:cl-mcp/src/utils/bounded-stream)

(defclass bounded-output-stream (sb-gray:fundamental-character-output-stream)
  ((sink :initform (make-string-output-stream) :reader %sink)
   ;; Required, and loudly: a default of 0 would make a stream constructed
   ;; without one silently discard everything written to it, which for a class
   ;; whose whole job is deciding what to throw away is the worst failure
   ;; available.
   (limit :initarg :limit :reader %limit
          :initform (error "BOUNDED-OUTPUT-STREAM requires a :LIMIT."))
   (kept :initform 0 :accessor %kept)
   ;; A result printer can stop at the limit. Ordinary capture must let the
   ;; producer run to completion (including its side effects).
   (on-full :initform nil :accessor %on-full)
   (dropped :initform 0 :accessor %dropped)
   (column :initform 0 :accessor %column)
   ;; The last TAIL-LIMIT characters written, dropped ones included, when a
   ;; TAIL-LIMIT was given: the head kept above is what a chatty writer
   ;; printed first, and a runner's verdict is what it printed last.
   (tail-limit :initarg :tail-limit :initform nil :reader %tail-limit
               :documentation "How many of the last characters written to keep,
or NIL to keep no tail.")
   (tail :initform nil :accessor %tail
         :documentation "The tail buffer, created on the first write when
TAIL-LIMIT is set: an adjustable string cut back to TAIL-LIMIT characters
whenever it reaches twice that."))
  (:documentation "A character sink that keeps at most LIMIT characters.

Writes past the limit are counted and discarded rather than stored, so the
memory a capture costs is bounded by the limit instead of by how much the
writer produced.  Everything written is still accepted -- the writer never
sees an error or a short write -- which matters because the writer here is
arbitrary test code.

The column is tracked across every write, dropped ones included, because
FRESH-LINE, ~T and the pretty printer all ask for it: a stream that answers
NIL makes ~& emit a newline unconditionally, mis-tabulates ~T, and breaks
pretty-printed lines at the wrong places, silently rewriting the output it
was only supposed to be bounding.  Counting past the limit as well keeps
those decisions matching what the writer would have seen.

One inherited limitation: CL:STREAM-EXTERNAL-FORMAT signals on this stream
where a STRING-OUTPUT-STREAM answers NIL.  SBCL implements that as an ordinary
function rather than a generic, so no method can be added for it, and every
Gray stream in SBCL behaves this way.  Evaluated code asking its own
*STANDARD-OUTPUT* that question gets an error naming this class.

Not synchronized, and neither was the STRING-OUTPUT-STREAM it replaces:
concurrent writers can overshoot the limit by roughly one write each, where
the string stream instead lost characters outright.  Suites that spawn
threads do not reach these bindings anyway -- in SBCL a new thread starts
from a special's global value."))

(defun make-bounded-output-stream (limit &key tail)
  "Return a character output stream retaining at most LIMIT characters.
With TAIL, a positive integer, it also keeps the last TAIL characters written,
however many were written in all; BOUNDED-OUTPUT-TAIL returns them."
  (make-instance 'bounded-output-stream
                 :limit (max 0 limit)
                 :tail-limit (and tail (plusp tail) tail)))

(defun call-with-output-prefix (limit function)
  "Call FUNCTION with a character output stream, and return up to LIMIT of the
characters it writes. Stop FUNCTION once there are as many, even in the middle of a
bulk write."
  (let ((stream (make-bounded-output-stream limit)))
    (block printing
      (setf (%on-full stream) (lambda () (return-from printing)))
      (unwind-protect (funcall function stream)
        (setf (%on-full stream) nil)))
    (get-output-stream-string (%sink stream))))

(defun prin1-string-prefix (object limit)
  "Return up to LIMIT characters of OBJECT's PRIN1 representation.
NIL means the entire representation. A caller testing for truncation requests
one character beyond its display budget. Stop the writer once the prefix is
full, even in the middle of a bulk write."
  (cond ((null limit) (prin1-to-string object))
        ((zerop limit) "")
        (t (call-with-output-prefix limit (lambda (stream) (prin1 object stream))))))

(defun %note-tail (stream string start end)
  "Append STRING[START,END) to STREAM's tail, keeping its last TAIL-LIMIT
characters.  The buffer grows to twice the limit before it is cut back, so each
character is copied a bounded number of times however the writes are split."
  (let ((limit (%tail-limit stream)))
    (when limit
      (let ((tail (or (%tail stream)
                      (setf (%tail stream)
                            (make-array (* 2 limit) :element-type 'character
                                                    :adjustable t :fill-pointer 0))))
            (start (max start (- end limit))))
        (when (> (+ (fill-pointer tail) (- end start)) (* 2 limit))
          (let ((keep (max 0 (- limit (- end start)))))
            (replace tail tail :start2 (- (fill-pointer tail) keep))
            (setf (fill-pointer tail) keep)))
        (loop for i from start below end
              do (vector-push-extend (char string i) tail))))))

(defun bounded-output-tail (stream)
  "Return the last characters written to STREAM (up to its TAIL), or NIL when it
keeps no tail or nothing was written."
  (let ((tail (%tail stream))
        (limit (%tail-limit stream)))
    (when (and tail limit (plusp (fill-pointer tail)))
      (subseq tail (max 0 (- (fill-pointer tail) limit))))))

(defun %note-kept (stream count)
  (when (and (= (incf (%kept stream) count) (%limit stream))
             (%on-full stream))
    (funcall (%on-full stream))))

(defmethod sb-gray:stream-write-char ((stream bounded-output-stream) character)
  (if (< (%kept stream) (%limit stream))
      (progn (write-char character (%sink stream))
             (%note-kept stream 1))
      (incf (%dropped stream)))
  (when (%tail-limit stream)
    (%note-tail stream (string character) 0 1))
  (if (char= character #\Newline)
      (setf (%column stream) 0)
      (incf (%column stream)))
  character)

(defmethod sb-gray:stream-write-string ((stream bounded-output-stream) string
                                        &optional (start 0) end)
  (let* ((end (or end (length string)))
         (length (max 0 (- end start)))
         (room (max 0 (- (%limit stream) (%kept stream))))
         (taken (min length room)))
    (when (plusp taken)
      (write-string string (%sink stream) :start start :end (+ start taken))
      (%note-kept stream taken))
    (incf (%dropped stream) (- length taken))
    (when (plusp length)
      (%note-tail stream string start end))
    (when (plusp length)
      (let ((last-newline (position #\Newline string :from-end t
                                                     :start start :end end)))
        (if last-newline
            (setf (%column stream) (- end last-newline 1))
            (incf (%column stream) length)))))
  string)

(defmethod sb-gray:stream-line-column ((stream bounded-output-stream))
  ;; Answering NIL here is legal and nothing errors on it, but it is not
  ;; faithful: SBCL's STREAM-START-LINE-P is (eql (stream-line-column s) 0),
  ;; so ~& would emit a newline even at the start of a line, ~T would
  ;; mis-tabulate, and the pretty printer would break lines as though every
  ;; write began at column zero.  Capture would then quietly rewrite the
  ;; output it exists to record.
  (%column stream))

(defun bounded-output-dropped (stream)
  "Number of characters STREAM discarded for exceeding its limit."
  (%dropped stream))

(defun bounded-output-string (stream &key (transform #'identity))
  "Return what STREAM retained, noting the total when anything was dropped.
Drains the stream, as GET-OUTPUT-STREAM-STRING does, so calling it twice
yields the retained text once.

TRANSFORM is applied to the retained text before the note is appended, and
exists because the note must not be exposed to it.  A caller that rewrites the
captured text -- sanitizing escape sequences out of it, say -- would otherwise
have the rewriting swallow its own note: retained text cut mid-sequence ends
in an introducer whose terminator was dropped, and a sanitizer then consumes
everything after it, including the note saying that output went missing.  The
reported total is taken from the text as captured, so a transform that empties
or shortens it cannot understate what there was.

The counters are reset before TRANSFORM runs.  It is arbitrary caller code at
that point, and a transform that signals would otherwise leave the stream
drained but still counting its old total against the limit.

The column survives a drain, unlike the kept and dropped counts.  Reading the
text out does not move the writer's cursor, so a writer left mid-line is still
mid-line afterwards and FRESH-LINE must still say so."
  (let* ((raw (get-output-stream-string (%sink stream)))
         (dropped (%dropped stream))
         (total (+ (length raw) dropped)))
    (setf (%kept stream) 0
          (%dropped stream) 0)
    (let ((kept (funcall transform raw)))
      (cond
        ((zerop dropped) kept)
        ;; No separating newline when nothing was kept: the note would
        ;; otherwise start with a blank line, which reads as retained output.
        ((zerop (length kept))
         (format nil "... (truncated, ~D total chars)" total))
        (t
         (format nil "~A~%... (truncated, ~D total chars)" kept total))))))
