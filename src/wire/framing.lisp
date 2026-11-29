;;;; src/wire/framing.lisp
;;;;
;;;; JSON-RPC line framing shared by the server transports and worker.

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; A framing FASL can intern LIMIT as soon as its package exists. Seed a new
  ;; package with the old slot symbol first, so live conditions keep their values.
  ;; :RECYCLE below handles only exports.
  (unless (find-package '#:cl-mcp/src/wire/framing)
    (let* ((client (find-package '#:cl-mcp/src/worker-client))
           (slot (and client (find-symbol "LIMIT" client))))
      (when slot
        (uiop:rehome-symbol slot (make-package '#:cl-mcp/src/wire/framing :use nil))))))

(uiop:define-package #:cl-mcp/src/wire/framing
  (:use #:cl)
  ;; Old images may already have compiled handlers for LINE-TOO-LONG.
  (:recycle #:cl-mcp/src/wire/framing #:cl-mcp/src/worker-client)
  (:export #:%read-line-limited #:+max-json-line-bytes+ #:line-too-long))

(in-package #:cl-mcp/src/wire/framing)

(define-condition line-too-long (error)
  ((limit :initarg :limit :reader line-too-long-limit))
  (:report (lambda (c s)
             (format s "JSON-RPC line exceeds ~D byte limit"
                     (line-too-long-limit c))))
  (:documentation "Signaled when a JSON-RPC line exceeds the configured limit."))

(defconstant +max-json-line-bytes+ (* 16 1024 1024)
  "Size limit for a JSON-RPC message (16 MiB for an octet transport).
%READ-LINE-LIMITED applies this limit to characters in a character stream.")

(defun %read-line-limited (stream eof-value limit)
  "Read a line from STREAM up to LIMIT characters.
Returns the line as a string, or EOF-VALUE on end-of-file.
Signals LINE-TOO-LONG if the line exceeds LIMIT characters.
LF ends the line, and carriage returns are discarded."
  (let ((buf (make-array 256 :element-type 'character
                             :adjustable t :fill-pointer 0))
        (count 0))
    (loop (let ((ch (read-char stream nil nil)))
            (cond
              ((null ch)
               (return (if (zerop count) eof-value buf)))
              ((char= ch #\Newline)
               (return buf))
              ((char= ch #\Return)
               nil)
              (t
               (incf count)
               (when (> count limit)
                 (error 'line-too-long :limit limit))
               (vector-push-extend ch buf)))))))
