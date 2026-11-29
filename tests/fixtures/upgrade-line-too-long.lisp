;;;; Run in a fresh SBCL so loading the framing FASL really upgrades the old class.
(require :asdf)

(defpackage #:cl-mcp/src/worker-client
  (:use #:cl)
  (:export #:line-too-long))

(in-package #:cl-mcp/src/worker-client)

;; The condition layout in worker-client before the framing split.
(define-condition line-too-long (error)
  ((limit :initarg :limit :reader line-too-long-limit)))

(let ((changed (make-condition 'line-too-long :limit 2))
      (initialized-later (make-condition 'line-too-long)))
  (reinitialize-instance changed :limit 8)
  (reinitialize-instance initialized-later :limit 11)
  (assert (= 8 (line-too-long-limit changed)))
  (assert (= 11 (line-too-long-limit initialized-later)))
  (load (uiop:parse-native-namestring (first (uiop:command-line-arguments))))
  (flet ((report-at (limit)
           (princ-to-string (make-condition 'line-too-long :limit limit))))
    (assert (string= (report-at 8) (princ-to-string changed)))
    (assert (string= (report-at 11) (princ-to-string initialized-later)))))
