;;;; Run in a fresh SBCL so loading the framing FASL upgrades the old condition.
(require :asdf)

;;; Recreate the legacy symbol identities without loading the worker client.
(uiop:ensure-package '#:cl-mcp/src/worker-client
                     :use '(#:cl)
                     :export '(#:line-too-long)
                     :intern '(#:limit #:line-too-long-limit))

(let ((expected (second (uiop:command-line-arguments))))
  (assert (equal expected uiop/version:*uiop-version*) ()
          "Framing FASL compiled with UIOP ~A, fixture loaded UIOP ~A."
          expected uiop/version:*uiop-version*))

(defpackage #:cl-mcp/tests/fixtures/line-too-long-upgrade
  (:use #:cl)
  (:import-from #:cl-mcp/src/worker-client #:line-too-long #:limit #:line-too-long-limit))

(in-package #:cl-mcp/tests/fixtures/line-too-long-upgrade)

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
    (assert (not (string= (report-at 8) (report-at 11))))
    (assert (string= (report-at 8) (princ-to-string changed)))
    (assert (string= (report-at 11) (princ-to-string initialized-later)))))
