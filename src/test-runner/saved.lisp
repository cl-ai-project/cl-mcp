;;;; src/test-runner/saved.lisp
;;;; The disposable worker's side of run-tests(clean=true).

(defpackage #:cl-mcp/src/test-runner/saved
  (:use #:cl)
  (:import-from #:cl-mcp/src/worker/fasl-cache #:*worker-fasl-cache*)
  (:import-from #:cl-mcp/src/test-runner/image
                #:compare-test-image #:unavailable-drift #:write-drift)
  (:import-from #:cl-mcp/src/tools/helpers #:text-content)
  (:import-from #:cl-mcp/src/utils/sanitize #:sanitize-for-json)
  (:import-from #:cl-mcp/src/warning-records #:%make-warning-record #:%redefinition-warning-p)
  (:export #:call-with-saved-load #:attach-saved-report))

(in-package #:cl-mcp/src/test-runner/saved)

(declaim (optimize (safety 3) (debug 2)))

(defun %private-outputs ()
  ;; A normal worker isolates the root but reuses dependencies' cached
  ;; outputs. A verification must also rebuild dependencies outside the
  ;; root. Keep the source hierarchy, including files with the same leaf.
  (unless *worker-fasl-cache*
    (error "Cannot check saved source without a private FASL cache."))
  (let ((cache (uiop:subpathname *worker-fasl-cache* "saved/")))
    (asdf:initialize-output-translations
     (list :output-translations (list t (uiop:wilden cache))
           :ignore-inherited-configuration))))

(defun %warning-text (warning)
  (let ((message (sanitize-for-json (getf (%make-warning-record warning) :message))))
    (if (> (length message) 1000)
        (concatenate 'string (subseq message 0 997) "...")
        message)))

(defun call-with-saved-load (thunk system image observations)
  "Observe only the ASDF load in the unbound worker, before tests change its packages.
Capture warnings without muffling them or changing ASDF's failure policy."
  (%private-outputs)
  (let ((bootstrap (asdf:already-loaded-systems))
        (warnings nil)
        (count 0))
    (unwind-protect
         (handler-bind
             ((warning (lambda (w)
                         (unless (%redefinition-warning-p w)
                           ;; Undefined functions are often reported only at
                           ;; the end of the compilation unit. Keep the tail.
                           (incf count)
                           (push (or (ignore-errors (%warning-text w)) "Warning") warnings)
                           (when (> count 20) (setf warnings (subseq warnings 0 20)))))))
           (funcall thunk))
      (setf (gethash "load_warnings" observations) (coerce (nreverse warnings) 'vector)
            (gethash "load_warning_count" observations) count))
    (setf (gethash "image_drift" observations)
          (handler-case (compare-test-image system image bootstrap)
            (error () (unavailable-drift "Could not compare the loaded definitions."))))))

(defun attach-saved-report (report observations)
  "Put OBSERVATIONS in REPORT and its summary. NIL means the loader is still active."
  (let ((warnings (and observations (gethash "load_warnings" observations #())))
        (count (and observations (gethash "load_warning_count" observations 0)))
        (drift (if observations
                   (or (gethash "image_drift" observations)
                       (unavailable-drift "The saved system did not finish loading."))
                   (unavailable-drift "Load results unavailable at the test deadline.")))
        (summary (gethash "text" (aref (gethash "content" report) 0))))
    (when observations
      (setf (gethash "load_warnings" report) warnings
            (gethash "load_warning_count" report) count))
    (setf (gethash "clean" report) t
          (gethash "image_drift" report) drift
          (gethash "content" report)
          (text-content
           (with-output-to-string (out)
             (write-string summary out)
             (format out "~&Saved source checked in a disposable worker with a private cache.~%")
             (format out "A pass can hide an undeclared dependency already in the worker.~%")
             (when (and count (plusp count))
               (format out "Load warnings (~D):~%" count)
               (when (> count (length warnings))
                 (format out "  ... ~D earlier warnings omitted~%" (- count (length warnings))))
               (loop for warning across warnings do (format out "  ~A~%" warning)))
             (write-drift out drift))))
    report))
