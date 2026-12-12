;;;; scripts/v4-baseline/load-closure.lisp
;;;;
;;;; Count the cl-mcp/src systems, and their source lines, that loading one
;;;; system pulls into a fresh image.  CLOSURE_SYSTEM names the system:
;;;; "cl-mcp" for the standard parent, "cl-mcp/worker" for what a managed
;;;; worker loads (its launcher loads exactly that system).

(defpackage #:cl-mcp/scripts/v4-baseline/load-closure
  (:use #:cl))

(in-package #:cl-mcp/scripts/v4-baseline/load-closure)

(defparameter *system* (or (uiop:getenv "CLOSURE_SYSTEM") "cl-mcp"))

(defparameter *watched*
  '("eclector" "ironclad" "hunchentoot")
  "Dependencies whose presence in the closure is reported by name.")

(defun count-lines (pathname)
  "The number of lines in PATHNAME, or 0 when it does not exist."
  (let ((file (probe-file pathname)))
    (if file
        (with-open-file (stream file)
          (loop while (read-line stream nil) count t))
        0)))

(defun optional-system-p (name)
  "True for a cl-spec, scaffold or HyperSpec system, or a watched dependency."
  (or (search "cl-spec" name) (search "/spec-" name) (search "scaffold" name)
      (search "clhs" name) (member name *watched* :test #'string=)))

(asdf:load-system *system*)

(let* ((root (asdf:system-source-directory "cl-mcp"))
       (loaded (asdf:already-loaded-systems))
       (src (sort (remove-if-not (lambda (name) (uiop:string-prefix-p "cl-mcp/src/" name))
                                 loaded)
                  #'string<))
       (lines (loop for name in src
                    sum (count-lines
                         (merge-pathnames (concatenate 'string (subseq name 7) ".lisp")
                                          root)))))
  (format t "~&CLOSURE ~A src_systems=~D src_loc=~D~%" *system* (length src) lines)
  (format t "CLOSURE_OPTIONAL ~A~{ ~A~}~%" *system* (remove-if-not #'optional-system-p loaded))
  (format t "CLOSURE_LIST ~A~{ ~A~}~%" *system* src))

(uiop:quit)
