;;;; scripts/v4-baseline/worker-startup.lisp
;;;;
;;;; Time SPAWN-WORKER, from launch to a completed handshake, first on an
;;;; empty FASL cache and then on the cache that first spawn filled.  The
;;;; parent is loaded first; only the workers get WORKER_CACHE as their
;;;; XDG_CACHE_HOME, so the cold spawn compiles everything a worker loads.

(defpackage #:cl-mcp/scripts/v4-baseline/worker-startup
  (:use #:cl))

(in-package #:cl-mcp/scripts/v4-baseline/worker-startup)

(asdf:load-system "cl-mcp")

(defparameter *warm-runs* 5)

(defun now ()
  "Wall-clock seconds as a double-float."
  (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

(defun timed-spawn ()
  "Spawn a worker, kill it, and return the seconds the spawn took."
  (let* ((start (now))
         (worker (uiop:symbol-call '#:cl-mcp/src/worker-client '#:spawn-worker))
         (elapsed (- (now) start)))
    (uiop:symbol-call '#:cl-mcp/src/worker-client '#:kill-worker worker)
    elapsed))

(let ((cache (uiop:getenv "WORKER_CACHE")))
  (unless (and cache (plusp (length cache)))
    (error "Set WORKER_CACHE to an empty directory."))
  (setf (uiop:getenv "XDG_CACHE_HOME") cache)
  (format t "~&STARTUP cold ~,2F~%" (timed-spawn))
  (dotimes (i *warm-runs*)
    (format t "~&STARTUP warm ~,2F~%" (timed-spawn))))

(uiop:quit)
