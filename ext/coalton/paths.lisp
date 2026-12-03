(defpackage #:cl-mcp/ext/coalton/paths
  (:use #:cl)
  (:import-from #:cl-mcp/src/utils/paths #:native-path-namestring)
  (:export #:regular-file-p))

(in-package #:cl-mcp/ext/coalton/paths)

(defun regular-file-p (path)
  "Return true for a filesystem path naming an ordinary file."
  (handler-case
      (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:stat (native-path-namestring path))))
    (sb-posix:syscall-error () nil)))
