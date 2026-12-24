;;;; Check the selected Coalton installation in a separate Roswell image.
;;;; The standard job only looks up the ASD. Reading it can load the compiler.

(in-package #:cl-user)

(declaim (optimize (safety 3) (debug 3)))

(sb-ext:disable-debugger)

(defun coalton-definition ()
  "Locate Coalton without asking ASDF to load its definition."
  (let ((definition (asdf/session:with-asdf-session ()
                      (asdf:search-for-system-definition "coalton"))))
    (typecase definition
      (asdf:system (asdf:system-source-file definition))
      (t definition))))

(defun coalton-revision (source)
  "Return the Git revision of a Coalton source checkout, if available."
  (when source
    (let ((root (uiop:pathname-directory-pathname source)))
      (when (probe-file (merge-pathnames ".git" root))
        (uiop:run-program '("git" "rev-parse" "HEAD") :directory root :output :line)))))

(let* ((enabled (equal (uiop:getenv "CL_MCP_TEST_COALTON") "1"))
       (expected (uiop:getenvp "CL_MCP_COALTON_COMMIT"))
       (source (coalton-definition))
       (revision (coalton-revision source)))
  (format t "~&~A ~A, ASDF ~A, Coalton tests ~A, ASD ~A, revision ~A~%"
          (lisp-implementation-type) (lisp-implementation-version) (asdf:asdf-version)
          (if enabled "enabled" "disabled") (or source "absent") (or revision "unavailable"))
  (finish-output)
  (when enabled
    (unless source (error "Coalton was requested but ASDF could not locate it."))
    (when (and expected (not (equal expected revision)))
      (error "Expected Coalton ~A, found ~A at ~A" expected revision source))
    (when (find-package "CL-MCP")
      (error "Run the dependency check independently of cl-mcp."))
    (ql:quickload "coalton/library")
    (let ((loaded (asdf:system-source-file (asdf:find-system "coalton/library"))))
      (unless (uiop:pathname-equal (truename source) (truename loaded))
        (error "Loaded coalton/library from ~A, expected ~A" loaded source)))
    (format t "~&coalton/library loaded independently.~%")))

(uiop:quit 0)
