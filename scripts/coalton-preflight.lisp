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
        ;; A newly initialized repository may not have a commit yet. The
        ;; optional job checks the expected revision even if lookup fails.
        (ignore-errors
          (uiop:run-program '("git" "rev-parse" "--verify" "HEAD")
                            :directory root :output :line :error-output :string))))))

(defun check-coalton-library (source revision)
  "Verify the selected revision and load its library in this fresh image."
  (unless source (error "Coalton was requested but ASDF could not locate it."))
  (let ((expected (uiop:getenvp "CL_MCP_COALTON_COMMIT")))
    (when (and expected (not (equal expected revision)))
      (error "Expected Coalton ~A, found ~A at ~A" expected revision source)))
  (when (or (find-package "CL-MCP") (find-package "CL-MCP/SRC/LOG"))
    (error "Run the dependency check independently of cl-mcp."))
  (ql:quickload "coalton/library")
  (let ((loaded (asdf:system-source-file (asdf:find-system "coalton/library"))))
    (unless (uiop:pathname-equal (truename source) (truename loaded))
      (error "Loaded coalton/library from ~A, expected ~A" loaded source))))

(defun log-coalton-check (status source revision)
  "Load the logger only after the dependency check, so it cannot affect the result."
  (ql:quickload "cl-mcp/src/log" :silent t)
  (uiop:symbol-call '#:cl-mcp/src/log '#:log-event
                    (if (eq status :failed) :error :info) "test.coalton.preflight"
                    "implementation" (lisp-implementation-type)
                    "version" (lisp-implementation-version)
                    "asdf" (asdf:asdf-version)
                    "status" (string-downcase status)
                    "asd" (if source (uiop:native-namestring source) "absent")
                    "revision" (or revision "unavailable")))

(let* ((enabled (equal (uiop:getenv "CL_MCP_TEST_COALTON") "1"))
       (source (coalton-definition))
       (revision (coalton-revision source))
       (failure (handler-case
                    (progn
                      (when enabled (check-coalton-library source revision))
                      nil)
                  (error (condition) condition))))
  ;; A logging failure must never hide a dependency build error.
  (unwind-protect
       (log-coalton-check (cond (failure :failed) (enabled :loaded) (t :disabled))
                          source revision)
    (when failure (error failure))))

(uiop:quit 0)
