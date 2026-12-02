(defpackage #:cl-mcp/tests/startup-profile-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok)
  (:import-from #:cl-mcp/src/worker-client
                #:%roswell-p #:%find-ros-path #:%find-sbcl-path #:%quicklisp-setup-path)
  (:import-from #:cl-mcp/specs/spec-response-fixtures #:parse-response #:json-at #:json-object-p))

(in-package #:cl-mcp/tests/startup-profile-test)

(defparameter *inline-core-tools*
  '("clgrep-search" "clos-describe" "code-describe" "code-find" "code-find-references"
    "fs-get-project-info" "fs-list-directory" "fs-read-file" "fs-set-project-root"
    "fs-write-file" "inspect-object" "lisp-check-parens" "lisp-edit-form"
    "lisp-macroexpand" "lisp-patch-form" "lisp-read-file" "load-system"
    "repl-eval" "run-tests")
  "Core tools advertised by these inline startup profiles.")

(defparameter *spec-tools*
  '("spec-list" "spec-symbol" "spec-describe" "spec-check" "spec-check-input"
    "spec-check-batch"))

(defun profile-command (forms)
  (if (%roswell-p)
      (append (list (%find-ros-path) "run" "-s" "asdf")
              (loop for form in forms append (list "-e" form))
              (list "-q"))
      (let ((setup (%quicklisp-setup-path)))
        (append (list (%find-sbcl-path) "--noinform" "--no-sysinit" "--no-userinit"
                      "--non-interactive" "--eval" "(require :asdf)")
                (when setup (list "--load" (namestring setup)))
                (loop for form in forms append (list "--eval" form))))))

(defun profile-replies (system environment &key clear-selection)
  "Run the public stdio entry point in a fresh SBCL and return its two replies."
  (let* ((asd (asdf:system-source-file "cl-mcp"))
         (input (format nil "~A~%~A~%~A~%"
                        "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}"
                        "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}"
                        "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\"}"))
         (forms (list (format nil "(setf (uiop:getenv \"MCP_ENABLE_TOOL_GROUPS\") ~S)" environment)
                      (format nil "(asdf:load-asd ~S)" asd)
                      (format nil "(asdf:load-system ~S)" system)
                      (format nil "(cl-mcp:run :transport :stdio :worker-pool nil~A)"
                              (if clear-selection " :tool-groups nil" "")))))
    (when (and (equal system "cl-mcp") (or clear-selection (equal environment "")))
      (setf forms (append forms
                          '("(assert (null (intersection
                              '(\"cl-mcp/src/clhs\" \"cl-mcp/src/project-scaffold\"
                                \"cl-mcp/src/tools/spec-entry\" \"ironclad\")
                              (asdf:already-loaded-systems) :test #'equal)))"))))
    (let ((output
            (uiop:run-program
             (profile-command forms)
             :input (make-string-input-stream input) :output :string :error-output :interactive)))
      (with-input-from-string (stream output)
        (loop for line = (read-line stream nil) while line
              for reply = (ignore-errors (parse-response line))
              when (and (json-object-p reply) (json-at reply "id"))
                collect reply)))))

(deftest public-startup-profiles
  (dolist (row '(("cl-mcp" "" nil ())
                 ("cl-mcp" "cl-spec" t ())
                 ("cl-mcp" "scaffold" nil (:scaffold))
                 ("cl-mcp" "clhs" nil (:clhs))
                 ("cl-mcp" "cl-spec" nil (:cl-spec))
                 ("cl-mcp" "clhs,cl-spec,scaffold" nil (:clhs :cl-spec :scaffold))
                 ("cl-mcp/compat" "" nil (:scaffold :clhs))
                 ("cl-mcp/compat" "cl-spec" nil (:scaffold :clhs :cl-spec))))
    (destructuring-bind (system environment clear groups) row
      (destructuring-bind (init list-reply)
          (profile-replies system environment :clear-selection clear)
        (let ((actual (map 'list (lambda (tool) (json-at tool "name"))
                           (json-at list-reply "result" "tools")))
              (expected (append *inline-core-tools*
                                (when (member :scaffold groups) '("project-scaffold"))
                                (when (member :clhs groups) '("clhs-lookup"))
                                (when (member :cl-spec groups) *spec-tools*)))
              (instructions (json-at init "result" "instructions")))
          (ok (equal (sort actual #'string<) (sort (copy-list expected) #'string<))
              (format nil "~A with groups ~S advertises exactly the configured tools" system groups))
          (ok (eq (not (null (member :cl-spec groups)))
                  (not (null (search "cl-spec tools are on" instructions))))))))))

(defun check-extension-package (system home public)
  "Exercise a late provider load after the reader has interned a name it imports."
  (let* ((public-symbol (find-symbol public "CL-MCP"))
         (package (find-package home))
         (read-form (let ((*package* package))
                      (read-from-string "(define-tool source-reader-local)"))))
    (assert (not (asdf:component-loaded-p system)))
    (when (equal system "cl-mcp/ext/scaffold")
      (assert (fboundp (read-from-string "cl-mcp/src/project-scaffold:write-scaffold"))))
    (assert (eq package (symbol-package (first read-form))))
    (asdf:load-system system)
    (asdf:load-system system :force t)
    (assert (eq (find-symbol "DEFINE-TOOL" package)
                (find-symbol "DEFINE-TOOL" "CL-MCP/SRC/TOOLS/DEFINE-TOOL")))
    (assert (eq (second read-form) (find-symbol "SOURCE-READER-LOCAL" package)))
    (assert (eq public-symbol (find-symbol public package)))
    (assert (eq public-symbol (find-symbol public "CL-MCP")))))

(deftest source-inspection-before-first-extension-load
  (dolist (row '(("cl-mcp/ext/cl-spec" "CL-MCP/SRC/TOOLS/SPEC-TOOLS" "SPEC-LIST")
                 ("cl-mcp/ext/scaffold" "CL-MCP/SRC/PROJECT-SCAFFOLD" "PROJECT-SCAFFOLD")
                 ("cl-mcp/ext/clhs" "CL-MCP/SRC/CLHS" "CLHS-LOOKUP")))
    (let ((forms (list "(sb-ext:disable-debugger)"
                       (format nil "(asdf:load-asd ~S)" (asdf:system-source-file "cl-mcp"))
                       "(asdf:load-system \"cl-mcp\")"
                       "(asdf:load-system \"cl-mcp/tests/startup-profile-test\")"
                       (format nil "(cl-mcp/tests/startup-profile-test::check-extension-package ~
                                    ~{~S~^ ~})"
                               row))))
      (multiple-value-bind (output stderr code)
          (uiop:run-program (profile-command forms) :output :string :error-output :output
                                                    :ignore-error-status t)
        (declare (ignore stderr))
        (ok (eql code 0)
            (if (eql code 0)
                (first row)
                (let ((start (or (search "Unhandled " output)
                                 (max 0 (- (length output) 1200)))))
                  (format nil "~A: ~A" (first row)
                          (subseq output start (min (+ start 1200) (length output)))))))))))
