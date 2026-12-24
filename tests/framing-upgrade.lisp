;;;; Support for exercising a framing FASL from a fresh SBCL.

(defpackage #:cl-mcp/tests/framing-upgrade
  (:use #:cl)
  (:import-from #:sb-introspect #:definition-source-pathname #:find-definition-source)
  (:export #:unique-source-component #:run-framing-upgrade))

(in-package #:cl-mcp/tests/framing-upgrade)

(declaim (optimize (safety 3) (debug 3)))

(defun unique-source-component (source components)
  "Return the only component for SOURCE. Report all candidates on failure."
  (let ((matches (loop for component in components
                       when (uiop:pathname-equal source (asdf:component-pathname component))
                         collect component)))
    (unless (= (length matches) 1)
      (error "Expected one component for ~A, found ~D. Candidates ~S"
             source (length matches)
             (loop for component in components
                   collect (list (asdf:component-name component)
                                 (asdf:component-pathname component)))))
    (first matches)))

(defun %uiop-bundle ()
  ;; A Roswell or standalone ASDF can have no system-source-file. Its UIOP
  ;; macros can expand to calls unavailable in SBCL's bundled ASDF.
  (let ((source (definition-source-pathname (find-definition-source #'uiop:ensure-package))))
    (when (and source (member (pathname-name source) '("asdf" "uiop") :test #'string-equal))
      (probe-file source))))

(defun run-framing-upgrade ()
  "Run the condition fixture on ASDF's actual output, using the parent's UIOP."
  (let* ((system (asdf:find-system "cl-mcp/src/wire/framing"))
         (source (asdf:system-relative-pathname "cl-mcp" "src/wire/framing.lisp"))
         (component (unique-source-component source (asdf:component-children system)))
         (fasl (first (asdf:output-files 'asdf:compile-op component)))
         (bundle (%uiop-bundle))
         (fixture (asdf:system-relative-pathname
                   "cl-mcp" "tests/fixtures/line-too-long-upgrade.lisp")))
    (uiop:run-program
     (append (list (uiop:native-namestring sb-ext:*runtime-pathname*)
                   "--noinform" "--no-sysinit" "--no-userinit" "--disable-debugger")
             (when bundle (list "--load" (uiop:native-namestring bundle)))
             (list "--script" (uiop:native-namestring fixture)
                   (uiop:native-namestring fasl) uiop/version:*uiop-version*))
     :output :string :error-output :output :ignore-error-status t)))
