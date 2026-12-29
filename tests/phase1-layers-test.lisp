(defpackage #:cl-mcp/tests/phase1-layers-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok #:testing)
  (:import-from #:cl-mcp/main))

(in-package #:cl-mcp/tests/phase1-layers-test)

(defun %system-dependencies (name)
  (let ((system (asdf:find-system name nil)))
    (when system
      (mapcar #'asdf:component-name
              (asdf:required-components system :other-systems t :component-type 'asdf:system)))))

(deftest core-layer-dependencies
  (let ((optional '("cl-mcp/src/tools/spec-tools" "cl-mcp/src/tools/spec-entry"
                    "cl-mcp/src/spec-adapter-core" "cl-mcp/src/project-scaffold"
                    "cl-mcp/src/project-scaffold-core" "cl-mcp/src/clhs" "ironclad")))
    (dolist (row '(("cl-mcp/wire" "cl-mcp/src/wire/framing"
                    "cl-mcp/src/worker/main" "cl-mcp/src/pool" "cl-mcp/src/protocol")
                   ("cl-mcp/source" "cl-mcp/src/source-reader"
                    "cl-mcp/src/worker/main" "cl-mcp/src/pool" "cl-mcp/src/protocol")
                   ("cl-mcp/worker" "cl-mcp/src/worker/main"
                    "cl-mcp/src/proxy" "cl-mcp/src/tools/registry" "cl-mcp/src/http")
                   ("cl-mcp/server" "cl-mcp/src/run" "cl-mcp/src/http" "hunchentoot")
                   ("cl-mcp/http" "cl-mcp/src/http")
                   ("cl-mcp" "cl-mcp/src/run")))
      (destructuring-bind (system required &rest excluded) row
        (testing system
          (let ((deps (%system-dependencies system)))
            (ok (member required deps :test #'equal))
            (ok (null (intersection (append excluded optional) deps :test #'equal)))))))))

(deftest extension-system-dependencies
  (dolist (row '(("cl-mcp/ext/cl-spec" "cl-mcp/src/tools/spec-tools"
                  "cl-spec" "cl-mcp/src/clhs" "cl-mcp/src/project-scaffold")
                 ("cl-mcp/ext/cl-spec/worker" "cl-mcp/src/tools/spec-entry"
                  "cl-spec" "cl-mcp/src/tools/registry" "cl-mcp/src/proxy")
                 ("cl-mcp/ext/scaffold" "cl-mcp/src/project-scaffold"
                  "cl-mcp/src/clhs" "cl-mcp/src/tools/spec-entry")
                 ("cl-mcp/ext/clhs" "cl-mcp/src/clhs"
                  "clhs" "cl-mcp/src/project-scaffold" "cl-mcp/src/tools/spec-entry")
                 ("cl-mcp/compat" "cl-mcp/main")))
    (destructuring-bind (system required &rest excluded) row
      (testing system
        (let ((deps (%system-dependencies system)))
          (ok (member required deps :test #'equal))
          (ok (null (intersection excluded deps :test #'equal))))))))

(deftest compatibility-profile-install-dependencies
  (let ((deps (%system-dependencies "cl-mcp/compat")))
    (dolist (required '("cl-mcp/ext/scaffold" "cl-mcp/ext/clhs" "ironclad"))
      (ok (member required deps :test #'equal)
          (format nil "Installing the compatibility profile includes ~A" required)))))

(deftest public-provider-registration
  (dolist (row '(("REGISTER-TOOL" "CL-MCP/SRC/TOOLS/REGISTRY")
                 ("REGISTER-TOOL-GROUP-INSTRUCTIONS" "CL-MCP/SRC/TOOLS/REGISTRY")
                 ("DEFINE-TOOL" "CL-MCP/SRC/TOOLS/DEFINE-TOOL")
                 ("WITH-PROXY-DISPATCH" "CL-MCP/SRC/PROXY")))
    (destructuring-bind (name owner) row
      (multiple-value-bind (symbol visibility) (find-symbol name '#:cl-mcp/server)
        (ok (eq visibility :external))
        (ok (eq symbol (find-symbol name owner)))))))

(deftest public-extension-symbols
  (dolist (row '(("CL-MCP/SRC/CLHS" "CLHS-LOOKUP")
                 ("CL-MCP/SRC/PROJECT-SCAFFOLD" "PROJECT-SCAFFOLD")
                 ("CL-MCP/SRC/TOOLS/SPEC-TOOLS" "SPEC-LIST" "SPEC-SYMBOL" "SPEC-DESCRIBE"
                  "SPEC-CHECK" "SPEC-CHECK-INPUT" "SPEC-CHECK-BATCH")))
    (destructuring-bind (package &rest names) row
      (dolist (name names)
        (testing name
          (multiple-value-bind (symbol visibility) (find-symbol name '#:cl-mcp)
            (ok (eq visibility :external))
            (ok (eq (symbol-package symbol) (find-package package)))
            (ok (eq (not (null (fboundp symbol))) (string= name "CLHS-LOOKUP")))))))))

(deftest public-symbols-survive-reloading
  (let ((symbols '(cl-mcp:clhs-lookup cl-mcp:project-scaffold
                   cl-mcp:spec-list cl-mcp:spec-symbol cl-mcp:spec-describe
                   cl-mcp:spec-check cl-mcp:spec-check-input cl-mcp:spec-check-batch)))
    (load (asdf:system-relative-pathname "cl-mcp" "src/extension-api.lisp"))
    (dolist (symbol symbols)
      (ok (eq symbol (find-symbol (symbol-name symbol) '#:cl-mcp)))))
  #+sbcl
  (progn
    (require :sb-introspect)
    (ok (equal (uiop:symbol-call '#:sb-introspect '#:function-lambda-list #'cl-mcp:clhs-lookup)
               '(cl-mcp/src/clhs::query &key (cl-mcp/src/clhs::include-content t)
                 cl-mcp/src/clhs::brief cl-mcp/src/clhs::offset)))))

(deftest test-runner-layer-dependencies
  (let ((backends '("cl-mcp/src/test-runner/rove" "cl-mcp/src/test-runner/fiveam"
                    "cl-mcp/src/test-runner/prove"))
        (shared '("cl-mcp/src/test-runner/protocol" "cl-mcp/src/test-runner/printing"
                  "cl-mcp/src/test-runner/reload" "cl-mcp/src/test-runner/detection"
                  "cl-mcp/src/test-runner/result" "cl-mcp/src/test-runner/asdf-fallback"))
        (rove-report "cl-mcp/src/test-runner/rove-report")
        (facade (%system-dependencies "cl-mcp/src/test-runner-core")))
    (dolist (backend backends)
      (testing backend
        (ok (member backend facade :test #'equal) "the facade loads it")
        (ok (null (intersection (remove backend backends :test #'equal)
                                (%system-dependencies backend) :test #'equal))
            "a backend never loads another backend")))
    (dolist (part shared)
      (testing part
        (ok (member part facade :test #'equal) "the facade loads it")
        (ok (null (intersection backends (%system-dependencies part) :test #'equal))
            "a shared part never loads a backend")
        (ok (not (member rove-report (%system-dependencies part) :test #'equal))
            "a shared part never loads Rove's report helpers")))
    (testing rove-report
      (ok (member rove-report facade :test #'equal) "the facade loads it")
      (ok (null (intersection backends (%system-dependencies rove-report) :test #'equal))
          "Rove's report helpers load no backend")
      (dolist (backend (remove "cl-mcp/src/test-runner/rove" backends :test #'equal))
        (ok (not (member rove-report (%system-dependencies backend) :test #'equal))
            "only the Rove backend loads Rove's report helpers")))))
