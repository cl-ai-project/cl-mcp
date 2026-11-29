(defpackage #:cl-mcp/tests/extension-registry-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok)
  (:import-from #:cl-mcp/extensions
                #:register-extension #:parent-system-for-group #:group-for-tool
                #:worker-system-for-method #:worker-method-systems)
  (:import-from #:cl-mcp/src/tools/registry
                #:*enabled-tool-groups* #:set-default-tool-groups #:set-enabled-tool-groups
                #:tool-group-enabled-p #:disabled-tool-group #:get-all-tool-descriptors)
  (:import-from #:cl-mcp/src/server-instructions #:server-instructions)
  (:import-from #:cl-mcp/src/protocol #:process-json-line)
  (:import-from #:cl-mcp/src/proxy #:*use-worker-pool*)
  (:import-from #:cl-mcp/tests/client-json #:parse))

(in-package #:cl-mcp/tests/extension-registry-test)

(deftest disabled-tools-have-a-group-before-their-implementation-loads
  (let ((*enabled-tool-groups* nil)
        (cl-mcp/src/tools/registry::*default-tool-groups* nil)
        (cl-mcp/src/tools/registry::*tool-registry* (make-hash-table :test #'equal)))
    (ok (eq :clhs (disabled-tool-group "clhs-lookup")))
    (ok (eq :scaffold (disabled-tool-group "project-scaffold")))
    (ok (eq :cl-spec (disabled-tool-group "spec-check-batch")))
    (ok (null (disabled-tool-group "unregistered-tool")))))

(deftest pre-extension-registry-entries-follow-the-current-catalog
  (let ((*enabled-tool-groups* nil)
        (cl-mcp/src/tools/registry::*default-tool-groups* nil)
        (cl-mcp/src/tools/registry::*tool-registry* (make-hash-table :test #'equal)))
    ;; Servers loaded before the split recorded both of these as ordinary tools.
    (dolist (name '("project-scaffold" "clhs-lookup"))
      (setf (gethash name cl-mcp/src/tools/registry::*tool-registry*)
            (cl-mcp/src/tools/registry::make-tool-entry
             :name name :descriptor (cl-mcp/src/tools/helpers:make-ht "name" name)
             :handler #'identity))
      (ok (null (cl-mcp/src/tools/registry:get-tool-handler name))))
    (ok (zerop (length (get-all-tool-descriptors))))))

(defun %fixture-names ()
  (map 'list (lambda (descriptor) (gethash "name" descriptor)) (get-all-tool-descriptors)))

(defun %fixture-call ()
  (parse (process-json-line
          "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",
            \"params\":{\"name\":\"fixture-greet\",\"arguments\":{}}}")))

(deftest installed-provider-follows-the-active-groups
  (asdf:load-system "cl-mcp/tests/fixtures/extension-manifest")
  (let ((*enabled-tool-groups* nil)
        (*use-worker-pool* nil))
    (ok (not (member "fixture-greet" (%fixture-names) :test #'equal)))
    (ok (search "MCP_ENABLE_TOOL_GROUPS=fixture-extension"
                (gethash "message" (gethash "error" (%fixture-call)))))
    (let ((*enabled-tool-groups* '("FIXTURE-EXTENSION")))
      (ok (search "fixture-greet" (server-instructions)))
      (let* ((result (gethash "result" (%fixture-call)))
             (content (gethash "content" result)))
        (ok (equal "hello from attached Lisp" (gethash "text" (aref content 0)))))
      (asdf/session:with-asdf-session (:override t :override-cache t)
        (asdf:load-system "cl-mcp/tests/fixtures/extension-parent" :force t))
      (ok (= 1 (count "fixture-greet" (%fixture-names) :test #'equal)))
      (ok (= 1 (count "Use fixture-greet to greet this session."
                      (cl-mcp/src/tools/registry:enabled-tool-group-instructions)
                      :test #'equal))))
    (ok (not (search "fixture-greet" (server-instructions))))
    (ok (eq :fixture-extension (disabled-tool-group "fixture-greet")))))

(deftest declarations-have-unambiguous-ownership
  (let ((cl-mcp/extensions::*extensions* nil))
    (register-extension :first :parent-system "parent" :tools '("one")
                        :worker-system "worker" :worker-methods '("call" "call"))
    (ok (equal '(("call" . "worker")) (worker-method-systems)))
    (dolist (conflict '((:tools ("one"))
                        (:worker-system "other" :worker-methods ("call"))))
      (ok (handler-case
              (progn (apply #'register-extension :second :parent-system "second" conflict) nil)
            (error () t)))
      (ok (null (parent-system-for-group :second))))
    (register-extension "first" :parent-system "replacement" :tools '("two"))
    (ok (null (group-for-tool "one")))
    (ok (null (worker-system-for-method "call")))
    (ok (equal "replacement" (parent-system-for-group :first)))))

(deftest an-extension-cannot-claim-a-core-tool
  (let ((cl-mcp/extensions::*extensions* nil))
    (ok (handler-case
            (progn (register-extension :collision :parent-system "collision"
                                       :tools '("fs-get-project-info")) nil)
          (error () t)))
    (ok (member "fs-get-project-info" (%fixture-names) :test #'equal))
    (ok (cl-mcp/src/tools/registry:get-tool-handler "fs-get-project-info"))))

(deftest ungrouped-tools-and-providers-cannot-replace-each-other
  (let ((cl-mcp/extensions::*extensions* nil)
        (cl-mcp/extensions::*ungrouped-tool-names* cl-mcp/extensions::*ungrouped-tool-names*)
        (cl-mcp/src/tools/registry::*tool-registry* (make-hash-table :test #'equal)))
    (flet ((tool (name &optional group)
             (cl-mcp/src/tools/registry:register-tool
              name (cl-mcp/src/tools/helpers:make-ht "name" name) #'identity :group group)))
      (tool "ordinary-test-tool")
      (ok (handler-case (progn (tool "ordinary-test-tool" :collision) nil) (error () t)))
      (ok (handler-case
              (progn (register-extension :collision :parent-system "collision"
                                         :tools '("ordinary-test-tool")) nil)
            (error () t)))
      (register-extension :late :parent-system "late" :tools '("declared-test-tool"))
      (ok (handler-case (progn (tool "declared-test-tool") nil) (error () t)))
      (ok (handler-case (progn (tool "declared-test-tool" :different) nil) (error () t)))
      (ok (handler-case (progn (tool "repl-eval" :collision) nil) (error () t))))))

(deftest changing-an-active-provider-requires-a-fresh-server
  (let ((cl-mcp/extensions::*extensions* nil)
        (*enabled-tool-groups* '(:fixture-extension)))
    (flet ((declare-fixture ()
             (register-extension :fixture-extension
                                 :parent-system "cl-mcp/tests/fixtures/extension-parent"
                                 :tools '("fixture-greet"))))
      (declare-fixture)
      (ok (member "fixture-greet" (%fixture-names) :test #'equal))
      (ok (declare-fixture) "Reloading the same declaration is idempotent")
      (ok (handler-case
              (progn (register-extension :fixture-extension :parent-system "different"
                                         :tools '()) nil)
            (error () t)))
      (ok (eq :fixture-extension (group-for-tool "fixture-greet"))))))

(deftest directly-installed-provider-entries-keep-their-declaration
  (let ((cl-mcp/extensions::*extensions* nil)
        (cl-mcp/extensions::*activated-parent-systems* nil)
        (cl-mcp/src/tools/registry::*tool-registry* (make-hash-table :test #'equal))
        (cl-mcp/src/tools/registry::*tool-group-instructions* nil))
    ;; Per-file ASDF systems and a normal Lisp LOAD can install a provider before its wrapper.
    (register-extension :direct :parent-system "fixture/direct" :tools '("direct-tool"))
    (cl-mcp/src/tools/registry:register-tool
     "direct-tool" (cl-mcp/src/tools/helpers:make-ht "name" "direct-tool")
     #'identity :group :direct)
    (ok (handler-case (progn (register-extension :direct :parent-system "other") nil)
          (error () t)))
    (register-extension :guidance :parent-system "fixture/guidance")
    (cl-mcp/src/tools/registry:register-tool-group-instructions :guidance "Only instructions.")
    (ok (handler-case (progn (register-extension :guidance :parent-system "other") nil)
          (error () t)))))

(deftest a-missing-parent-can-be-corrected-before-anything-is-installed
  (let ((cl-mcp/extensions::*extensions* nil)
        (cl-mcp/extensions::*activated-parent-systems* nil))
    (register-extension :missing :parent-system "cl-mcp/tests/fixtures/nonexistent-provider")
    (ok (handler-case
            (progn (cl-mcp/src/tools/registry:ensure-tool-group-loaded :missing) nil)
          (asdf:missing-component () t)))
    (register-extension :missing :parent-system "cl-mcp/tests/fixtures/extension-parent")
    (ok (equal "cl-mcp/tests/fixtures/extension-parent" (parent-system-for-group :missing)))))

(deftest a-declaration-is-reserved-while-its-parent-is-being-loaded
  (let ((cl-mcp/extensions::*extensions* nil))
    (register-extension :starting :parent-system "fixture/starting")
    (cl-mcp/extensions:call-with-parent-system
     :starting
     (lambda (system)
       (ok (equal "fixture/starting" system))
       (ok (handler-case (progn (register-extension :starting :parent-system "different") nil)
             (error () t)))))
    (ok (equal "fixture/starting" (parent-system-for-group :starting)))))

(deftest compatibility-defaults-survive-an-empty-group-selection
  (let ((cl-mcp/src/tools/registry::*default-tool-groups* nil)
        (*enabled-tool-groups* nil))
    (set-default-tool-groups '(:clhs :scaffold))
    (set-enabled-tool-groups '(:cl-spec))
    (ok (tool-group-enabled-p :clhs))
    (ok (tool-group-enabled-p :cl-spec))
    (set-enabled-tool-groups nil)
    (ok (tool-group-enabled-p :scaffold))
    (ok (not (tool-group-enabled-p :cl-spec)))))
