(defpackage #:cl-mcp/extensions
  (:use #:cl)
  (:import-from #:bordeaux-threads #:make-lock #:with-lock-held)
  (:export #:register-extension
           #:record-tool-group
           #:parent-system-for-group
           #:call-with-parent-system
           #:group-for-tool
           #:worker-system-for-method
           #:worker-method-systems))

(in-package #:cl-mcp/extensions)

(defstruct extension
  "A provider declared by trusted local startup code."
  group parent-system worker-system tools worker-methods)

(defvar *extensions* '()
  "Installed extension declarations. Reading this catalog never loads a provider.")

(defvar *catalog-lock* (make-lock "cl-mcp extension catalog"))

(defvar *ungrouped-tool-names*
  '("clgrep-search" "clos-describe" "code-describe" "code-find" "code-find-references"
    "fs-get-project-info" "fs-list-directory" "fs-read-file" "fs-set-project-root"
    "fs-write-file" "inspect-object" "lisp-check-parens" "lisp-edit-form"
    "lisp-macroexpand" "lisp-patch-form" "lisp-read-file" "load-system"
    "pool-kill-worker" "pool-status" "repl-close" "repl-eval" "run-tests")
  "Core tool names are reserved even in an image that loads a manifest before the
server. Further ungrouped tools reserve their names when registered in that image.")

(defparameter +core-worker-methods+
  '("worker/authenticate" "worker/ping" "worker/eval" "worker/load-system" "worker/run-tests"
    "worker/code-find" "worker/code-describe" "worker/code-find-references" "worker/clos-describe"
    "worker/clos-verify-source" "worker/inspect-object" "worker/macroexpand"
    "worker/set-project-root" "worker/init-start" "worker/init-status")
  "Worker wire names reserved before the worker implementation is loaded.")

(defvar *activated-parent-systems* nil
  "Parent systems that have published tools or instructions, even through a partial load.")

(defvar *parent-loads-in-progress* nil
  "Active reservations, one per call. Release when ASDF returns or unwinds.")

(defun %entry-for-group (group)
  (find group *extensions* :key #'extension-group :test #'string-equal))

(defun %pin-parent (entry)
  (when entry
    (pushnew (extension-parent-system entry) *activated-parent-systems* :test #'equal)))

(defun %entry-for-tool (name)
  (find-if (lambda (entry) (member name (extension-tools entry) :test #'equal))
           *extensions*))

(defun record-tool-group (name group loading-system)
  "Check the ownership of NAME as it registers and return its effective GROUP.
A provider loaded by the registry may omit GROUP for its own declared tools."
  (with-lock-held (*catalog-lock*)
    (let* ((entry (%entry-for-tool name))
           (owner (when entry (extension-group entry)))
           (own-load-p (and entry (equal loading-system (extension-parent-system entry))))
           (effective (or group (and own-load-p owner))))
      (when (and owner (not (and effective (string-equal owner effective))))
        (error "Tool ~S is declared by group ~A. Register it with that group." name owner))
      (if effective
          (when (member name *ungrouped-tool-names* :test #'equal)
            (error "Ungrouped tool ~S cannot be registered by group ~A." name effective))
          (pushnew name *ungrouped-tool-names* :test #'equal))
      (when effective (%pin-parent (or entry (%entry-for-group effective))))
      effective)))

(defun %same-provider-p (old new)
  (and (equal (extension-parent-system old) (extension-parent-system new))
       (equal (extension-worker-system old) (extension-worker-system new))
       (null (set-exclusive-or (extension-tools old) (extension-tools new) :test #'equal))
       (null (set-exclusive-or (extension-worker-methods old) (extension-worker-methods new)
                               :test #'equal))))

(defun %provider-in-use-p (entry)
  (let ((parent (extension-parent-system entry))
        (worker (extension-worker-system entry)))
    (or (member parent *parent-loads-in-progress* :test #'equal)
        (member parent *activated-parent-systems* :test #'equal)
        (asdf:component-loaded-p parent)
        (and worker (asdf:component-loaded-p worker)))))

(defun register-extension (group &key parent-system worker-system tools worker-methods)
  "Declare the ASDF providers and wire names belonging to GROUP. Return GROUP.

Trusted startup code may revise a cold declaration. Once its provider starts loading,
its installed handlers and instructions belong to that declaration for the life of the
image. An identical declaration can always be reloaded."
  (check-type group (or string symbol))
  (assert (and group (plusp (length (string group)))) (group) "A group needs a name.")
  (check-type parent-system string)
  (check-type worker-system (or null string))
  (check-type tools list)
  (check-type worker-methods list)
  (assert (every #'stringp tools) (tools) "MCP tool names must be strings.")
  (assert (every #'stringp worker-methods) (worker-methods) "Worker method names must be strings.")
  (assert (or (null worker-methods) worker-system) (worker-system)
          "A worker method declaration needs a worker system.")
  (let ((entry (make-extension :group group :parent-system parent-system
                               :worker-system worker-system
                               :tools (remove-duplicates (copy-list tools) :test #'equal)
                               :worker-methods (remove-duplicates (copy-list worker-methods)
                                                                  :test #'equal))))
    (with-lock-held (*catalog-lock*)
      (let* ((old (%entry-for-group group))
             (others (remove old *extensions*))
             (reserved (or (intersection tools *ungrouped-tool-names* :test #'equal)
                           (intersection worker-methods +core-worker-methods+ :test #'equal))))
        (when reserved
          (error "Extension ~A cannot claim reserved name ~S." group (first reserved)))
        (when old
          (when (%same-provider-p old entry) (return-from register-extension group))
          (when (%provider-in-use-p old)
            (error "Extension ~A is in use. Start a fresh server to change its declaration."
                   group)))
        (dolist (other others)
          (let ((conflict (or (intersection tools (extension-tools other) :test #'equal)
                              (intersection worker-methods (extension-worker-methods other)
                                            :test #'equal))))
            (when conflict
              (error "Extension ~A already declares ~S."
                     (extension-group other) (first conflict)))))
        (setf *extensions* (cons entry others)))))
  group)

(defun parent-system-for-group (group &key registering)
  "Return the installed parent ASDF system for GROUP, or NIL for an unknown group.
REGISTERING marks the system as having published an entry in the server registry."
  (with-lock-held (*catalog-lock*)
    (let ((entry (%entry-for-group group)))
      (when entry
        (when registering (%pin-parent entry))
        (extension-parent-system entry)))))

(defun call-with-parent-system (group function)
  "Call FUNCTION on GROUP's parent system while its declaration is reserved for loading.
Release the reservation even if loading fails. ASDF and the registry record what was installed."
  (let ((system nil))
    (unwind-protect
         (progn
           (with-lock-held (*catalog-lock*)
             (let ((entry (%entry-for-group group)))
               (when entry
                 (setf system (extension-parent-system entry))
                 (push system *parent-loads-in-progress*))))
           (when system (funcall function system)))
      (when system
        (with-lock-held (*catalog-lock*)
          (setf *parent-loads-in-progress*
                (remove system *parent-loads-in-progress* :count 1 :test #'equal)))))))

(defun group-for-tool (name)
  "Return the installed group declaring the MCP tool NAME, even in a cold server."
  (with-lock-held (*catalog-lock*)
    (let ((entry (%entry-for-tool name)))
      (when entry (extension-group entry)))))

(defun worker-system-for-method (method)
  "Return the installed worker ASDF system for the exact METHOD name, or NIL."
  (with-lock-held (*catalog-lock*)
    (loop for entry in *extensions*
          when (member method (extension-worker-methods entry) :test #'equal)
            return (extension-worker-system entry))))

(defun worker-method-systems ()
  "Return a fresh alist mapping each declared worker method to its provider system."
  (with-lock-held (*catalog-lock*)
    (loop for entry in *extensions*
          append (loop for method in (extension-worker-methods entry)
                       collect (cons method (extension-worker-system entry))))))

(register-extension :scaffold
                    :parent-system "cl-mcp/ext/scaffold"
                    :tools '("project-scaffold"))

(register-extension :clhs
                    :parent-system "cl-mcp/ext/clhs"
                    :tools '("clhs-lookup"))

(register-extension :cl-spec
                    :parent-system "cl-mcp/ext/cl-spec"
                    :tools '("spec-list" "spec-symbol" "spec-describe"
                             "spec-check" "spec-check-input" "spec-check-batch")
                    :worker-system "cl-mcp/ext/cl-spec/worker"
                    :worker-methods '("worker/spec-list" "worker/spec-symbol" "worker/spec-describe"
                                      "worker/spec-check" "worker/spec-check-input"
                                      "worker/spec-check-batch"))
