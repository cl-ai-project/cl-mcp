(defpackage #:cl-mcp/extensions
  (:use #:cl)
  (:import-from #:bordeaux-threads #:make-lock #:with-lock-held)
  (:export #:register-extension
           #:canonical-tool-name
           #:record-tool-group
           #:parent-system-for-group
           #:call-with-parent-system
           #:group-for-tool
           #:worker-system-for-method
           #:worker-method-systems
           #:worker-method-default-timeout))

(in-package #:cl-mcp/extensions)

(defstruct extension
  "A provider declared by trusted local startup code."
  group parent-system worker-system tools worker-methods)

(defvar *extensions* '()
  "Installed extension declarations. Reading this catalog never loads a provider.")

(defvar *catalog-lock* (make-lock "cl-mcp extension catalog"))

(defvar *registered-tools*
  (mapcar (lambda (name) (list name name nil))
          '("clgrep-search" "clos-describe" "code-describe" "code-find" "code-find-references"
            "fs-get-project-info" "fs-list-directory" "fs-read-file" "fs-set-project-root"
            "fs-write-file" "inspect-object" "lisp-check-parens" "lisp-edit-form"
            "lisp-macroexpand" "lisp-patch-form" "lisp-read-file" "load-system"
            "pool-kill-worker" "pool-status" "repl-close" "repl-eval" "run-tests"))
  "Registrations as (wire key, advertised name, normalized group). Reserve core
names before the server has loaded and retain the owners of installed Lisp tools.")

(defparameter +core-worker-methods+
  '("worker/authenticate" "worker/ping" "worker/eval" "worker/load-system" "worker/run-tests"
    "worker/test-image"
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

(defun canonical-tool-name (name)
  "Return the local wire key shared by NAME and its qualified, case or underscore aliases."
  (let ((start (1+ (or (position-if (lambda (char) (find char "./")) name :from-end t) -1))))
    (substitute #\- #\_ (string-downcase (subseq name start)))))

(defun %entry-for-tool (name)
  (find-if (lambda (entry) (member name (extension-tools entry) :test #'equal))
           *extensions*))

(defun record-tool-group (name group loading-system)
  "Record NAME's ownership and return its effective group and canonical wire key.
A provider loaded by the registry may omit GROUP for its own declared tools."
  (with-lock-held (*catalog-lock*)
    (let* ((key (canonical-tool-name name))
           (entry (%entry-for-tool key))
           (owner (when entry (extension-group entry)))
           (own-load-p (and entry (equal loading-system (extension-parent-system entry))))
           (effective (or group (and own-load-p owner)))
           (group-name (and effective (string-upcase effective)))
           (registered (assoc key *registered-tools* :test #'equal)))
      (when (and owner (not (and effective (string-equal owner effective))))
        (error "Tool ~S is declared by group ~A. Register it with that group." name owner))
      (when (and registered
                 (not (and (equal name (second registered))
                           (equal group-name (third registered)))))
        (error "Tool ~S is already registered as ~S with group ~S."
               name (second registered) (third registered)))
      (unless registered (push (list key name group-name) *registered-tools*))
      (when effective (%pin-parent (or entry (%entry-for-group effective))))
      (values effective key))))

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
  (let* ((names (remove-duplicates tools :test #'equal))
         (keys (mapcar #'canonical-tool-name names))
         (entry (make-extension :group group :parent-system parent-system
                                :worker-system worker-system :tools keys
                                :worker-methods (remove-duplicates (copy-list worker-methods)
                                                                   :test #'equal))))
    (when (or (member "" keys :test #'equal)
              (/= (length names) (length (remove-duplicates keys :test #'equal))))
      (error "Extension ~A needs a distinct local wire name for each tool in ~S." group tools))
    (with-lock-held (*catalog-lock*)
      (let* ((old (%entry-for-group group))
             (others (remove old *extensions*))
             (reserved (intersection worker-methods +core-worker-methods+ :test #'equal))
             (installed nil))
        (dolist (key keys)
          (let ((registered (assoc key *registered-tools* :test #'equal)))
            (when registered
              (unless (equal (third registered) (string-upcase group))
                (error "Extension ~A cannot claim the registered tool ~S."
                       group (second registered)))
              (setf installed t))))
        (when reserved
          (error "Extension ~A cannot claim reserved name ~S." group (first reserved)))
        (when old
          (when (%same-provider-p old entry) (return-from register-extension group))
          (when (%provider-in-use-p old)
            (error "Extension ~A is in use. Start a fresh server to change its declaration."
                   group)))
        (dolist (other others)
          (let ((conflict (or (intersection keys (extension-tools other) :test #'equal)
                              (intersection worker-methods (extension-worker-methods other)
                                            :test #'equal))))
            (when conflict
              (error "Extension ~A already declares ~S."
                     (extension-group other) (first conflict)))))
        (when installed (%pin-parent entry))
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
    (let ((entry (%entry-for-tool (canonical-tool-name name))))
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

(register-extension :coalton
                    :parent-system "cl-mcp/ext/coalton/parent"
                    :tools '("coalton-list-instances")
                    :worker-system "cl-mcp/ext/coalton/worker"
                    :worker-methods '("worker/coalton-metadata"
                                      "worker/coalton-list-instances"))

(defparameter +cl-spec-worker-system+ "cl-mcp/ext/cl-spec/worker")

(defparameter +cl-spec-worker-timeouts+
  '(("CL-MCP/SRC/TOOLS/SPEC-ENTRY" "*DEFAULT-INTROSPECTION-TIMEOUT-SECONDS*" 30
     "worker/spec-list" "worker/spec-symbol" "worker/spec-describe")
    ("CL-MCP/SRC/SPEC-ADAPTER-REPORT" "*DEFAULT-CHECK-TIMEOUT-SECONDS*" 60
     "worker/spec-check" "worker/spec-check-input" "worker/spec-check-batch")))

(defun worker-method-default-timeout (method system)
  "Return METHOD's default timeout for SYSTEM, or NIL when none is declared.
Honor an override in this worker without loading the provider to discover its default."
  (when (equal system +cl-spec-worker-system+)
    (loop for (package-name variable default . methods) in +cl-spec-worker-timeouts+
          when (member method methods :test #'equal)
            do (let* ((package (find-package package-name))
                      (symbol (and package (find-symbol variable package))))
                 (return (if (and symbol (boundp symbol)) (symbol-value symbol) default))))))

(register-extension :cl-spec
                    :parent-system "cl-mcp/ext/cl-spec"
                    :tools '("spec-list" "spec-symbol" "spec-describe"
                             "spec-check" "spec-check-input" "spec-check-batch")
                    :worker-system +cl-spec-worker-system+
                    :worker-methods (loop for policy in +cl-spec-worker-timeouts+
                                          append (cdddr policy)))
