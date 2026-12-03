;;;; src/tools/registry.lisp
;;;;
;;;; Tool registry for MCP server.
;;;; Provides centralized registration and lookup of tool descriptors and handlers.
;;;;
;;;; A tool may belong to an optional GROUP.  Tools in a group are registered
;;;; like any other but stay hidden until the group is switched on, because a
;;;; tool that only makes sense alongside another system should not cost every
;;;; other user a line in tools/list and a description in the model's context.

(defpackage #:cl-mcp/src/tools/registry
  (:use #:cl)
  (:import-from #:alexandria #:copy-hash-table)
  (:import-from #:bordeaux-threads
                #:make-lock #:with-lock-held #:make-recursive-lock #:with-recursive-lock-held)
  (:import-from #:cl-mcp/extensions
                #:call-with-parent-system #:parent-system-for-group #:group-for-tool
                #:record-tool-group #:canonical-tool-name)
  (:import-from #:uiop #:getenv)
  (:export #:register-tool
           #:ensure-tool-group-loaded
           #:get-tool-handler
           #:get-all-tool-descriptors
           #:clear-tool-registry
           #:*enabled-tool-groups*
           #:normalize-tool-group
           #:set-enabled-tool-groups
           #:set-default-tool-groups
           #:parse-tool-groups
           #:tool-group-enabled-p
           #:disabled-tool-group
           #:register-tool-group-instructions
           #:enabled-tool-group-instructions))

(in-package #:cl-mcp/src/tools/registry)

(defstruct tool-entry
  "Entry for a registered tool."
  (name "" :type string)
  (descriptor nil :type (or null hash-table))
  (handler nil :type (or null function))
  (group nil))

(defvar *tool-registry* (make-hash-table :test #'equal)
  "Registry mapping tool names to tool-entry structs.")

(defvar *registry-lock* (make-lock "cl-mcp tool registry"))

(defvar *parent-load-lock* (make-recursive-lock "cl-mcp parent extension load")
  "Serializes optional ASDF loads. Provider registration takes only *REGISTRY-LOCK*.")

(defvar *loading-parent-systems* nil
  "Stack of parent systems being loaded on this thread.")

(defun normalize-tool-group (group)
  "Return GROUP as the upper-case string the registry compares by.

Groups arrive as keywords from Lisp callers and as text from the environment,
and the two have to meet somewhere.  They meet as strings rather than as
symbols so that naming a group nothing has registered -- a typo, or a group
from a newer build -- costs a name that matches nothing instead of a symbol
interned into the image on a config value's say-so."
  (etypecase group
    (null nil)
    (string (string-upcase group))
    (symbol (string-upcase (symbol-name group)))))

(defvar *default-tool-groups* '()
  "Groups supplied by the loaded compatibility profile in addition to the user's selection.")

(defun parse-tool-groups (text)
  "Return the group names in TEXT, a comma or space separated list.

  \"cl-spec\"            => (\"CL-SPEC\")
  \"cl-spec, other\"     => (\"CL-SPEC\" \"OTHER\")

Returns NIL for NIL or for text with no names in it."
  (when (stringp text)
    (let ((names '())
          (start 0))
      (flet ((emit (end)
               (let ((piece (string-trim '(#\Space #\Tab) (subseq text start end))))
                 (when (plusp (length piece))
                   (push (string-upcase piece) names)))))
        (loop for index from 0 below (length text)
              when (member (char text index) '(#\, #\Space #\Tab))
                do (emit index) (setf start (1+ index))
              finally (emit (length text))))
      (nreverse names))))

(defvar *enabled-tool-groups* (parse-tool-groups (getenv "MCP_ENABLE_TOOL_GROUPS"))
  "Groups selected for this server. Server entry points override the initial environment value.")

(defun %normalize-groups (groups)
  (remove nil (mapcar #'normalize-tool-group (if (listp groups) groups (list groups)))))

(defun set-default-tool-groups (groups)
  "Select the profile's always-available groups, independently of :TOOL-GROUPS."
  (setf *default-tool-groups* (%normalize-groups groups)))

(defun set-enabled-tool-groups (groups)
  "Select optional GROUPS for this server before a client connects.
The parent providers load when the active catalog or one of its tools is first requested."
  (setf *enabled-tool-groups* (%normalize-groups groups)))

(defun tool-group-enabled-p (group)
  "Return true when GROUP is supplied by the profile or selected by the user.
Tools without a group are always available."
  (or (null group)
      (and (or (member group *default-tool-groups* :test #'string-equal)
               (member group *enabled-tool-groups* :test #'string-equal))
           t)))

(defun ensure-tool-group-loaded (group)
  "Load the declared parent system for GROUP without changing the server's active tool list."
  (with-recursive-lock-held (*parent-load-lock*)
    (call-with-parent-system
     group
     (lambda (system)
       (unless (asdf:component-loaded-p system)
         (when (member system *loading-parent-systems* :test #'equal)
           (error "Recursive discovery while loading tool extension ~A." system))
         (let ((*loading-parent-systems* (cons system *loading-parent-systems*))
               (*standard-output* *error-output*))
           (asdf:load-system system :verbose nil)))))))

(defun %ensure-enabled-extensions ()
  ;; Dynamic bindings of *ENABLED-TOOL-GROUPS* are also used by attached servers.
  (dolist (group (append *default-tool-groups* *enabled-tool-groups*))
    (ensure-tool-group-loaded group)))

(defvar *tool-group-instructions* '()
  "Instructions text of each optional tool group, as (GROUP-NAME . TEXT) in
first-registration order.

Kept beside the tools so that what tools/list shows and what the server tells
a client about using it are decided by the same TOOL-GROUP-ENABLED-P.")

(defun register-tool-group-instructions (group text)
  "Register TEXT as the instructions for GROUP. Re-registering preserves its position."
  (check-type text string)
  (let ((name (normalize-tool-group group)))
    (assert (and name (plusp (length name))) (group)
            "GROUP must name a non-empty tool group, not ~S." group)
    (parent-system-for-group group :registering t)
    (with-lock-held (*registry-lock*)
      (let ((entry (assoc name *tool-group-instructions* :test #'equal)))
        (if entry
            (setf (cdr entry) text)
            (setf *tool-group-instructions*
                  (append *tool-group-instructions* (list (cons name text)))))))
    name))

(defun enabled-tool-group-instructions ()
  "Return the instructions of the active tool groups in registration order."
  (%ensure-enabled-extensions)
  (with-lock-held (*registry-lock*)
    (loop for (name . text) in *tool-group-instructions*
          when (tool-group-enabled-p name)
            collect text)))

(defun register-tool (name descriptor handler &key group)
  "Register NAME with its MCP descriptor and handler. GROUP controls its visibility.
A lazily loaded provider may omit GROUP for the tools declared by its own manifest."
  (let ((entry (make-tool-entry :name name :descriptor descriptor :handler handler)))
    (multiple-value-bind (effective key)
        (record-tool-group name group (first *loading-parent-systems*))
      (setf (tool-entry-group entry) effective)
      (with-lock-held (*registry-lock*)
        (setf (gethash key *tool-registry*) entry))))
  name)

;; A live v3 image already has entries, including tools registered by other Lisp systems.
;; Preserve their advertised names, handlers and groups when adopting the wire index.
(with-lock-held (*registry-lock*)
  (dolist (entry (loop for value being the hash-values of *tool-registry* collect value))
    (let* ((name (tool-entry-name entry))
           (group (or (tool-entry-group entry)
                      (and (member name '("project-scaffold" "clhs-lookup") :test #'equal)
                           (group-for-tool name)))))
      (multiple-value-bind (effective key) (record-tool-group name group nil)
        (setf (tool-entry-group entry) effective)
        (unless (equal key name)
          (remhash name *tool-registry*)
          (setf (gethash key *tool-registry*) entry))))))

(defun get-tool-handler (name)
  "Return the handler for the enabled tool NAME, loading its provider on first use."
  (let ((group (group-for-tool name)))
    (when (tool-group-enabled-p group)
      (when group (ensure-tool-group-loaded group))
      (with-lock-held (*registry-lock*)
        (let ((entry (gethash (canonical-tool-name name) *tool-registry*)))
          (when (and entry (tool-group-enabled-p (tool-entry-group entry)))
            (tool-entry-handler entry)))))))

(defun disabled-tool-group (name)
  "Return the group keeping NAME hidden, including tools whose provider has never loaded."
  (let ((group (or (group-for-tool name)
                   (with-lock-held (*registry-lock*)
                     (let ((entry (gethash (canonical-tool-name name) *tool-registry*)))
                       (when entry (tool-entry-group entry)))))))
    (when (and group (not (tool-group-enabled-p group))) group)))

(defun get-all-tool-descriptors ()
  "Return a vector of the descriptors of all active tools."
  (%ensure-enabled-extensions)
  (let ((entries (with-lock-held (*registry-lock*)
                   (loop for entry being the hash-values of *tool-registry*
                         collect entry))))
    (coerce
     (loop for entry in entries
           ;; An entry retained by a live v3 image may predate its catalog declaration.
           when (and (tool-group-enabled-p (tool-entry-group entry))
                     (tool-group-enabled-p (group-for-tool (tool-entry-name entry))))
             collect (let* ((descriptor (tool-entry-descriptor entry))
                            (description (gethash "description" descriptor))
                            (schema (gethash "inputSchema" descriptor)))
                       (when (or (functionp description) (functionp schema))
                         (setf descriptor (copy-hash-table descriptor))
                         (when (functionp description)
                           (setf (gethash "description" descriptor) (funcall description)))
                         (when (functionp schema)
                           (setf (gethash "inputSchema" descriptor) (funcall schema))))
                       descriptor))
     'vector)))

(defun clear-tool-registry ()
  "Clear all registered tool implementations and group instructions. Mainly for testing."
  (with-lock-held (*registry-lock*)
    (clrhash *tool-registry*)
    (setf *tool-group-instructions* '())))
