;;;; src/system-loader.lisp
;;;;
;;;; MCP tool for loading ASDF systems with structured output.
;;;; Solves three problems with raw (asdf:load-system) via repl-eval:
;;;; 1. Staleness: force=true (default) reloads the named system and its .asd
;;;; 2. Output noise: suppresses verbose compilation/load output
;;;; 3. Timeout: dedicated timeout with worker-thread pattern

(defpackage #:cl-mcp/src/system-loader
  (:use #:cl)
  (:import-from #:cl-mcp/src/state #:protocol-version)
  (:import-from #:cl-mcp/src/system-loader-core
                #:load-system)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result
                #:arg-validation-error)
  (:import-from #:cl-mcp/src/tools/define-tool
                #:define-tool)
  (:import-from #:cl-mcp/src/tools/response-builders
                #:build-load-system-response)
  (:import-from #:cl-mcp/src/proxy
                #:with-proxy-dispatch)
  (:export #:load-system #:*coalton-load-profile*))

(in-package #:cl-mcp/src/system-loader)

(defvar *coalton-load-profile* nil
  "Authorized Coalton profile for this explicit load request.")

(defun %publish-load-source (reply version)
  "Publish the source with its full summary on clients supporting structuredContent."
  (let ((report (gethash "result" reply)))
    (when (and version (string>= version "2025-06-18") (hash-table-p report)
               (gethash "asd_location" report))
      (let ((data (make-ht "summary" (gethash "text" (aref (gethash "content" report) 0)))))
        (dolist (key '("system" "status" "resolved_asd" "asd_location" "warnings" "duration_ms"))
          (multiple-value-bind (value present) (gethash key report)
            (when present (setf (gethash key data) value))))
        (setf (gethash "structuredContent" report) data))))
  reply)

(define-tool "load-system"
  :description
  "Load an ASDF system with structured output and reload support.

Solves three problems with using (asdf:load-system) via repl-eval:
1. Staleness: force=true (default) reloads the named system; package-inferred
   code only where it is stale
2. Output noise: suppresses verbose compilation/load output
3. Timeout: dedicated timeout prevents hanging on large systems

PREREQUISITE: The system must be findable by ASDF (registered via
asdf:load-asd or on the ASDF source registry / Quicklisp search paths). When it
is not, a matching <name>.asd under the project root is found, registered and
loaded (the response then carries auto_discovered_asd).
Check resolved_asd and asd_location before testing a project with an installed namesake.

force=true clears ASDF's loaded state, but ASDF still recompiles only the files
it judges stale by their timestamps (one-second resolution).  A file of the
project's tree written in the same second as its FASL would look current, so
that FASL is deleted first, and the file is recompiled when this load reaches
it (same_second_fasls_deleted counts them).  clear_fasls=true is the
guaranteed rebuild of project sources reached by the load, including package-inferred subsystems.  force=true clears the named system and
re-reads its .asd, so every system defined there that this load reaches (the
named one and its dependencies) is loaded again: a stale file is recompiled, a
current FASL loaded as it is, and either replaces a definition made in
repl-eval.  In a package-inferred system the code lives in per-file
subsystems that are neither cleared nor re-read, so a file of one is loaded
again only when it is stale, and a definition made in repl-eval stays until it
is: load-system on that file's own system (my-app/src/states), clear_fasls=true
or a fresh worker (pool-kill-worker) drops it.

With dependency_warnings=warn, dependency compiler warnings are recorded and loading continues.
By default, a file that compiles with a full WARNING (a duplicate
definition, a type conflict, package variance, a wrong argument count to a
function defun'd earlier in the same file) fails the load, exactly as it does
under asdf:load-system and run-tests; the error gives that warning and its
place as the cause, apart from any warning that only came before it.  A full
warning signalled outside a compilation (while a file loads, or an undefined
variable reported at the end) is listed and the load goes on.  The project's
own full warnings are listed first; those from outside its files (in_project
false: a dependency's, which come first as it loads first) are summed up by
kind after them.  STYLE-WARNINGs (unused variable, undefined function) never
fail a load: they are counted and summed up by kind.

A wrong argument count is checked against what the compiler knows of the
callee at the call, so whether and how it is reported varies.  To a function
defined in another file it is usually only a STYLE-WARNING.  To one defined
later -- in the same file or a file loaded after it -- while the worker holds
no definition of it, or to one declaimed notinline (as most of UIOP's and
ASDF's functions are), it is not checked at all, as long as nothing has
declaimed its type.  When a reload recompiles the file, a call to a function defined later is
checked against the definition the worker already holds, not the one in the
file; a call to one defun'd earlier in the same file is checked against the
file's.  A load that succeeds is no proof that every call has the right number
of arguments.

SBCL's 'redefining X in DEFUN' notifications (DEFMACRO, DEFGENERIC, DEFMETHOD
and the rest alike) are dropped, on a first load and a
reload alike: redefining is ordinary Common Lisp development, and a reload
exists to do it.  That includes one file replacing another file's definition
(a name taken in with :import-from and then defined again, say): plain
asdf:load-system reports it as 'redefining', and this tool does not.

Every warning kept is in the JSON warning_records, with its severity, class
and message, fails_compile when it is a full warning signalled while a file
compiled, in_project, and, where the compiler has a place for it, file, line
and form: the enclosing definition as the compiler names it, such as
(defun wrong-arity).
form says where the warning is; it is not an argument for lisp-edit-form.  For
a top-level defun, defmacro or defclass the two read alike, but a method is
named by its specializers alone, (defmethod area (circle)), and a definition
inside eval-when by itself rather than by the eval-when.  Read the form at
file and line to address it.

Examples:
  First-time load: system='my-project', force=false
  Reload after edits: system='my-project' (force=true is default)
  Full recompile: system='my-project', clear_fasls=true"
  :args
  ((system :type :string :required t
    :description "ASDF system name (e.g., 'my-project', 'cl-mcp/tests')")
   (force :type :boolean :default t
    :description "Clear loaded state before loading to pick up changes (default: true)")
   (clear-fasls :type :boolean :json-name "clear_fasls"
    :description "Delete ASDF FASLs of the project's registered components and those reached by this
load, including package-inferred subsystems. Vendored dependency FASLs are retained (default: false)")
   (dependency-warnings :type :string :json-name "dependency_warnings"
    :description "Use warn to permit full compiler warnings in dependencies. Default: strict.")
   (timeout-seconds :type :number :json-name "timeout_seconds"
    :description "Timeout for the operation in seconds; positive (default: 120)"))
  :body
  (progn
    (when (and timeout-seconds (not (plusp timeout-seconds)))
      (error 'arg-validation-error
             :arg-name "timeout_seconds"
             :message "timeout_seconds must be a positive number"))
    (%publish-load-source
     (with-proxy-dispatch (id "worker/load-system"
                              (let ((params (make-ht "system" system
                                                     "force" force
                                                     "clear_fasls" clear-fasls
                                                     "dependency_warnings" dependency-warnings
                                                     "timeout_seconds" timeout-seconds)))
                                (when *coalton-load-profile*
                                  (setf (gethash "_coalton_profile" params)
                                        *coalton-load-profile*))
                                params))
       (let ((ht (load-system system
                              :force force
                              :clear-fasls clear-fasls
                              :dependency-warnings dependency-warnings
                              :timeout-seconds (or timeout-seconds 120))))
         (result id (build-load-system-response system ht))))
     (protocol-version state))))
