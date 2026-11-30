;;;; src/lisp-macroexpand.lisp
;;;;
;;;; MCP tool definition and worker dispatch for lisp-macroexpand.

(defpackage #:cl-mcp/src/lisp-macroexpand
  (:use #:cl)
  (:import-from #:cl-mcp/src/tools/define-tool #:define-tool)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result #:rpc-error #:text-content
                #:arg-validation-error #:validation-message)
  (:import-from #:cl-mcp/src/state #:protocol-version)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/utils/paths #:native-path-namestring)
  (:import-from #:cl-mcp/src/utils/sanitize #:sanitize-for-json #:sanitize-error-message)
  (:import-from #:cl-mcp/src/macroexpand-request
                #:lisp-macroexpand #:validate-macroexpand-request #:*max-sub-form-matches*)
  (:import-from #:cl-mcp/src/proxy #:*use-worker-pool* #:proxy-to-worker)
  (:import-from #:cl-mcp/src/lisp-edit-form-core #:file-unparseable-error)
  (:export #:lisp-macroexpand))

(in-package #:cl-mcp/src/lisp-macroexpand)

(defun %error-response (state id code message)
  "Render an expected failure in the client's negotiated response format."
  (let ((version (protocol-version state)))
    (if (and version (string>= version "2025-11-25"))
        (result id (make-ht "content" (text-content message) "isError" t))
        (rpc-error id code message))))

(defun %expand-in-worker (state id path form-type form-name sub-form code package
                          level readtable print-level print-length max-output-length)
  "Send one expansion request to the session worker."
  (let ((params (make-ht "package" (or package (unless path "COMMON-LISP-USER"))
                         "sub_form" sub-form
                         "level" (or level "once")
                         "readtable" readtable
                         "print_level" print-level
                         "print_length" print-length
                         "max_output_length" max-output-length)))
    (if path
        (setf (gethash "path" params) path
              (gethash "project_root" params) (and *project-root*
                                                   (native-path-namestring *project-root*))
              (gethash "form_type" params) form-type
              (gethash "form_name" params) form-name)
        (setf (gethash "forms" params) (vector (make-ht "label" nil "source" code))
              (gethash "note" params) nil))
    (let* ((payload (proxy-to-worker id "worker/macroexpand" params :preserve-json-types t))
           (failure (gethash "file_error" payload)))
      (if failure
          (%error-response state id (gethash "code" failure) (gethash "message" failure))
          (result id payload)))))

(define-tool "lisp-macroexpand" :description
 "Expand a macro call and show the resulting source.

Two ways to name what to expand:
1. FILE MODE — 'path' plus 'form_type' and 'form_name', the same addressing
   'lisp-edit-form' uses. Add 'sub_form' to expand a macro call nested INSIDE
   that top-level form (e.g. a 'with-...' block inside a defun). This is the
   reason to prefer this tool over calling macroexpand-1 through 'repl-eval':
   you never have to copy the form into a string and escape it.
2. CODE MODE — 'code' plus 'package', for a call site you compose yourself.

'level' controls how far to go:
  once (default) — one macroexpand-1 step, best for checking a macro you just wrote
  full           — repeat until the head is no longer a macro, or until 100 steps
  all            — walk the whole form and expand nested macros too. Output can
                   get very large; nested macro calls in the body are expanded
                   (loop, for one, expands down to special forms), but defun
                   itself is left in place, so a whole defun still comes back
                   headed by defun. Stops with an error after 1000 expansions.

PREREQUISITE: the macro must be DEFINED in the worker image. If the package
does not exist you get an error telling you to run 'load-system' first; after
editing a defmacro on disk, reload before expanding.

Output is printed lower-case, pretty-printed, and relative to the target
package, so it can be read as source. Shared-structure markers (#1=) are
suppressed unless the expansion is genuinely circular, in which case they are
switched on so printing terminates; depth and length are bounded regardless.

LIMITATIONS: expansion always uses a null lexical environment. 'sub_form'
detects an enclosing macrolet, symbol-macrolet, flet or labels that binds the
same name: a match below one is still expanded — the global definition is the
only one available — but is labelled as shadowed, so a result that differs from
what the compiler sees is never presented as correct. A binding pair of those
four operators is recognized as a binding position, skipped instead of expanded,
and reported in a note. Matching is otherwise positional-blind: it matches any
list whose head is the name, so the variable of a let binding pair is still
reported just like a call. Quoted subtrees and #'name are skipped, but the body
of #'(lambda ...) is searched, and a match inside a backquote template is
labelled as such.
'sub_form' cannot be combined with 'readtable' or used after a readtable
switch that removes sub-form positions. Expanding runs the macro's expander
function, i.e. arbitrary code, in the isolated worker process — or in the
server process itself when the worker pool is disabled."
 :args
 ((path :type :string :description
   "File containing the form; use with form_type and form_name")
  (form_type :type :string :description
   "Defining form type, e.g. defun, defmacro, define-tool")
  (form_name :type :string :description
   "Name of the form; supports 'name[N]' to pick the Nth match")
  (sub_form :type :string :description
   ;; Built from the variable so the prose and the cap cannot disagree.
   (format nil "Macro name to expand INSIDE the addressed form; expands ~
every call, up to ~D" *max-sub-form-matches*))
  (code :type :string :description
   "Source text of a form to expand; alternative to path")
  (package :type :string :description
   "Package to read and expand the form in -- the expander runs with *package* bound to it, as
compile-file runs it; defaults to the in-package in effect at the form, else CL-USER")
  (level :type :string :enum ("once" "full" "all") :description
   "Expansion depth: once (default), full, or all")
  (readtable :type :string :description
   "Named-readtable designator for files using custom reader macros")
  (print_level :type :integer :description
   "Maximum printed nesting depth (default 50; must stay finite)")
  (print_length :type :integer :description
   "Maximum printed list length (default 1000)")
  (max_output_length :type :integer :description
   "Maximum characters per expansion (default 50000)"))
 :body
  (handler-case
      (if *use-worker-pool*
          (progn
            (validate-macroexpand-request :path path :form-type form_type :form-name form_name
                                          :sub-form sub_form :code code :level level
                                          :readtable readtable)
            (%expand-in-worker state id path form_type form_name sub_form code package
                               level readtable print_level print_length max_output_length))
          (result id
                  (lisp-macroexpand :path path :form-type form_type
                                    :form-name form_name :sub-form sub_form
                                    :code code :package package :level level
                                    :readtable readtable :print-level print_level
                                    :print-length print_length
                                    :max-output-length max_output_length)))
    (arg-validation-error (e)
      (%error-response state id -32602 (validation-message e)))
    (file-unparseable-error (e)
      (%error-response state id -32602 (sanitize-for-json (princ-to-string e))))
    (error (e)
      (%error-response state id -32603
                       (sanitize-for-json (sanitize-error-message (format nil "~A" e)))))))
