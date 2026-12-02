;;;; src/server-instructions.lisp
;;;;
;;;; The instructions cl-mcp returns from initialize: the standing guidance an
;;;; agent gets from enabling the server, before it reads any tool description.
;;;;
;;;; With tool search, Claude Code defers every tool description and keeps only
;;;; tool names and these instructions in context, so this text is often the
;;;; only cl-mcp guidance a model has.  It is also cut: Claude Code truncates it
;;;; at 2,048 characters, from the end.  So it holds cross-tool rules only --
;;;; what one tool's description cannot say -- and the full guides stay in
;;;; prompts/.

(defpackage #:cl-mcp/src/server-instructions
  (:use #:cl)
  (:import-from #:cl-mcp/src/tools/registry
                #:enabled-tool-group-instructions)
  (:import-from #:cl-mcp/src/project-root #:project-root-guidance)
  (:import-from #:cl-mcp/src/proxy #:*use-worker-pool*)
  (:export #:+instructions-budget+
           #:+base-instructions+
           #:server-instructions))

(in-package #:cl-mcp/src/server-instructions)

(defparameter +instructions-budget+ 2048
  "Most characters the joined instructions may have, for any set of groups.
Claude Code truncates server instructions past 2,048 characters.")

(defparameter +base-instructions+
  "cl-mcp is a Common Lisp development server: a live SBCL REPL, ASDF loading and
structure-aware editing of Lisp source.

1. ~A To change roots, pass a server-visible path to fs-set-project-root.
2. Read and change .lisp/.asd only with cl-mcp tools, no shell command, script or
built-in Read/Edit: lisp-edit-form/lisp-patch-form for forms, fs-write-file only for
a new or unparseable file (see lisp-check-parens).
3. An edit changes the file only. Run load-system before repl-eval or code-* tools see
it; run-tests reloads its test system itself.

Loop: explore (clgrep-search; lisp-read-file collapsed, then name_pattern) -> try
(repl-eval with package) -> persist (lisp-edit-form) -> verify (load-system, run-tests).
Run tests and evaluate code with run-tests and repl-eval, not ros or sbcl from a shell."
  "Format control for the base instructions. Its argument describes the project root.
The three numbered
rules come first because a client may read only the opening.")

(defparameter +pooled-repl-instructions+
  "With the worker pool (default), repl-eval, load-system, run-tests, code-*,
clos-describe, lisp-macroexpand and inspect-object run in this session's own worker
image. If the worker is lost, reload systems and discard its object ids.
With the pool on, agent_id selects a subagent's REPL.
Use repl-close only for permanent retirement. Let idle timeout handle resumable agents."
  "REPL guidance for server instances that start the worker pool.")

(defparameter +inline-repl-instructions+
  "repl-eval, load-system, run-tests, code-*, clos-describe, lisp-macroexpand
and inspect-object run in the shared Lisp image."
  "REPL guidance for server instances that execute tools inline.")

(defun server-instructions ()
  "Return initialize guidance for the project root, REPL mode, and enabled groups.
The mode and groups follow the same settings as tools/list."
  (let ((repl-text (if *use-worker-pool* +pooled-repl-instructions+ +inline-repl-instructions+))
        (groups (enabled-tool-group-instructions)))
    (flet ((render (root)
             (format nil "~A~%~%~A~{~%~%~A~}"
                     (format nil +base-instructions+ root) repl-text groups)))
      (let ((text (render (project-root-guidance))))
        (if (<= (length text) +instructions-budget+)
            text
            (render "See fs-get-project-info for the current root."))))))
