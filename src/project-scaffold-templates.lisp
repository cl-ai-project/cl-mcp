;;;; src/project-scaffold-templates.lisp
;;;;
;;;; Template string constants for project-scaffold. Kept in a dedicated
;;;; file so that bulk literal content does not clutter the logic modules.
;;;; All templates use {{name}}, {{description}}, {{author}}, {{license}},
;;;; {{parent-prompts}}, {{test-framework}} placeholders resolved by
;;;; render-template in project-scaffold-core.
;;;;
;;;; The .asd and tests/main-test.lisp templates come in one variant per
;;;; supported test framework; project-scaffold-core picks the pair and
;;;; supplies {{test-framework}} as the matching human-readable label.

(defpackage #:cl-mcp/src/project-scaffold-templates
  (:use #:cl)
  (:export #:*asd-template-rove*
           #:*asd-template-fiveam*
           #:*rove-suite-guide*
           #:*claude-md-template*
           #:*common-lisp-claude-md-template*
           #:*agents-md-template*
           #:*readme-template*
           #:*gitignore-template*
           #:*main-lisp-template*
           #:*main-coalton-template*
           #:*main-test-template-rove*
           #:*main-test-template-fiveam*))

(in-package #:cl-mcp/src/project-scaffold-templates)

(defparameter *asd-template-rove*
  ";;;; {{name}}.asd

(asdf:defsystem \"{{name}}\"
  :class :package-inferred-system
  :description \"{{description}}\"
  :author \"{{author}}\"
  :license \"{{license}}\"
  :version \"0.1.0\"
  {{source-components}}
  :in-order-to ((test-op (test-op \"{{name}}/tests\"))))

(asdf:defsystem \"{{name}}/tests\"
  :class :package-inferred-system
  :depends-on (\"rove\"
               \"{{name}}\"
               \"{{name}}/tests/main-test\")
  :perform (test-op (o c)
                    (declare (ignore o))
                    ;; Rove indexes a suite only when it first sees its package.
                    ;; Refresh direct and indirect suites after moving the project.
                    ;; Require the index setter so missing suites cannot pass silently.
                    (let* ((index (uiop:find-symbol* '#:file-package :rove/core/suite/file))
                           (register (fdefinition (list 'setf index))))
                      (dolist (dep (asdf:registered-systems))
                        (when (uiop:string-prefix-p \"{{name}}/tests/\" dep)
                          (let* ((child (asdf:registered-system dep))
                                 (file (and child (first (asdf:component-children child))))
                                 (pkg (find-package (string-upcase dep))))
                            (when (and pkg (typep file 'asdf:cl-source-file))
                              (funcall register pkg (asdf:component-pathname file)))))))
                    ;; Running children separately can repeat an imported suite.
                    (unless (uiop:symbol-call :rove :run (asdf:component-name c))
                      (error \"{{name}}: test suite reported failures\"))))
"
  "Template for the generated project's .asd when the framework is Rove.
PLAN-SCAFFOLD escapes free-text metadata for Lisp string literals.
The source-components placeholder takes trusted ASDF syntax generated from
the selected language and the validated project name.
The same applies to *ASD-TEMPLATE-FIVEAM*.")

(defparameter *asd-template-fiveam*
  ";;;; {{name}}.asd

(asdf:defsystem \"{{name}}\"
  :class :package-inferred-system
  :description \"{{description}}\"
  :author \"{{author}}\"
  :license \"{{license}}\"
  :version \"0.1.0\"
  {{source-components}}
  :in-order-to ((test-op (test-op \"{{name}}/tests\"))))

(asdf:defsystem \"{{name}}/tests\"
  :class :package-inferred-system
  :depends-on (\"fiveam\"
               \"{{name}}\"
               \"{{name}}/tests/main-test\")
  ;; Runs the root suite, which covers every suite nested under it with
  ;; :in :{{name}} -- and only those.  A suite declared without :in is NOT
  ;; reached from here, so nest yours; see tests/main-test.lisp.
  :perform (test-op (o c)
                    (declare (ignore o c))
                    ;; run! prints the failures and returns false.  Dropping
                    ;; that value would let test-op complete normally, so CI
                    ;; would pass over a red suite.
                    (unless (uiop:symbol-call :fiveam :run! :{{name}})
                      (error \"{{name}}: test suite reported failures\"))))
"
  "Template for the generated project's .asd when the framework is FiveAM.
Runs the project's own root suite rather than every registered one:
FiveAM's suite registry is global, so a blanket run would also execute
the suites of every other system loaded into the image.  The suite is
named after the primary system, which is both the dominant idiom in the
wild and the spelling cl-mcp's own run-tests suite matcher looks for.
See *ASD-TEMPLATE-ROVE* for the escaping contract these placeholders
share.")

(defparameter *rove-suite-guide*
  "
### Adding a second Rove suite

Create `tests/other-test.lisp` with a temporary failing check.

```lisp
(uiop:define-package #:{{name}}/tests/other-test
  (:use #:cl #:rove))
(in-package #:{{name}}/tests/other-test)

(deftest deliberate-red
  (ok (= 2 3)))
```

In `{{name}}.asd`, replace the `:depends-on` list of `{{name}}/tests` with

```lisp
:depends-on (\"rove\"
             \"{{name}}\"
             \"{{name}}/tests/main-test\"
             \"{{name}}/tests/other-test\")
```

Register each test file directly. An `:import-from` in `main-test` can load a sibling
without running it. Keep the generated test operation so overlapping names do not
run a suite twice.

1. Run `run-tests` with {\"system\": \"{{name}}/tests\"}. Expect 1 pass and 1 failure.
   If `unreached_tests` lists the new test, check the direct dependencies.
2. Run `(asdf:test-system :{{name}})`. It must signal a test failure.
3. Replace the failing check with a real assertion and repeat both runs.
   Expect two passes and a normal return from ASDF.
"
  "Instructions for adding a second Rove test package to a generated project.")

(defparameter *claude-md-template*
  "# CLAUDE.md

## Agent Guidelines

@{{repl-prompt}}
@{{expert-prompt}}

## Project Overview

{{description}}

This project was scaffolded by cl-mcp's `project-scaffold` tool. It follows
cl-mcp's recommended structure: package-inferred-system + {{test-framework}}.

## Self-Hosted Development

Use cl-mcp tools for all Lisp code operations:

- Search: `clgrep-search`
- Read: `lisp-read-file`
- Edit: `lisp-edit-form`, `lisp-patch-form`
- Eval: `repl-eval`
- Tests: `run-tests` with {\"system\": \"{{name}}/tests\"}

## Testing

```lisp
;; From repl-eval
(asdf:test-system :{{name}})
```
{{rove-suite-guide}}

## Repository Structure

`src/`      Source code (package-inferred-system)
`tests/`    {{test-framework}} test suites
"
  "Template for the generated project's CLAUDE.md.")

(defparameter *common-lisp-claude-md-template*
  (concatenate 'string *claude-md-template*
               "
## Fixing a regression

1. **Before the first edit**, use cl-mcp's `load-system` to load the ASDF system `{{name}}`.
   In the `{{main-package}}` package, use `repl-eval` to define and call a temporary function such as
   `probe-regression`. Build fresh inputs on each call. Compare the result with the
   requirement and keep an example that exposes the bug. Say if you cannot reproduce it.
2. Save the fix to source. Prefer `lisp-patch-form` for a small change within a form.
   Reload with `load-system` and check that it succeeded. A failed reload can leave old
   definitions in memory.
3. **In the same worker**, use `repl-eval` to call the same function without redefining it.
   Retry the original example and a boundary case. Keep the temporary function out of
   source. Run the project's tests and report the results before and after the fix.

If the live worker is unavailable, use the project's test runner and report the limitation.
")
  "Common Lisp CLAUDE.md with regression instructions, rendered in a single pass.")

(defparameter *agents-md-template*
  "# Repository Guidelines

@{{repl-prompt}}
@{{expert-prompt}}

## Project Overview

{{description}}

See `CLAUDE.md` for full agent guidelines - this file mirrors the essentials
for tools that read `AGENTS.md` by convention.

## Build, Test, and Development

Load via `load-system` and iterate via `repl-eval`. Run the test suite with
`run-tests` using system name `{{name}}/tests`. The tests are written with
{{test-framework}}.

## Coding Style

Follow the Google Common Lisp Style Guide: 2-space indent, <=100 columns,
lisp-case identifiers, docstrings on public functions.
"
  "Template for the generated project's AGENTS.md.")

(defparameter *readme-template*
  "# {{name}}

{{description}}

## Usage

```lisp
(asdf:load-system :{{name}})
```

{{source-guide}}

## Tests

Written with {{test-framework}}.

```lisp
(asdf:test-system :{{name}})
```

## License

{{license}}
"
  "Template for the generated project's README.md.")

(defparameter *gitignore-template*
  "*.fasl
*.ufasl
*.x86f
*.cfasl
.asdf-cache/
"
  "Template for the generated project's .gitignore.")

(defparameter *main-lisp-template*
  ";;;; src/main.lisp

(defpackage #:{{name}}/src/main
  (:use #:cl))

(in-package #:{{name}}/src/main)
"
  "Template for the generated project's src/main.lisp.
Intentionally empty past (in-package ...): no stub defun or dangling
(:export ...) clauses so the first load-system does not pin symbols
into the worker image. Add your own defuns/defclasses below.")

(defparameter *main-coalton-template*
  "(cl:defpackage #:{{name}}/src/main
  (:use #:coalton #:coalton-prelude)
  (:export #:increment))

(cl:in-package #:{{name}}/src/main)

(coalton-toplevel
  (declare increment (Integer -> Integer))
  (define (increment value)
    (+ value 1)))
"
  "Template for the generated Coalton source component.")

(defparameter *main-test-template-rove*
  ";;;; tests/main-test.lisp

(uiop:define-package #:{{name}}/tests/main-test
  (:use #:cl #:rove))

(in-package #:{{name}}/tests/main-test)

(deftest scaffold-smoke
  (testing \"{{smoke-description}}\"
    (ok {{smoke-check}})))
"
  "Template for the generated project's tests/main-test.lisp under Rove.
The smoke assertion checks the Common Lisp package or the example Coalton function.
Both test templates use UIOP:DEFINE-PACKAGE to remove the old framework
from a loaded test package's :USE list before adding the new framework.")

(defparameter *main-test-template-fiveam*
  ";;;; tests/main-test.lisp

(uiop:define-package #:{{name}}/tests/main-test
  (:use #:cl #:fiveam))

(in-package #:{{name}}/tests/main-test)

(def-suite :{{name}}
  :description \"Root suite for {{name}}. Nest further suites under it with
(def-suite <name> :in :{{name}}), so one run covers the whole project.\")

(in-suite :{{name}})

(test scaffold-smoke
  \"{{smoke-description}}\"
  (is {{smoke-check}}))
"
  "Template for the generated project's tests/main-test.lisp under FiveAM.
Serves the same purpose as *MAIN-TEST-TEMPLATE-ROVE*, and additionally
establishes the project's root suite: FiveAM has no per-package test
discovery, so a suite the tooling can find has to be declared somewhere,
and the generated .asd's test-op runs exactly this one.")
