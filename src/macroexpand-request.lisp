(uiop:define-package #:cl-mcp/src/macroexpand-request
  (:use #:cl)
  (:recycle #:cl-mcp/src/macroexpand-request #:cl-mcp/src/lisp-macroexpand)
  (:import-from #:cl-mcp/src/tools/helpers #:arg-validation-error)
  (:import-from #:cl-mcp/src/utils/paths #:native-path-namestring)
  (:import-from #:cl-mcp/src/tools/response-builders #:expand-and-build-response)
  (:import-from #:cl-mcp/src/macroexpand-core
                #:*backquote-template-marker* #:*shadowed-binding-marker*)
  (:import-from #:cl-mcp/src/lisp-edit-form-core
                #:%detect-readtable-before-node
                #:%locate-target-form
                #:form-location-path
                #:form-location-text
                #:form-location-nodes
                #:form-location-node
                #:form-location-type
                #:form-location-package-name
                #:form-location-inactive-p
                #:form-location-snippet
                #:%parse-readtable-designator
                #:%resolve-named-readtable)
  (:import-from #:cl-mcp/src/cst
                #:cst-node-kind
                #:cst-node-value
                #:cst-node-children
                #:cst-node-start
                #:cst-node-end
                #:cst-node-start-line
                #:%in-package-form-p)
  (:export #:*max-sub-form-matches*
           #:lisp-macroexpand
           #:validate-macroexpand-request))

(in-package #:cl-mcp/src/macroexpand-request)

(defparameter *max-sub-form-matches* 10
  "Maximum number of SUB_FORM matches expanded in one call.
When more match, the extras are dropped and the response carries a note
saying so — a silently truncated list would read as full coverage.")

(defparameter *shadowing-operators*
  '("MACROLET" "SYMBOL-MACROLET" "FLET" "LABELS")
  "Operator names whose binding list can shadow a SUB_FORM name.
Compared case-insensitively against SYMBOL-NAME, never against a symbol:
symbols recovered from the CST can be homeless once package-context
teardown has run, so only their name is reliable.")

(defun %bare-symbol-name (name)
  "Return NAME without any package qualifier: \"pkg:sym\" becomes \"sym\"."
  (let ((colon (position #\: name :from-end t)))
    (if colon
        (subseq name (1+ colon))
        name)))

(defun %validate-level (level)
  "Signal ARG-VALIDATION-ERROR unless LEVEL is a recognized expansion level.
The :ENUM in the tool's arg spec only decorates the JSON schema; nothing
validates it at runtime, so an unknown level would otherwise surface as a
generic internal error.  Returns no useful value; call it for effect."
  (when (and level
             (not (member level '("once" "full" "all") :test #'string-equal)))
    (error 'arg-validation-error :arg-name "level"
           :message "level must be one of \"once\", \"full\" or \"all\"."))
  (values))

(defun %find-sub-forms (target sub-form)
  "Return the matches for SUB-FORM strictly inside TARGET.

Each match is a list (NODE IN-TEMPLATE BINDING-OPERATOR SHADOWED-BY):

  IN-TEMPLATE      true when the node sits inside a backquote template.
  BINDING-OPERATOR the lower-case operator name when this node IS a
                   binding pair rather than a call, else NIL.
  SHADOWED-BY      the lower-case operator name of the nearest enclosing
                   form that binds SUB-FORM, else NIL.

Comparison is case-insensitive and ignores any package qualifier written
in SUB-FORM, because symbols recovered from the CST may be homeless after
package-context teardown and only their SYMBOL-NAME is reliable.

A QUOTE subtree is not searched, and neither is #'name: nothing inside
them is evaluated in that position, so a match there would always be
fabricated.  The body of #'(lambda ...) IS searched.  Eclector reads it
as (FUNCTION (LAMBDA ...)), so skipping every FUNCTION subtree used to
hide the whole lambda -- yet its body is ordinary evaluated code, and a
call there is as real as any other.
A backquote template IS searched, because an unquoted island inside one --
`(foo ,(double-it x)) -- is a real call; skipping the template outright
would turn a false positive into a false negative.  Template matches
carry the flag instead, so the caller can label them.

Scope awareness is deliberately NOT an implementation of CL scoping
rules.  It is exactly this one rule: when a node's head names MACROLET,
SYMBOL-MACROLET, FLET or LABELS, its second :EXPR child is the binding
list, and a direct child of that binding list whose own head names
SUB-FORM is a binding position rather than a call.  When such a binding
exists, everything below that node is treated as shadowed for that name,
with no attempt to model which sub-forms the binding actually covers --
FLET's own binding bodies, for one, are outside it.  Over-reporting a
shadow is a hint the caller can check; under-reporting one produces a
confidently wrong expansion.

Matching is otherwise POSITIONAL-BLIND: any other list whose head names
SUB-FORM matches, so the variable of a LET binding pair is still reported
exactly like a call.  Recognizing every such position would require a
full code walker.

Nested self-similar calls overlap: (double-it (double-it n)) yields two
matches, the first of which contains the second."
  (let ((wanted (%bare-symbol-name sub-form))
        (binding-positions (make-hash-table :test #'eq))
        (found '()))
    (labels ((head-name (node)
               ;; The node's own read value, not its first child: eclector
               ;; synthesizes no child node for a reader-macro operator, so
               ;; '(f x), #'f and `(f x) each have the inner form as their
               ;; only child and would otherwise read as calls to whatever
               ;; they contain.  Reading the value also means comments,
               ;; which appear as :SKIPPED children, need no special case.
               (let ((value (cst-node-value node)))
                 (and (consp value)
                      (symbolp (car value))
                      (car value)
                      (symbol-name (car value)))))
             (operator-p (name operator)
               (and name (string-equal name operator)))
             (function-lambda-p (node)
               ;; #'(lambda ...) reads as (FUNCTION (LAMBDA ...)); the
               ;; lambda body is ordinary evaluated code, unlike #'name
               ;; which only references a function.  Compared by
               ;; SYMBOL-NAME because CST symbols can be homeless after
               ;; package-context teardown.
               ;; CONSP on the cdr before SECOND: source text really can
               ;; hold a dotted (function . x), and SECOND would raise a raw
               ;; TYPE-ERROR on it where the pre-branch walk simply skipped
               ;; the node.
               (let ((value (cst-node-value node)))
                 (and (consp value)
                      (consp (cdr value))
                      (consp (second value))
                      (symbolp (car (second value)))
                      (car (second value))
                      (member (symbol-name (car (second value)))
                              '("LAMBDA" "NAMED-LAMBDA")
                              :test #'string-equal))))
             (expr-children (node)
               ;; :SKIPPED children -- comments -- must not shift the
               ;; position of the binding list.
               (remove-if-not (lambda (child)
                                (eq (cst-node-kind child) :expr))
                              (cst-node-children node)))
             (register-bindings (node name)
               ;; Records every binding pair for WANTED under NODE and
               ;; returns the operator name when at least one exists, i.e.
               ;; when NODE shadows WANTED for its whole subtree.  Called
               ;; before descending, so the walk finds the registration
               ;; already in place when it reaches the pair itself.
               (when (and name
                          (member name *shadowing-operators* :test #'string-equal))
                 (let ((bindings (second (expr-children node)))
                       (operator nil))
                   (when bindings
                     (dolist (pair (expr-children bindings))
                       (let ((pair-name (head-name pair)))
                         (when (and pair-name (string-equal pair-name wanted))
                           (setf operator (string-downcase name))
                           (setf (gethash pair binding-positions) operator)))))
                   operator)))
             (walk (node in-template shadowed-by)
               (when (eq (cst-node-kind node) :expr)
                 (let ((name (head-name node)))
                   (when (and name (string-equal name wanted))
                     (push (list node in-template
                                 (gethash node binding-positions)
                                 shadowed-by)
                           found))
                   (unless (or (operator-p name "quote")
                               (and (operator-p name "function")
                                    (not (function-lambda-p node))))
                     (let ((nested (or in-template
                                       (operator-p name "quasiquote")))
                           ;; Innermost binder wins: it is the one whose
                           ;; definition the compiler would use here.
                           (deeper (or (register-bindings node name)
                                       shadowed-by)))
                       (dolist (child (cst-node-children node))
                         (walk child nested deeper))))))))
      (dolist (child (cst-node-children target))
        (walk child nil nil)))
    (nreverse found)))

(defun %binding-position-note (skipped sub-form file)
  "Return the advisory line describing the SKIPPED binding-position matches.
SKIPPED holds matches from %FIND-SUB-FORMS whose BINDING-OPERATOR is set.
They are never expanded -- the parent knows they are not calls -- so the
note is the only place they are reported, and it must say both what they
were and that nothing was done with them."
  (let ((count (length skipped))
        (sites (format nil "~{~A~^, ~}"
                       (loop for (node nil operator) in skipped
                             collect (format nil "~A (~A line ~D, ~A binding)"
                                             sub-form
                                             (file-namestring file)
                                             (cst-node-start-line node)
                                             operator)))))
    (if (= count 1)
        (format nil "NOTE: 1 match is a binding position, not a call, and was ~
skipped: ~A."
                sites)
        (format nil "NOTE: ~D matches are binding positions, not calls, and ~
were skipped: ~A."
                count sites))))

(defun %sub-form-entries (original target sub-form file)
  "Return (values ENTRIES NOTE) for every SUB-FORM match inside TARGET.
ENTRIES is a list of (LABEL . SOURCE) conses; NOTE carries the advisory
lines -- binding positions skipped, match list capped -- or NIL.

A match inside a backquote template is labelled as such: at that site it
is template data, not necessarily a call, and an unlabelled entry would
read exactly like a real call site.

A match in a binding position is not expanded at all.  It is not a call,
so the expander would be handed the binding pair as its argument list and
would answer with its own arity complaint, which reads like a defect in
the macro under inspection.  It is reported through NOTE instead.

A match below a binder for the same name IS expanded -- the null-lexical
expansion is the only one this tool can produce -- but its label carries
*SHADOWED-BINDING-MARKER* so the caller is told the result comes from the
global definition and is not what the compiler sees there."
  (let* ((matches (%find-sub-forms target sub-form))
         (skipped (remove-if-not #'third matches))
         (callable (remove-if #'third matches))
         (total (length callable))
         (skip-note (when skipped
                      (%binding-position-note skipped sub-form file))))
    (when (null matches)
      (error "No call to ~A found inside the addressed form in ~A."
             sub-form file))
    (when (null callable)
      ;; Every match was a binding position.  Saying only "no call found"
      ;; would hide the matches that were found and deliberately dropped.
      (error "No call to ~A found inside the addressed form in ~A. ~A"
             sub-form file skip-note))
    (let* ((kept (if (> total *max-sub-form-matches*)
                     (subseq callable 0 *max-sub-form-matches*)
                     callable))
           (cap-note (when (> total *max-sub-form-matches*)
                       (format nil "NOTE: ~D calls to ~A matched; showing the first ~D."
                               total sub-form *max-sub-form-matches*)))
           (notes (remove nil (list skip-note cap-note))))
      (values
       (loop for (node in-template nil shadowed-by) in kept
             for index from 1
             collect (cons (format nil "~A (~A line ~D)~A~A~A"
                                   sub-form
                                   (file-namestring file)
                                   (cst-node-start-line node)
                                   (if (> total 1)
                                       (format nil " [~D/~D]" index total)
                                       "")
                                   ;; The markers are shared parameters, not
                                   ;; literals: %FORMAT-MACROEXPAND-TEXT
                                   ;; searches the label for them.
                                   (if in-template
                                       *backquote-template-marker*
                                       "")
                                   (if shadowed-by
                                       *shadowed-binding-marker*
                                       ""))
                           (subseq original
                                   (cst-node-start node)
                                   (cst-node-end node))))
       (when notes
         (format nil "~{~A~^~%~}" notes))))))

(defun %package-in-effect-at (nodes offset)
  "Return the package named by the last IN-PACKAGE form before OFFSET, or NIL.

NODES are the file's top-level CST nodes in source order.  The file's
FIRST in-package is the wrong answer for the classic prologue --
(in-package :cl-user), (defpackage ...), (in-package :real-pkg) -- where
everything after it belongs to :real-pkg.  Reading the target in
COMMON-LISP-USER instead makes a macro that IS loaded look undefined, and
builds a whole-form expansion out of CL-USER symbols while presenting it
as correct.

:SKIPPED nodes -- comments -- are ignored, and an in-package form that
starts at or after OFFSET has not taken effect yet.  The designator is
extracted with cl-mcp/src/cst's own %IN-PACKAGE-FORM-P, so this answer
cannot drift from the one the parser used while reading the file."
  (let ((designator nil))
    (dolist (node nodes designator)
      (when (and (eq (cst-node-kind node) :expr)
                 (< (cst-node-start node) offset))
        (let ((name (%in-package-form-p (cst-node-value node))))
          (when name
            (setf designator name)))))))

(defun validate-macroexpand-request (&key path form-type form-name sub-form code level readtable)
  "Check macroexpansion arguments that do not depend on the source file."
  (%validate-level level)
  (when (and path code)
    (error 'arg-validation-error :arg-name "code"
           ;; FORMAT NIL, not a bare literal: see %COLLECT-FILE-SOURCES.
           :message (format nil "Provide either 'path' (with form_type and ~
form_name) or 'code', not both.")))
  (when (and (null path) (null code))
    (error 'arg-validation-error :arg-name "path"
           :message (format nil "Provide either 'path' (with form_type and ~
form_name) or 'code'.")))
  (when (and code sub-form)
    (error 'arg-validation-error :arg-name "sub_form"
           :message (format nil "sub_form applies to 'path' mode only: with ~
'code' there is no enclosing form to search in. Drop one of the two.")))
  (when path
    (unless form-type
      (error 'arg-validation-error :arg-name "form_type"
             :message "form_type is required when 'path' is given."))
    (unless form-name
      (error 'arg-validation-error :arg-name "form_name"
             :message "form_name is required when 'path' is given."))
    (when (and sub-form readtable)
      (error 'arg-validation-error :arg-name "sub_form"
             ;; FORMAT NIL, not a bare literal: ARG-VALIDATION-ERROR's report
             ;; prints :MESSAGE verbatim with ~A, so a "~" line continuation in
             ;; a plain string would reach the user as a literal tilde.
             :message (format nil "sub_form cannot be combined with 'readtable': ~
  a custom readtable forces the standard CL reader, which does not record ~
  sub-form positions. Drop one of the two arguments."))))
  (values))

(defun %collect-file-sources (path form-type form-name sub-form package readtable)
  "Locate the addressed form in PATH.
Returns (values ENTRIES PACKAGE-NAME NOTE SOURCE-READTABLE)."
  (let ((designator
          (handler-case (%parse-readtable-designator readtable :intern-missing-p nil)
            (error (e)
              (error "~A. Load the system that registers the readtable with load-system." e)))))
    (let* ((location (%locate-target-form path form-type form-name designator))
           (absolute (form-location-path location))
           (nodes (form-location-nodes location))
           (target (form-location-node location)))
      ;; A form under a feature expression false here (issue #321) is not
      ;; read by the server, and its macros may well be another
      ;; implementation's: there is nothing to expand it against.
      (when (form-location-inactive-p location)
        (error "~A ~A in ~A is under a feature expression false in this server, so it is ~
                not read here and cannot be expanded."
               form-type form-name path))
      ;; A form before the first IN-PACKAGE falls back to that declaration,
      ;; as the file's declared package is a better guess than CL-USER.
      (let ((package-name (or package
                              (%package-in-effect-at nodes
                                                     (cst-node-start target))
                              (form-location-package-name location)
                              "COMMON-LISP-USER"))
            (source-readtable (unless readtable
                                (%resolve-named-readtable
                                 (%detect-readtable-before-node nodes target)))))
        (if sub-form
            (progn
              ;; The argument guard above covers a readtable the CALLER
              ;; passed.  A file that declares its own (in-readtable ...)
              ;; switches cst.lisp to the standard CL reader for everything
              ;; after it, and that path records no children at all -- so
              ;; sub_form would report "no call found" for a call plainly
              ;; present.  Keying on the empty children rather than on the
              ;; declaration keeps this correct however the switch happened.
              (when (null (cst-node-children target))
                (error 'arg-validation-error :arg-name "sub_form"
                       :message (format nil "sub_form cannot be used with ~A: ~
the file declares its own readtable with an (in-readtable ...) form, which ~
forces the standard CL reader, and that reader records no sub-form ~
positions. Address the whole form without sub_form, or pass the nested ~
call itself as 'code'."
                                        (file-namestring absolute))))
              (multiple-value-bind (entries note)
                  (%sub-form-entries (form-location-text location) target sub-form
                                     (native-path-namestring absolute))
                (values entries package-name note source-readtable)))
            (values (list (cons (format nil "~A ~A (~A line ~D)"
                                        (form-location-type location) form-name
                                        (file-namestring absolute)
                                        (cst-node-start-line target))
                                (form-location-snippet location)))
                    package-name
                    nil
                    source-readtable))))))

(defun lisp-macroexpand (&key path form-type form-name sub-form code package
                              level readtable print-level print-length max-output-length)
  "Expand a source form or addressed file form in the current Lisp image.
Return the tool response payload."
  (validate-macroexpand-request :path path :form-type form-type :form-name form-name
                                :sub-form sub-form :code code :level level :readtable readtable)
  (multiple-value-bind (entries package-name note source-readtable)
      (if path
          (%collect-file-sources path form-type form-name sub-form package readtable)
          (values (list (cons nil code)) (or package "COMMON-LISP-USER")))
    (expand-and-build-response entries
                               :package package-name
                               :level (or level "once")
                               :readtable (or readtable source-readtable)
                               :print-level print-level
                               :print-length print-length
                               :max-output-length max-output-length
                               :note note
                               :sub-form-p (and sub-form t))))
