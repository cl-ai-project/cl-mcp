;;;; src/test-runner/rove-report.lisp
;;;;
;;;; Failure details and tallies read from Rove's results.

(defpackage #:cl-mcp/src/test-runner/rove-report
  (:use #:cl)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht)
  (:import-from #:cl-mcp/src/utils/paths
                #:normalize-path-for-display)
  (:import-from #:cl-mcp/src/test-runner/printing
                #:%printed)
  (:import-from #:cl-mcp/src/test-runner/result
                #:%test-name-package
                #:make-failure-detail)
  (:export #:%rove-count-tests
           #:%rove-extract-assertions
           #:%rove-extract-selected-failures
           #:%safe-test-name))

(in-package #:cl-mcp/src/test-runner/rove-report)

;;; ---------------------------------------------------------------------------
;;; Rove Backend
;;; ---------------------------------------------------------------------------

(defun %dissect-function (package name)
  "Return dissect's function NAME in PACKAGE, or NIL when PACKAGE is NIL or has
no such function: dissect comes with Rove and is resolved at run time."
  (let ((symbol (and package (find-symbol name package))))
    (and symbol (fboundp symbol) (fdefinition symbol))))

(defun %frame-owner-package (call)
  "Return the package of the name a backtrace frame's CALL runs, or NIL when it
names none: a symbol's own; for (:METHOD NAME ...), (FLET NAME :IN OUTER) and
the like, NAME's, or OUTER's when NAME is no symbol; for (LAMBDA ... :IN
OUTER), OUTER's when it is a symbol.  (SETF NAME) counts as NAME."
  (labels ((owner (designator)
             (typecase designator
               (null nil)
               (symbol (symbol-package designator))
               (cons (if (and (eq (first designator) 'setf) (symbolp (second designator)))
                         (symbol-package (second designator))
                         (owner-of-call designator)))
               (t nil)))
           (owner-of-call (form)
             (let ((in (member :in form)))
               (case (first form)
                 ((lambda) (and in (symbolp (second in)) (owner (second in))))
                 ((flet labels) (or (owner (second form)) (and in (owner (second in)))))
                 (t (owner (second form)))))))
    (typecase call
      (symbol (symbol-package call))
      (cons (owner-of-call call))
      (t nil))))

(defun %package-named-p (package names)
  "True when PACKAGE's name is one of NAMES, an entry ending in / or - being a
prefix (\"SB-\", \"ROVE/\") and any other a whole name (\"ROVE\"), so ROVER-APP
is not Rove's."
  (and package
       (let ((name (package-name package)))
         (some (lambda (entry)
                 (if (find (char entry (1- (length entry))) "/-")
                     (uiop:string-prefix-p entry name)
                     (string= entry name)))
               names))))

(defun %rove-first-user-frame (stacks package)
  "Return where the error in STACKS, a Rove assertion's dissect frames, was
signalled: the first frame of the test's own code, as \"NAME\", \"NAME (file)\"
or \"NAME (file:line)\", printed as PACKAGE reads it.  Frames are told apart by
the package of the name they run (%FRAME-OWNER-PACKAGE), not by how it prints:
CL's, SBCL's, dissect's and cl-mcp's are passed over, and the first of Rove's
ends the walk, since below it is the runner, whose frames say nothing about the
test.  NIL when no frame of the test's code is above it, or dissect is absent."
  (let* ((dissect (find-package :dissect))
         (call-fn (%dissect-function dissect "CALL"))
         (file-fn (%dissect-function dissect "FILE"))
         (line-fn (%dissect-function dissect "LINE"))
         (*package* (if (packagep package) package *package*)))
    (when call-fn
      (dolist (frame stacks)
        (let* ((call (ignore-errors (funcall call-fn frame)))
               (owner (%frame-owner-package call)))
          (cond ((%package-named-p owner '("ROVE" "ROVE/")) (return nil))
                ((or (null call)
                     (stringp call)
                     (%package-named-p owner '("COMMON-LISP" "SB-" "DISSECT" "CL-MCP"
                                               "CL-MCP/SRC/" "UIOP" "UIOP/" "ASDF"
                                               "ASDF/"))))
                (t
                 (let ((text (ignore-errors (let ((*print-pretty* nil))
                                              (%printed call))))
                       (file (and file-fn (ignore-errors (funcall file-fn frame))))
                       (line (and line-fn (ignore-errors (funcall line-fn frame)))))
                   (when text
                     (return (format nil "~A~@[ (~A~@[:~D~])~]"
                                     text
                                     (and file (or (ignore-errors
                                                    (normalize-path-for-display file))
                                                   (ignore-errors (namestring file))))
                                     line)))))))))))

(defun %rove-failure-detail (assertion package)
  "Return the failure detail for ASSERTION, a Rove FAILED-ASSERTION of a test
written in PACKAGE (MAKE-FAILURE-DETAIL).  An error escaping the test body is
recorded by Rove with the placeholder form T and the condition as its reason:
it gets no form, \"signalled\" true and \"error_frame\", where it was signalled.
A form that is NIL is shown as NIL, not left out as if unknown."
  (let* ((pkg (find-package :rove/core/result))
         (form (funcall (fdefinition (find-symbol "ASSERTION-FORM" pkg)) assertion))
         (reason (funcall (fdefinition (find-symbol "ASSERTION-REASON" pkg)) assertion))
         (signalled (and (typep reason 'condition) (eq form t)))
         (detail (make-failure-detail
                  :form (and (not signalled) form)
                  ;; With the silent reporter, Rove builds the default description
                  ;; on demand here. Leave the test body's own printer alone.
                  :description (let ((*print-circle* t)
                                     (*print-length* nil))
                                 (uiop:symbol-call pkg :assertion-description assertion))
                  :reason reason
                  :values (funcall (fdefinition (find-symbol "ASSERTION-VALUES" pkg)) assertion)
                  :source (funcall (fdefinition (find-symbol "ASSERTION-SOURCE-LOCATION" pkg))
                                   assertion)
                  :package package)))
    (cond (signalled
           (setf (gethash "signalled" detail) t)
           (let* ((stacks-sym (find-symbol "ASSERTION-STACKS" pkg))
                  (frame (and stacks-sym
                              (%rove-first-user-frame
                               (ignore-errors (funcall (fdefinition stacks-sym) assertion))
                               package))))
             (when frame
               (setf (gethash "error_frame" detail) frame))))
          ((null form)
           (setf (gethash "form" detail) "NIL")))
    detail))

(defun %rove-extract-assertions (test-node &optional package)
  "Recursively extract failed assertions from a Rove test node.
PACKAGE is the package the test was written in; see MAKE-FAILURE-DETAIL."
  (let* ((pkg (find-package :rove/core/result))
         (test-failed-fn (fdefinition (find-symbol "TEST-FAILED-TESTS" pkg)))
         (failed-assertion-class (find-symbol "FAILED-ASSERTION" pkg))
         (children (funcall test-failed-fn test-node)))
    (loop for child in children
          if (typep child failed-assertion-class)
            collect (%rove-failure-detail child package)
          else
            append (%rove-extract-assertions child package))))

(defun %safe-test-name (test-name-fn node)
  "Call TEST-NAME-FN on NODE, falling back gracefully on error.
Some Rove result objects (e.g., FAILED-ASSERTION) lack a TEST-NAME method."
  (handler-case (funcall test-name-fn node)
    (error ()
      (let* ((pkg (find-package :rove/core/result))
             (desc-sym (find-symbol "ASSERTION-DESCRIPTION" pkg)))
        (or (and desc-sym
                 (ignore-errors (funcall (fdefinition desc-sym) node)))
            "<unknown test>")))))

(defun %rove-extract-test-failures (stats &key single-test-p)
  "Extract all failure details from Rove stats.
When SINGLE-TEST-P is true, stats contain test results directly (no suite wrapper)."
  (let* ((pkg (find-package :rove/core/result))
         (stats-pkg (find-package :rove/core/stats))
         (test-name-fn (fdefinition (find-symbol "TEST-NAME" pkg)))
         (test-failed-fn (fdefinition (find-symbol "TEST-FAILED-TESTS" pkg)))
         (stats-failed-fn (fdefinition (find-symbol "STATS-FAILED-TESTS" stats-pkg)))
         (failed-tests (funcall stats-failed-fn stats))
         (results nil))
    (if single-test-p
        ;; Single test mode: failed-tests contains FAILED-TEST directly (deftest level)
        (loop for test-fail across failed-tests
              do (let ((test-name (%safe-test-name test-name-fn test-fail)))
                   (loop for testing-fail in (funcall test-failed-fn test-fail)
                         do (let ((testing-desc (%safe-test-name test-name-fn testing-fail))
                                   (assertions (%rove-extract-assertions testing-fail)))
                              (dolist (assertion assertions)
                                (setf (gethash "test_name" assertion)
                                      (format nil "~A / ~A" test-name testing-desc))
                                (push assertion results))))))
        ;; Suite mode: failed-tests contains FAILED-SUITE -> FAILED-TEST -> assertions
        (loop for suite-fail across failed-tests
              do (loop for test-fail in (funcall test-failed-fn suite-fail)
                       do (loop for testing-fail in (funcall test-failed-fn test-fail)
                                do (let ((test-name (%safe-test-name test-name-fn test-fail))
                                          (testing-desc (%safe-test-name test-name-fn testing-fail))
                                          (assertions (%rove-extract-assertions testing-fail)))
                                     (dolist (assertion assertions)
                                       (setf (gethash "test_name" assertion)
                                             (format nil "~A / ~A" test-name testing-desc))
                                       (push assertion results)))))))
    (nreverse results)))

(defun %rove-result-symbol (name)
  "Return Rove's ROVE/CORE/RESULT symbol NAME, resolved at run time since Rove
need not be loaded when this file is compiled."
  (find-symbol name (find-package :rove/core/result)))

(defun %rove-node-children (node)
  "Return everything Rove recorded under NODE: its assertions and the tests
(TESTING blocks, nested deftests) inside it."
  (flet ((children (name)
           (funcall (fdefinition (%rove-result-symbol name)) node)))
    (append (children "PASSED-TESTS") (children "FAILED-TESTS") (children "PENDING-TESTS"))))

(defun %rove-tally (node)
  "Return (values CHECKS SKIP-REASONS FAILURES) over NODE, a Rove test result,
and every test nested in it however deep: the passed assertions, the
descriptions of the skips (pending assertions) and the failed assertions or
nested tests.

Rove records (SKIP ...) as a pending assertion and still makes the test that
holds only skips a PASSED-TEST, so the node's class cannot tell a test that
checked something from one that checked nothing."
  (let ((test-class (%rove-result-symbol "TEST"))
        (pending-class (%rove-result-symbol "PENDING"))
        (failed-class (%rove-result-symbol "FAILED"))
        (description (fdefinition (%rove-result-symbol "ASSERTION-DESCRIPTION")))
        (checks 0)
        (reasons '())
        (failures 0))
    (labels ((walk (node)
               (dolist (child (%rove-node-children node))
                 (cond ((typep child test-class)
                        (when (typep child failed-class) (incf failures))
                        (walk child))
                       ((typep child pending-class)
                        (push (let ((text (ignore-errors (funcall description child))))
                                (if (stringp text) text "(no reason given)"))
                              reasons))
                       ((typep child failed-class) (incf failures))
                       (t (incf checks))))))
      (walk node))
    (values checks (nreverse reasons) failures)))

(defun %rove-count-tests (entries)
  "Count ENTRIES, the results Rove kept for a run's tests, one per test.
Returns (values PASSED FAILED PENDING SKIPPED).

A test fails when it or anything nested in it failed.  A test whose only
results are skips, however deep in TESTING blocks, is PENDING: it checked
nothing, and a pass would say it had.  Every other test passed.  SKIPPED holds
one entry per test that skipped anything -- those counted as pending, and
those that passed or failed but left part unchecked -- as a hash-table with
test_name, status (\"pending\", \"passed\" or \"failed\", as counted) and reasons,
so a skip is never lost inside a pass.  An entry that is not a
test result (an assertion Rove left at the top) counts by its own class."
  (let ((test-class (%rove-result-symbol "TEST"))
        (failed-class (%rove-result-symbol "FAILED"))
        (pending-class (%rove-result-symbol "PENDING"))
        (test-name (fdefinition (%rove-result-symbol "TEST-NAME")))
        (passed 0) (failed 0) (pending 0) (skipped '()))
    (dolist (entry entries)
      (if (typep entry test-class)
          (multiple-value-bind (checks reasons failures) (%rove-tally entry)
            (let ((status (cond ((or (typep entry failed-class) (plusp failures))
                                 (incf failed) "failed")
                                ((and reasons (zerop checks)) (incf pending) "pending")
                                (t (incf passed) "passed"))))
              (when reasons
                (push (make-ht "test_name" (princ-to-string (%safe-test-name test-name entry))
                               "status" status
                               "reasons" (coerce reasons 'vector))
                      skipped))))
          (cond ((typep entry failed-class) (incf failed))
                ((typep entry pending-class) (incf pending))
                (t (incf passed)))))
    (values passed failed pending (nreverse skipped))))

(defun %rove-extract-selected-failures (results)
  "Extract failure details from selected test RESULTS returned by rove:run-tests.
Handles test nodes (with TEST-NAME) containing (testing ...) blocks.
Also includes defensive handling for bare FAILED-ASSERTION objects in case
a future Rove version returns them directly instead of crashing."
  (let* ((pkg (find-package :rove/core/result))
         (test-name-fn (fdefinition (find-symbol "TEST-NAME" pkg)))
         (failed-assertion-class (find-symbol "FAILED-ASSERTION" pkg))
         (failure-details nil))
    (dolist (test-result results)
      (if (typep test-result failed-assertion-class)
          ;; A direct assertion has no test name, so its form prints in the
          ;; runner's package.
          (let ((detail (%rove-failure-detail test-result nil)))
            (setf (gethash "test_name" detail) (princ-to-string test-result))
            (push detail failure-details))
          ;; Test node — recurse via %rove-extract-assertions
          (let* ((name (funcall test-name-fn test-result))
                 (test-name (princ-to-string name))
                 (assertions (%rove-extract-assertions test-result
                                                       (%test-name-package name))))
            (dolist (assertion assertions)
              (setf (gethash "test_name" assertion) test-name)
              (push assertion failure-details)))))
    (nreverse failure-details)))
