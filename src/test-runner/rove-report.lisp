;;;; src/test-runner/rove-report.lisp
;;;;
;;;; Failure details and tallies read from Rove's results.

(defpackage #:cl-mcp/src/test-runner/rove-report
  (:use #:cl)
  (:import-from #:cl-mcp/src/utils/paths
                #:normalize-path-for-display)
  (:import-from #:cl-mcp/src/test-runner/printing
                #:%printed)
  (:import-from #:cl-mcp/src/test-runner/result
                #:%test-name-package
                #:make-failure-detail
                #:record-test-observations)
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

(defun %resolve-printed-symbol (token home)
  "Return the symbol TOKEN, the text of one, names, or an uninterned symbol of that
name when this image has none: nothing is interned.  A TOKEN without a package
prefix is looked up in *PACKAGE*, where Rove printed it, and then in HOME."
  (let ((out (make-string-output-stream))
        (package nil)
        (prefixed nil)
        (quoted nil)
        (index 0))
    (loop while (< index (length token))
          do (let ((char (char token index)))
               (cond ((and (char= char #\\) (< (1+ index) (length token)))
                      (incf index)
                      (write-char (char token index) out))
                     ((char= char #\|) (setf quoted (not quoted)))
                     (quoted (write-char char out))
                     ((char= char #\:)
                      (let ((prefix (get-output-stream-string out)))
                        (unless prefixed
                          (setf prefixed t
                                package (find-package (if (string= prefix "")
                                                          '#:keyword
                                                          prefix))))))
                     (t (write-char (char-upcase char) out))))
             (incf index))
    (let ((name (get-output-stream-string out)))
      (dolist (candidate (if prefixed (list package) (list *package* home))
                         (make-symbol name))
        (when candidate
          (multiple-value-bind (symbol status) (find-symbol name candidate)
            (when status (return symbol))))))))

(defun %parse-printed-frame (text home)
  "Read the function name out of TEXT, a backtrace frame as SBCL prints one: \"2:
(NAME ARGUMENT ...) [tag]\".  Return the name as dissect's CALL gives it, a symbol
or a list such as (:METHOD NAME (CLASS)), and the text it was read from; NIL when
TEXT is no such frame.  Symbols are resolved by %RESOLVE-PRINTED-SYMBOL, with HOME
passed on.  Not read by READ, which would intern what it met and signal at the
#<...> of an argument."
  (let* ((colon (search ": (" text))
         (start (if colon (+ colon 3) (length text)))
         (index start))
    (labels ((fail () (return-from %parse-printed-frame nil))
             (peek () (if (< index (length text)) (char text index) (fail)))
             (next () (prog1 (peek) (incf index)))
             (blankp (char) (member char '(#\Space #\Tab #\Newline)))
             (skip-blanks () (loop while (blankp (peek)) do (incf index)))
             (datum ()
               (skip-blanks)
               (case (peek)
                 (#\( (next)
                  (loop do (skip-blanks)
                        until (char= (peek) #\))
                        collect (datum)
                        finally (next)))
                 (#\) (fail))
                 (#\" (next)
                  (with-output-to-string (out)
                    (loop for char = (next)
                          until (char= char #\")
                          do (write-char (if (char= char #\\) (next) char) out))))
                 (t (token))))
             (token ()
               ;; #<...> may hold anything, blanks and parentheses included.
               (when (eql index (search "#<" text :start2 index)) (fail))
               (let ((from index)
                     (quoted nil))
                 (loop for char = (peek)
                       until (and (not quoted) (or (blankp char) (find char "()\"")))
                       do (next)
                          (case char
                            (#\\ (next))
                            (#\| (setf quoted (not quoted)))))
                 (%resolve-printed-symbol (subseq text from index) home))))
      (let ((name (datum)))
        (values name (string-trim '(#\Space #\Newline) (subseq text start index)))))))

(defun %all-interned-p (name)
  "True when every symbol in NAME, a frame's function name, has a package."
  (typecase name
    (cons (every #'%all-interned-p name))
    (symbol (or (null name) (symbol-package name)))
    (t t)))

(defun %rove-frame-description (frame home)
  "Return what FRAME, one of a Rove assertion's stacks, runs: its function's name
as dissect's CALL gives it, that name's text as HOME reads it, and the file and
line, NIL when unknown.  Rove keeps dissect's frame objects, or, on SBCL since
2026-12, each frame's printed call, which has no file."
  (flet ((name-text (call)
           (ignore-errors
            (let ((*package* home) (*print-pretty* nil)) (%printed call)))))
    (if (stringp frame)
        (multiple-value-bind (call text) (%parse-printed-frame frame home)
          (values call (if (%all-interned-p call) (name-text call) text) nil nil))
        (flet ((ask (name)
                 (let ((function (%dissect-function (find-package :dissect) name)))
                   (and function (ignore-errors (funcall function frame))))))
          (let ((call (ask "CALL")))
            (values call (name-text call) (ask "FILE") (ask "LINE")))))))

(defun %rove-first-user-frame (stacks package)
  "Return where the error in STACKS, a Rove assertion's frames, was signalled:
the first frame of the test's own code, as \"NAME\", \"NAME (file)\" or \"NAME
(file:line)\", printed as PACKAGE reads it.  Frames are told apart by
the package of the name they run (%FRAME-OWNER-PACKAGE), not by how it prints:
CL's, SBCL's, dissect's and cl-mcp's are passed over, and the first of Rove's
ends the walk, since below it is the runner, whose frames say nothing about the
test.  NIL when no frame of the test's code is above it, or none can be read
(%ROVE-FRAME-DESCRIPTION)."
  (let ((home (if (packagep package) package *package*)))
    (dolist (frame stacks)
      (multiple-value-bind (call text file line) (%rove-frame-description frame home)
        (let ((owner (%frame-owner-package call)))
          (cond ((%package-named-p owner '("ROVE" "ROVE/")) (return nil))
                ((or (null call)
                     (null text)
                     (stringp call)
                     (%package-named-p owner '("COMMON-LISP" "SB-" "DISSECT" "CL-MCP"
                                               "CL-MCP/SRC/" "UIOP" "UIOP/" "ASDF"
                                               "ASDF/"))))
                (t
                 (return (format nil "~A~@[ (~A~@[:~D~])~]"
                                 text
                                 (and file (or (ignore-errors
                                                (normalize-path-for-display file))
                                               (ignore-errors (namestring file))))
                                 line)))))))))

(defun %rove-signalled-p (form reason)
  "Recognize Rove's placeholder for an error escaping the body."
  (and (eq form t) (typep reason 'condition)))

(defun %rove-failure-detail (assertion package &optional test-name)
  "Return the failure detail for ASSERTION, a Rove FAILED-ASSERTION of a test
written in PACKAGE (MAKE-FAILURE-DETAIL).  An error escaping the test body is
recorded by Rove with the placeholder form T and the condition as its reason:
it gets no form, \"signalled\" true and \"error_frame\", where it was signalled.
A form that is NIL is shown as NIL, not left out as if unknown."
  (let* ((pkg (find-package :rove/core/result))
         (form (funcall (fdefinition (find-symbol "ASSERTION-FORM" pkg)) assertion))
         (reason (funcall (fdefinition (find-symbol "ASSERTION-REASON" pkg)) assertion))
         (signalled (%rove-signalled-p form reason))
         (detail (make-failure-detail
                  :test-name test-name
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

(defun %rove-extract-assertions (test-node &optional package test-name)
  "Recursively extract failed assertions from a Rove test node.
Pass the outer TEST-NAME and its PACKAGE through every nested TESTING block."
  (let* ((pkg (find-package :rove/core/result))
         (test-failed-fn (fdefinition (find-symbol "TEST-FAILED-TESTS" pkg)))
         (failed-assertion-class (find-symbol "FAILED-ASSERTION" pkg))
         (children (funcall test-failed-fn test-node)))
    (loop for child in children
          if (typep child failed-assertion-class)
            collect (%rove-failure-detail child package test-name)
          else
            append (%rove-extract-assertions child package test-name))))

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
  "Return the count of observed assertions, skip reasons and failure flag.
Count leaves below TESTING blocks. Rove represents an escaping error as a
failed assertion with a placeholder form, even if no check was reached."
  (let ((test-class (%rove-result-symbol "TEST"))
        (pending-class (%rove-result-symbol "PENDING"))
        (failed-class (%rove-result-symbol "FAILED"))
        (description (fdefinition (%rove-result-symbol "ASSERTION-DESCRIPTION")))
        (checks 0)
        (reasons '())
        (failed-p nil))
    (labels ((walk (child)
               (when (typep child failed-class) (setf failed-p t))
               (cond ((typep child test-class)
                      (mapc #'walk (%rove-node-children child)))
                     ((typep child pending-class)
                      (push (let ((text (ignore-errors (funcall description child))))
                              (if (stringp text) text "(no reason given)"))
                            reasons))
                     ((and (typep child failed-class)
                           (%rove-signalled-p
                            (uiop:symbol-call :rove/core/result :assertion-form child)
                            (uiop:symbol-call :rove/core/result :assertion-reason child))))
                     (t (incf checks)))))
      (walk node))
    (values checks (nreverse reasons) failed-p)))

(defun %rove-count-tests (entries observations &key package packages)
  "Count outcomes once per top-level test and add its checks to OBSERVATIONS.
PACKAGE identifies a whole suite, or PACKAGES gives the suite of each selected
entry in result order. A test with only skips is pending even if Rove passed it."
  (let ((test-class (%rove-result-symbol "TEST"))
        (test-name (fdefinition (%rove-result-symbol "TEST-NAME")))
        (passed 0) (failed 0) (pending 0))
    (dolist (entry entries)
      (multiple-value-bind (checks reasons failed-p) (%rove-tally entry)
        (ecase (record-test-observations
                observations (%safe-test-name test-name entry) checks reasons failed-p
                :entries (if (typep entry test-class) 1 0)
                :package (or package (pop packages)))
          (:passed (incf passed))
          (:failed (incf failed))
          (:pending (incf pending)))))
    (values passed failed pending)))

(defun %rove-extract-selected-failures (results &optional packages)
  "Extract failures from selected RESULTS and their PACKAGES in result order.
Handle nested TESTING blocks and bare assertions without a test name."
  (let* ((pkg (find-package :rove/core/result))
         (test-name-fn (fdefinition (find-symbol "TEST-NAME" pkg)))
         (failed-assertion-class (find-symbol "FAILED-ASSERTION" pkg)))
    (loop for node in results
          for package = (pop packages)
          if (typep node failed-assertion-class)
            collect (let ((detail (%rove-failure-detail node nil)))
                      (setf (gethash "test_name" detail) (princ-to-string node))
                      detail)
          else
            append (let* ((name (funcall test-name-fn node))
                          (owner (or package (%test-name-package name))))
                     (%rove-extract-assertions node owner name)))))
