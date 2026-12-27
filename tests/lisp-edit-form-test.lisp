;;;; tests/lisp-edit-form-test.lisp

(defpackage #:cl-mcp/tests/lisp-edit-form-test
  (:use #:cl)
  (:import-from #:cl-mcp/tests/readtable-fixture
                #:call-with-qualified-readtable #:call-readtable-tool)
    (:import-from #:rove
                #:deftest
                #:testing
                #:ok
                #:ng
                #:skip)
  (:import-from #:cl-mcp/src/lisp-edit-form
                #:lisp-edit-form)
  (:import-from #:cl-mcp/src/lisp-patch-form
                #:lisp-patch-form)
  (:import-from #:cl-mcp/src/lisp-edit-form-core
                #:%normalize-string
                #:locate-form-in-nodes
                #:file-unparseable-error
                #:file-unparseable-message
                #:make-file-unparseable-condition
                #:check-edit-guard
                #:format-edit-guard-token
                #:parse-edit-guard-token
                #:edit-guard-conflict
                #:edit-guard-conflict-error)
  (:import-from #:cl-mcp/src/source-snapshot
                #:read-source-snapshot
                #:snapshot-range-digest)
  (:import-from #:cl-mcp/src/cst
                #:parse-top-level-forms
                #:cst-node-start
                #:cst-node-end)
  (:import-from #:cl-mcp/src/fs
                #:*fs-read-max-bytes*
                #:fs-read-file
                #:fs-write-file)
  (:import-from #:cl-mcp/src/log
                #:*log-level*
                #:*log-stream*)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht)
  (:import-from #:cl-mcp/src/utils/paths
                #:native-path-namestring)
  (:import-from #:bordeaux-threads
                #:make-thread
                #:join-thread
                #:thread-alive-p
                #:destroy-thread
                #:make-semaphore
                #:signal-semaphore
                #:wait-on-semaphore)
  (:import-from #:asdf
                #:system-source-directory)
  (:import-from #:uiop
                #:merge-pathnames*
                #:native-namestring
                #:ensure-directories-exist))

(in-package #:cl-mcp/tests/lisp-edit-form-test)

(setf cl-mcp/src/project-root:*project-root*
      (uiop:ensure-directory-pathname (system-source-directory :cl-mcp)))

;;; A package the CST reader reads the method fixtures below into.  Printing
;;; their symbols from any other package qualified them, which is what made
;;; defmethod form_names fail to match.
(defpackage #:cl-mcp-edit-form-method-fixture
  (:use #:cl))

(defun project-path (relative)
  "Return an absolute namestring under the cl-mcp project for RELATIVE."
  (native-namestring
   (merge-pathnames* relative (system-source-directory :cl-mcp))))

(defun with-temp-file (relative initial thunk)
  "Create RELATIVE file with INITIAL content, call THUNK with absolute path,
then clean up."
  (let ((abs (project-path relative)))
    (ensure-directories-exist abs)
    (fs-write-file relative initial)
    (unwind-protect
         (funcall thunk abs)
      (ignore-errors (delete-file abs)))))

(defun %edit-guard-for (path form-type form-name &key (version 1) omit-form-digest)
  "Build an edit_guard hash-table (design doc section 4.1) observing PATH's
current on-disk content for the form matching FORM-TYPE/FORM-NAME. Reads
PATH itself, independently of whatever lisp-edit-form call comes after --
standing in for an earlier clos-describe observation."
  (let* ((snapshot (read-source-snapshot path))
         (nodes (parse-top-level-forms (getf snapshot :text)))
         (node (locate-form-in-nodes nodes form-type form-name))
         (start (cst-node-start node))
         (end (cst-node-end node)))
    (apply #'make-ht
           "version" version
           "path" form-name
           "abs_path" (getf snapshot :abs-path)
           "file_digest" (getf snapshot :digest)
           "form_start" start
           "form_end" end
           (unless omit-form-digest
             (list "form_digest" (snapshot-range-digest snapshot start end))))))

(defun octets (&rest parts)
  "Return PARTS concatenated into one (UNSIGNED-BYTE 8) vector: a string part
is encoded as UTF-8, a vector part is taken byte for byte.  Lets a fixture
hold a byte no encoder would produce, such as a lone #xE9."
  (let ((out (make-array 0 :element-type '(unsigned-byte 8)
                           :adjustable t :fill-pointer 0)))
    (dolist (part parts (coerce out '(vector (unsigned-byte 8))))
      (let ((bytes (if (stringp part)
                       (sb-ext:string-to-octets part :external-format :utf-8)
                       part)))
        (loop for byte across bytes do (vector-push-extend byte out))))))

(defun file-octets (abs)
  "Return the bytes of the file at ABS as a (UNSIGNED-BYTE 8) vector, so a
test can compare a file with itself without decoding it."
  (with-open-file (in abs :element-type '(unsigned-byte 8))
    (let ((buffer (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence buffer in)
      buffer)))

(defun with-octet-file (relative bytes thunk)
  "Create RELATIVE holding exactly BYTES, call THUNK with its absolute path,
then clean up.  FS-WRITE-FILE encodes a string, so a file carrying an invalid
byte can only be written this way."
  (let ((abs (project-path relative)))
    (ensure-directories-exist abs)
    (with-open-file (out abs :direction :output :element-type '(unsigned-byte 8)
                             :if-exists :supersede)
      (write-sequence bytes out))
    (unwind-protect
         (funcall thunk abs)
      (ignore-errors (delete-file abs)))))

(defun %sized-lisp-source (total-length)
  "Return Lisp source of exactly TOTAL-LENGTH characters: a `target' defun
followed by a line comment padded with `x' out to TOTAL-LENGTH, for
guard read-limit tests. Built programmatically so the suite never commits
a large fixture file. TOTAL-LENGTH must be large enough to hold the fixed
prefix and trailing newline."
  (let* ((prefix (format nil "(defun target () :old)~%~%;; "))
         (suffix (string #\Newline))
         (pad (- total-length (length prefix) (length suffix))))
    (concatenate 'string prefix (make-string pad :initial-element #\x) suffix)))

(defun large-file-source (form-count)
  "Return Lisp source with a `target' defun followed by FORM-COUNT filler defuns.
Used to prove that a dry-run summary does not grow with the size of the file."
  (with-output-to-string (s)
    (format s "(defun target () :old)~%~%")
    (dotimes (i form-count)
      (format s "(defun filler-~D (x)~%  ;; padding to keep this fixture large~%  (+ x ~D))~%~%"
              i i))))

(deftest locate-form-in-nodes-finds-a-unique-match
  (testing "one matching node is returned with no error"
    (let ((nodes (parse-top-level-forms
                  (format nil "(defun other () 1)~%~%(defun target () :old)~%"))))
      (multiple-value-bind (node reason) (locate-form-in-nodes nodes "defun" "target")
        (ok node)
        (ok (null reason))))))

(deftest locate-form-in-nodes-reports-multiple-matches
  (testing "two matches without an index return no node and a descriptive reason"
    (let ((nodes (parse-top-level-forms
                  (format nil "(defmethod process ((x string))~%  x)~%~%~
(defmethod process ((x integer))~%  x)~%"))))
      (multiple-value-bind (node reason) (locate-form-in-nodes nodes "defmethod" "process")
        (ok (null node))
        (ok (and reason (search "Multiple matches" reason)
                 (search "[0]" reason) (search "[1]" reason)))))))

(deftest locate-form-in-nodes-returns-nil-for-an-absent-form
  (testing "no match is a plain absence, not an error"
    (let ((nodes (parse-top-level-forms (format nil "(defun other () 1)~%"))))
      (multiple-value-bind (node reason) (locate-form-in-nodes nodes "defun" "missing")
        (ok (null node))
        (ok (null reason))))))

(defun %replace-in-feature-fixture (source form-name content &rest options)
  "Write SOURCE, replace FORM-NAME's defun with CONTENT, and return the file's new
text and LISP-EDIT-FORM's ninth value, the feature expressions it kept."
  (with-temp-file "tests/tmp/edit-form-feature-expression.lisp" source
    (lambda (path)
      (let ((kept (nth-value 8 (apply #'lisp-edit-form :file-path path :form-type "defun"
                                      :form-name form-name :operation "replace"
                                      :content content options))))
        (values (fs-read-file path) kept)))))

(defparameter *adjacent-forms-source*
  (format nil "(define-unit :m :length 1)~%(define-unit :km :length 1000)~%~
               (define-unit :cm :length 1/100)~%")
  "One-line forms written with no blank line between them.")

(defparameter *commented-forms-source*
  (format nil "(defun alpha () 1)~%~%;; Comment describing beta.~%;; A second line of it.~%~
               (defun beta () 2)~%")
  "A form with a comment written directly above it, no blank line between.")

(deftest lisp-edit-form-keeps-a-comment-touching-the-form-with-it
  ;; normalize_blank_lines set the form apart from the text before it, the
  ;; comment included, so a replace left a blank line under the comment and an
  ;; insert_before put the new form between the comment and its definition.
  (testing "replace keeps the comment attached"
    (with-temp-file "tests/tmp/edit-form-comment.lisp" *commented-forms-source*
      (lambda (path)
        (lisp-edit-form :file-path path :form-type "defun" :form-name "beta"
                        :operation "replace" :content "(defun beta () 22)")
        (ok (search (format nil ";; A second line of it.~%(defun beta () 22)")
                    (fs-read-file path))
            (fs-read-file path)))))
  (testing "insert_before puts the new form above the comment"
    (with-temp-file "tests/tmp/edit-form-comment.lisp" *commented-forms-source*
      (lambda (path)
        (lisp-edit-form :file-path path :form-type "defun" :form-name "beta"
                        :operation "insert_before" :content "(defun alpha-2 () 12)")
        (ok (equal (format nil "(defun alpha () 1)~%~%(defun alpha-2 () 12)~%~%~
                                ;; Comment describing beta.~%;; A second line of it.~%~
                                (defun beta () 2)~%")
                   (fs-read-file path))
            (fs-read-file path)))))
  (testing "insert_before without normalization does the same"
    (with-temp-file "tests/tmp/edit-form-comment.lisp" *commented-forms-source*
      (lambda (path)
        (lisp-edit-form :file-path path :form-type "defun" :form-name "beta"
                        :operation "insert_before" :content "(defun alpha-2 () 12)"
                        :normalize-blank-lines nil)
        (ok (search (format nil "(defun alpha-2 () 12)~%~%;; Comment describing beta.")
                    (fs-read-file path))
            (fs-read-file path))))))

(deftest lisp-edit-form-reports-a-kept-prefix-without-the-comment-after-it
  ;; The kept prefix was reported with the comment after it, as if the comment
  ;; were part of the feature expression.
  (multiple-value-bind (text kept)
      (%replace-in-feature-fixture
       (format nil "#+sbcl~%;; SBCL has a good sqrt.~%(defun fast-sqrt (x) (sqrt x))~%")
       "fast-sqrt" "(defun fast-sqrt (x) (sqrt (float x)))")
    (ok (equal "#+sbcl" kept) (format nil "kept_feature_expression is the expression: ~S" kept))
    (ok (search (format nil "#+sbcl~%;; SBCL has a good sqrt.~%~
                             (defun fast-sqrt (x) (sqrt (float x)))")
                text)
        "and the comment is still in the file")))

(deftest lisp-edit-form-not-found-names-the-file-as-the-other-messages-do
  ;; It printed the absolute path, the only message of these tools that did,
  ;; and ran into the next sentence with no full stop.
  (with-temp-file "tests/tmp/edit-form-not-found.lisp" (format nil "(defun alpha () 1)~%")
    (lambda (path)
      (let ((message (handler-case
                         (progn (lisp-edit-form :file-path path :form-type "defun"
                                                :form-name "no-such" :operation "replace"
                                                :content "(defun no-such () 1)")
                                nil)
                       (error (e) (princ-to-string e)))))
        (ok (search "not found in tests/tmp/edit-form-not-found.lisp." message)
            (format nil "relative path and a full stop: ~S" message))))))

(deftest lisp-edit-form-names-the-line-of-the-form-it-matched
  ;; Two definitions of one name were told apart by an index alone, and no
  ;; answer said which line the form it edited started on.
  (with-temp-file "tests/tmp/edit-form-lines.lisp"
    (format nil "(defun twice () 1)~%~%(defun other () 0)~%~%(defun twice () 2)~%")
    (lambda (path)
      (let ((message (handler-case
                         (progn (lisp-edit-form :file-path path :form-type "defun"
                                                :form-name "twice" :operation "replace"
                                                :content "(defun twice () 3)")
                                nil)
                       (error (e) (princ-to-string e)))))
        (ok (search "twice, line 5" message)
            (format nil "the listing gives each match its line: ~S" message)))
      (let ((preview (lisp-edit-form :file-path path :form-type "defun"
                                     :form-name "twice[1]" :operation "replace"
                                     :content "(defun twice () 3)" :dry-run t)))
        (ok (eql 5 (gethash "line" preview)) "the dry run says where the form starts"))
      (ok (eql 3 (nth-value 10 (lisp-edit-form :file-path path :form-type "defun"
                                               :form-name "other" :operation "replace"
                                               :content "(defun other () 9)")))
          "and so does an applied edit")
      (ok (eql 3 (gethash "line" (lisp-edit-form :file-path path :form-type "defun"
                                                 :form-name "other" :operation "delete"
                                                 :dry-run t)))
          "and a delete"))))

(deftest lisp-edit-form-takes-no-comment-from-the-form-before
  ;; The comment block was found by walking lines upward, blind to the forms:
  ;; a string or #| |# comment whose last line starts with ; was taken for the
  ;; target's comment, and an insert_before landed inside it.
  (dolist (before (list (format nil "(defparameter *h* \"~%;;;; generated\")")
                        (format nil "#| note~%; end |#")))
    (testing before
      (with-temp-file "tests/tmp/edit-form-floor.lisp"
        (format nil "~A~%(defun b () 2)~%" before)
        (lambda (path)
          (lisp-edit-form :file-path path :form-type "defun" :form-name "b"
                          :operation "insert_before" :content "(defun new () 1)")
          (let ((text (fs-read-file path)))
            (ok (search before text) (format nil "the form before is untouched: ~S" text))
            (ok (< (search before text) (search "(defun new" text))
                "the new form goes after it")))))))

(deftest lisp-edit-form-replace-with-the-same-form-changes-nothing
  ;; It reported `(would change)' with the original and the preview identical,
  ;; and, applied, put a blank line on each side of the form, splitting the run.
  (dolist (content (list "(define-unit :km :length 1000)"
                         (format nil "  (define-unit :km :length 1000)~%~%")))
    (testing (format nil "content ~S" content)
      (with-temp-file "tests/tmp/edit-form-noop.lisp" *adjacent-forms-source*
        (lambda (path)
          (let ((preview (lisp-edit-form :file-path path :form-type "define-unit"
                                         :form-name "km" :operation "replace"
                                         :content content :dry-run t)))
            (ok (null (gethash "would_change" preview)) "a dry run says no change"))
          (ok (null (nth-value 2 (lisp-edit-form :file-path path :form-type "define-unit"
                                                 :form-name "km" :operation "replace"
                                                 :content content)))
              "the call reports no change")
          (ok (equal *adjacent-forms-source* (fs-read-file path)) "and the file is as it was"))))))

(deftest lisp-edit-form-replace-says-when-it-normalizes-the-blank-lines-around
  (testing "a real edit inside a run of adjacent forms says the spacing changed too"
    (with-temp-file "tests/tmp/edit-form-noop.lisp" *adjacent-forms-source*
      (lambda (path)
        (let ((preview (lisp-edit-form :file-path path :normalize-blank-lines t :form-type "define-unit"
                                       :form-name "km" :operation "replace"
                                       :content "(define-unit :km :length 1000.0)"
                                       :dry-run t)))
          (ok (eq t (gethash "blank_lines_normalized" preview))))
        (ok (eq t (nth-value 9 (lisp-edit-form :file-path path :normalize-blank-lines t :form-type "define-unit"
                                               :form-name "km" :operation "replace"
                                               :content "(define-unit :km :length 1000.0)"))))
        (ok (search (format nil "1)~%~%(define-unit :km :length 1000.0)~%~%(define-unit :cm")
                    (fs-read-file path))
            "normalize_blank_lines still separates it, as before"))))
  (testing "with normalize_blank_lines off the run stays whole and nothing is said"
    (with-temp-file "tests/tmp/edit-form-noop.lisp" *adjacent-forms-source*
      (lambda (path)
        (ok (null (nth-value 9 (lisp-edit-form :file-path path :form-type "define-unit"
                                               :form-name "km" :operation "replace"
                                               :content "(define-unit :km :length 1000.0)"
                                               :normalize-blank-lines nil))))
        (ok (search (format nil "1)~%(define-unit :km :length 1000.0)~%(define-unit :cm")
                    (fs-read-file path))))))
  (testing "a form already set apart by blank lines changes nothing around it"
    (with-temp-file "tests/tmp/edit-form-noop.lisp"
        (format nil "(defun a () 1)~%~%(defun b () 2)~%~%(defun c () 3)~%")
      (lambda (path)
        (ok (null (nth-value 9 (lisp-edit-form :file-path path :form-type "defun"
                                               :form-name "b" :operation "replace"
                                               :content "(defun b () 22)"))))))))

(deftest lisp-edit-form-replace-keeps-the-feature-expression
  ;; The matched span starts at #+ or #-. A bare replacement must keep that prefix.
  (let ((source (format nil "(in-package :cl-user)~%~%#+(or sbcl ccl)~%(defun probe-b ()~%  :b)~%~%~
                             #+sbcl #+x86-64~%(defun probe-d () :d)~%~%~
                             #+sbcl ; only here~%(defun probe-e () :e)~%~%~
                             (defun probe-c () :c)~%")))
    (testing "a feature expression stays in front of the replaced form"
      (multiple-value-bind (text kept)
          (%replace-in-feature-fixture source "probe-b" "(defun probe-b () :b-edited)")
        (ok (search (format nil "#+(or sbcl ccl)~%(defun probe-b () :b-edited)") text))
        (ok (equal "#+(or sbcl ccl)" kept) "and the call says what it kept")))
    (testing "every expression of a stacked prefix stays"
      (multiple-value-bind (text kept)
          (%replace-in-feature-fixture source "probe-d" "(defun probe-d () :d-edited)")
        (ok (search (format nil "#+sbcl #+x86-64~%(defun probe-d () :d-edited)") text))
        (ok (equal "#+sbcl #+x86-64" kept))))
    (testing "a comment between the expression and the form stays with it"
      (ok (search (format nil "#+sbcl ; only here~%(defun probe-e () 1)")
                  (%replace-in-feature-fixture source "probe-e" "(defun probe-e () 1)"))))
    (testing "the expression goes after a comment the content opens with"
      (ok (search (format nil ";; new note~%#+(or sbcl ccl)~%(defun probe-b () :n)")
                  (%replace-in-feature-fixture source "probe-b"
                                               (format nil ";; new note~%(defun probe-b () :n)")))))
    (testing "content that carries its own feature expression replaces the old one"
      (multiple-value-bind (text kept)
          (%replace-in-feature-fixture source "probe-b"
                                       (format nil "#+(or sbcl ecl)~%(defun probe-b () :b)"))
        (ok (search (format nil "#+(or sbcl ecl)~%(defun probe-b () :b)") text))
        (ok (not (search "ccl" text)))
        (ok (null kept) "nothing was kept: the content chose its own")))
    (testing "a form without one is replaced as before"
      (multiple-value-bind (text kept)
          (%replace-in-feature-fixture source "probe-c" "(defun probe-c () :c2)")
        (ok (search (format nil "~%~%(defun probe-c () :c2)") text))
        (ok (null kept))))
    (testing "the same under a readtable argument, which locates forms with the CL reader"
      (ok (search (format nil "#+(or sbcl ccl)~%(defun probe-b () :rt)")
                  (%replace-in-feature-fixture source "probe-b" "(defun probe-b () :rt)"
                                               :readtable :standard))))
    (testing "a dry run previews the form with its expression and names it"
      (with-temp-file "tests/tmp/edit-form-feature-expression.lisp" source
        (lambda (path)
          (let ((preview (lisp-edit-form :file-path path :form-type "defun" :form-name "probe-b"
                                         :operation "replace" :dry-run t
                                         :content "(defun probe-b () :b-edited)")))
            (ok (eql 0 (search "#+(or sbcl ccl)" (gethash "preview_form" preview))))
            (ok (equal "#+(or sbcl ccl)" (gethash "kept_feature_expression" preview)))))))
    (testing "delete still removes the expression with its form"
      (with-temp-file "tests/tmp/edit-form-feature-expression.lisp" source
        (lambda (path)
          (lisp-edit-form :file-path path :form-type "defun" :form-name "probe-b"
                          :operation "delete")
          (ok (not (search "ccl" (fs-read-file path)))))))))

(defun %fresh-definition-value (path name features)
  "Load PATH under FEATURES with no old definitions that could mask a missing NAME."
  (let ((*features* features)
        (*package* (make-package (symbol-name (gensym "CL-MCP-EDIT-")) :use '(:cl))))
    (unwind-protect
         (progn
           (load path :verbose nil :print nil)
           (let ((symbol (find-symbol name)))
             (when (and symbol (fboundp symbol))
               (funcall symbol))))
      (delete-package *package*))))

(deftest lisp-edit-form-preserves-stacked-conditional-arguments
  ;; #520: an outer conditional still needs an argument after an inner one
  ;; supplies no value. Removing that argument can silently hide the next defun.
  (let ((*features* (set-difference *features* '(:audit-red :audit-blue :optional))))
    (flet ((refuse (source content prefix readtable &optional operation)
             (with-octet-file "tests/tmp/edit-stacked.lisp" (octets source)
               (lambda (path)
                 (dolist (dry-run '(t nil))
                   (let ((message
                           (handler-case
                               (progn
                                 (lisp-edit-form :file-path path :form-type "defun"
                                                 :form-name "target" :readtable readtable
                                                 :operation (or operation
                                                                (if content "replace" "delete"))
                                                 :content content :dry-run dry-run)
                                 nil)
                             (error (e) (princ-to-string e)))))
                     (ok (and message (search prefix message) (search "argument" message)))
                     (ok (equalp (octets source) (file-octets path)))))
                 (ok (eql 42 (%fresh-definition-value path "TARGET" *features*)))
                 (when (search "(defun tail" source)
                   (ok (eql 16 (%fresh-definition-value path "TAIL"
                                                       (cons :audit-red *features*)))))))))
      (testing "a delete cannot leave the outer conditional at EOF"
        (refuse (format nil "#+sbcl #+optional (defun alt () 0)~%(defun target () 42)~%")
                nil "#+sbcl" nil))
      (testing "a form inserted between the conditional and its argument would take its place"
        (refuse (format nil "#-audit-red #+audit-blue (defun alt () 14)~%(defun target () 42)~%")
                "(defun extra () 15)" "#-audit-red" nil "insert_before"))
      (testing "active conditions at edit time may also be false when loading"
        (refuse (format nil "#-audit-red #-audit-blue (defun alt () 14)~%(defun target () 42)~%")
                nil "#-audit-red" nil))
      (testing "a changed argument could hide tail when the outer condition is false"
        (dolist (middle '("" "#+audit-blue (defun skipped () 0)"))
          (let ((source (format nil "#-audit-red #| outer |# #+audit-blue (defun alt () 14)~%~
                                     ~A~%;; Target~%(defun target () 42)~%(defun tail () 16)~%"
                                middle)))
            (dolist (content '(nil "#+audit-blue (defun target () 42)" ";; removed"))
              (refuse source content "#-audit-red" :standard))))))))

(deftest lisp-edit-form-protects-a-sibling-inside-a-skipped-target
  ;; An inactive target gets its name from the first body, but the skipped
  ;; range can include a second body consumed by the outer conditional.
  (let ((*features* (set-difference *features* '(:optional :audit-other)))
        (source (format nil "#-sbcl #+optional (defun alt2 () 1)~%~
                              ;; A skipped form doesn't satisfy the outer conditional.~%~
                              #+audit-other (defun skipped () 0)~%~
                              (defun second-one () 2)~%(defun last-one () 3)~%")))
    (dolist (readtable '(nil :standard))
      (dolist (content '(nil "(defun alt2 () 4)" "#-sbcl #+optional (defun alt2 () 4)"))
        (with-octet-file "tests/tmp/edit-skipped-target.lisp" (octets source)
          (lambda (path)
            (dolist (dry-run '(t nil))
              (let ((message
                      (handler-case
                          (progn
                            (lisp-edit-form :file-path path :form-type "defun"
                                            :form-name "alt2" :readtable readtable
                                            :operation (if content "replace" "delete")
                                            :content content :dry-run dry-run)
                            nil)
                        (error (e) (princ-to-string e)))))
                (ok (and message (search "#-sbcl #+optional" message)
                         (search "argument" message)))
                (ok (equalp (octets source) (file-octets path)))))
            (ok (eql 3 (%fresh-definition-value path "LAST-ONE" *features*)))
            (ok (eql 2 (%fresh-definition-value path "SECOND-ONE"
                                                (cons :optional *features*))))))))
    (testing "a skipped target spanning only its own definition remains editable"
      (let* ((prefix "#-sbcl #-optional ")
             (tail (format nil "~%(defun last-one () 3)~%"))
             (before (octets prefix "(defun alt2 () 1)" tail))
             (after (octets prefix "(defun alt2 () 4)" tail)))
        (with-octet-file "tests/tmp/edit-skipped-target.lisp" before
          (lambda (path)
            (dolist (dry-run '(t nil))
              (lisp-edit-form :file-path path :form-type "defun" :form-name "alt2"
                              :operation "replace" :content "(defun alt2 () 4)"
                              :dry-run dry-run)
              (ok (equalp (if dry-run before after) (file-octets path))))
            (ok (eql 3 (%fresh-definition-value path "LAST-ONE" *features*)))
            ;; With :optional, deleting the prefix would expose LAST-ONE.
            (ok (rove:signals (lisp-edit-form :file-path path :form-type "defun"
                                              :form-name "alt2" :operation "delete")))
            (ok (equalp after (file-octets path)))))
        (with-octet-file "tests/tmp/edit-skipped-target.lisp" (octets prefix "(defun alt2 () 4)")
          (lambda (path)
            (lisp-edit-form :file-path path :form-type "defun" :form-name "alt2"
                            :operation "delete")
            (ok (not (search "alt2" (fs-read-file path))))))))))

(deftest lisp-edit-form-protects-the-argument-after-a-changed-conditional
  (let ((*features* (set-difference *features* '(:x :y))))
    (flet ((refuse (prefix replacement &key wrapped (name "alt") (expected "#+sbcl"))
             (let ((source (format nil "~A~A (defun alt () 0)~%;; next~%~
                                        (defun target () 42)~%(defun tail () 1)~A~%"
                                   (if wrapped "(progn " "") prefix (if wrapped ")" ""))))
               (with-octet-file "tests/tmp/edit-conditional-prefix.lisp" (octets source)
                 (lambda (path)
                   ;; Wrapper lookup needs the CST's child nodes.
                   (dolist (readtable (if wrapped '(nil) '(nil :standard)))
                     (dolist (dry-run '(t nil))
                       (let ((message
                               (handler-case
                                   (progn
                                     (lisp-edit-form :file-path path :form-type "defun"
                                                     :form-name name :readtable readtable
                                                     :operation (if replacement "replace" "delete")
                                                     :content replacement :dry-run dry-run)
                                     nil)
                                 (error (e) (princ-to-string e)))))
                         (ok (and message (search expected message) (search "argument" message)))
                         (ok (equalp (octets source) (file-octets path))))))
                   (ok (eql 42 (%fresh-definition-value path "TARGET" *features*)))
                   (let ((other (remove :sbcl *features*)))
                     (ok (eql 1 (%fresh-definition-value path "TAIL" other)))
                     (when (equal prefix "#+sbcl #+x")
                       (ok (null (%fresh-definition-value path "TARGET" other))))))))))
      (testing "adding, changing or dropping a condition changes the next form's visibility"
        (dolist (replacement '("#+sbcl #+x #+y (defun alt () 1)" "#+x (defun alt () 1)"
                               "#+sbcl #-y (defun alt () 1)" ";; removed" nil))
          (refuse "#+sbcl #+x" replacement))
        (refuse "" ";; added
#-x #| gap |# #+y (defun alt () 1)" :expected "#-x"))
      (testing "a new stack can also strand the outer reader at EOF"
        (with-octet-file "tests/tmp/edit-conditional-prefix.lisp" (octets "(defun alt () 0)")
          (lambda (path)
            (dolist (dry-run '(t nil))
              (ok (rove:signals
                   (lisp-edit-form :file-path path :form-type "defun" :form-name "alt"
                                   :operation "replace" :dry-run dry-run
                                   :content "#+sbcl #+x (defun alt () 1)")))
              (ok (equalp (octets "(defun alt () 0)") (file-octets path)))))))
      (testing "the same check applies between siblings in a wrapper"
        (refuse "#+sbcl #+sbcl" nil :wrapped t :name "target")
        (refuse "#+sbcl" "#+sbcl #+x (defun alt () 1)" :wrapped t)))))

(deftest lisp-edit-form-refuses-stacked-conditionals-in-inserted-forms
  (let ((*features* (set-difference *features* '(:ccl :x :y)))
        (source (format nil "(defun head () 2)~%(defun target () 42)~%(defun tail () 1)~%")))
    (flet ((refuse (operation name content &optional (prefix "#+sbcl"))
             (with-octet-file "tests/tmp/edit-conditional-insert.lisp" (octets source)
               (lambda (path)
                 (dolist (readtable '(nil :standard))
                   (dolist (dry-run '(t nil))
                     (let ((message
                             (handler-case
                                 (progn
                                   (lisp-edit-form :file-path path :form-type "defun"
                                                   :form-name name :operation operation
                                                   :readtable readtable :content content
                                                   :dry-run dry-run)
                                   nil)
                               (error (e) (princ-to-string e)))))
                       (ok (and message (search prefix message) (search "argument" message)))
                       (ok (equalp (octets source) (file-octets path))))))
                 (let ((other (cons :ccl (remove :sbcl *features*))))
                   (ok (eql 42 (%fresh-definition-value path "TARGET" other)))
                   (ok (eql 1 (%fresh-definition-value path "TAIL" other))))))))
      (refuse "insert_before" "target" "#-ccl #+sbcl (defun impl () 0)" "#-ccl")
      (refuse "insert_before" "target" "#+sbcl #+sbcl (defun new () 0)")
      (refuse "insert_after" "head" "#+sbcl #+sbcl (defun new () 0)")
      (refuse "insert_after" "head" "(defun extra () 2)
#+sbcl #| comment |# #+sbcl (defun new () 0)")
      ;; READ can consume a skipped form and the following form in one call.
      (refuse "insert_after" "head" "#-sbcl (defun skipped () 3)
#+sbcl ; between
#+sbcl (defun new () 0)")
      ;; A skipped form after the last readable form has no block span at all.
      (refuse "insert_before" "target" "(defun a () 1) (defun b () 2)
#-sbcl #+sbcl (defun new () 0)" "#-sbcl")
      (refuse "insert_after" "tail" "#+sbcl #+sbcl (defun last-one () 0)"))
    (testing "separate guards, nested forms, strings and comments do not form a stack"
      (with-temp-file "tests/tmp/edit-conditional-insert.lisp" source
        (lambda (path)
          (lisp-edit-form :file-path path :form-type "defun" :form-name "target"
                          :operation "insert_before"
                          :content ";; #+x #+y
#+(and (not ccl) sbcl) (defun a () \"#+x #+y\")
#+sbcl (defun b () (list #+sbcl #+sbcl 1 2))")
          (ok (equal "#+x #+y" (%fresh-definition-value path "A" *features*)))
          (ok (eql 42 (%fresh-definition-value path "TARGET" (remove :sbcl *features*)))))))))

(deftest lisp-edit-form-allows-safe-edits-after-reader-conditionals
  (let* ((crlf (format nil "~C~%" #\Return))
         (prefix (format nil "#-audit-red ; outer~A#+audit-blue (defun alt () 14)~A;; next~A"
                         crlf crlf crlf))
         (suffix (format nil "~A(defun tail () 16)~A" crlf crlf))
         (before (octets prefix "(defun target () 42)" suffix))
         (after (octets prefix "(defun target () 43)" suffix)))
    (with-octet-file "tests/tmp/edit-stacked-crlf.lisp" before
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target")))
          (dolist (dry-run '(t nil))
            (lisp-edit-form :file-path path :form-type "defun" :form-name "target"
                            :operation "replace" :content "(defun target () 43)"
                            :guard guard :dry-run dry-run)
            (ok (equalp (if dry-run before after) (file-octets path))))
          (ok (eql 16 (%fresh-definition-value path "TAIL" (cons :audit-red *features*))))
          (ok (handler-case
                  (progn
                    (lisp-edit-form :file-path path :form-type "defun" :form-name "target"
                                    :operation "delete" :guard guard)
                    nil)
                (edit-guard-conflict-error () t)))
          (ok (equalp after (file-octets path)))))))
  (testing "a single conditional or an intervening unconditional form ends the risk"
    (dolist (prefix '("#+audit-blue (defun alt () 0)"
                      "#+sbcl #+audit-blue (defun alt () 0) (defun other () 0)"
                      "#-sbcl #+audit-blue (defun alt () 0) (defun other () 0)"))
      (with-temp-file "tests/tmp/edit-single.lisp"
          (format nil "~A~%(defun target () 42)~%(defun tail () 16)~%" prefix)
        (lambda (path)
          (lisp-edit-form :file-path path :form-type "defun" :form-name "target"
                          :operation "delete")
          (ok (not (search "target" (fs-read-file path))))
          (ok (eql 16 (%fresh-definition-value path "TAIL" *features*))))))))

(defparameter *feature-twins-source*
  (format nil "(in-package :cl-user)~%~%#+ecl~%(defun impl (x)~%  (list :ecl x))~%~%~
               #-ecl~%(defun impl (x)~%  \"SBCL path.\"~%  (list :sbcl x))~%~%~
               #+ccl~%(defun other (x) x)~%~%~
               (defun plain (x) x)~%~%~
               (defun lone (x) x)~%~%~
               #+ecl~%(defun plain (x) (list :ecl x))~%~%~
               #+ecl~%(defmethod area ((s string)) :ecl-string)~%~%~
               (defmethod area ((s symbol)) :symbol)~%")
  "Definitions written twice, once for ECL and once for the rest: on SBCL the
reader skips the #+ecl twin, so only the other one can be addressed.")

(defun %twin-replace-outcome (form-type form-name content
                              &key (source *feature-twins-source*) readtable dry-run)
  "Replace FORM-TYPE FORM-NAME in SOURCE with CONTENT and return two values: the
refusal's message, or NIL when the replace went through, and the file's text
afterwards."
  (with-temp-file "tests/tmp/edit-form-feature-twins.lisp" source
    (lambda (path)
      (let ((message (handler-case
                         (progn (lisp-edit-form :file-path path :form-type form-type
                                                :form-name form-name :operation "replace"
                                                :content content :readtable readtable
                                                :dry-run dry-run)
                                nil)
                       (error (e) (princ-to-string e)))))
        (values message (fs-read-file path))))))

(deftest lisp-edit-form-replace-refuses-to-overwrite-a-feature-twin
  ;; Issue #316: content carrying #+ecl replaced the #-ecl definition, the only
  ;; one SBCL reads, so the file was left with two #+ecl copies and SBCL's
  ;; definition was gone, under a plain "Applied replace" summary.
  (testing "content under the twin's expression is refused, and nothing is written"
    (multiple-value-bind (message text)
        (%twin-replace-outcome "defun" "impl"
                               (format nil "#+ecl~%(defun impl (x)~%  (list :ecl-v2 x))"))
      (ok message "the replace is refused")
      (ok (equal *feature-twins-source* text) "the file is left as it was")
      (ok (and message (search "line 3" message) (search "line 7" message))
          "the message names the twin's line and the target's")
      (ok (and message (search "form_name \"#+ecl impl\"" message))
          "and says how to name the skipped form itself")))
  (testing "a dry run is refused the same way"
    (ok (%twin-replace-outcome "defun" "impl" (format nil "#+ecl~%(defun impl (x) :dry)")
                               :dry-run t)
        "dry run refused"))
  (testing "any spelling of a condition false here counts"
    (ok (%twin-replace-outcome "defun" "impl" (format nil "#+:ecl (defun impl (x) :kw)"))
        "#+:ecl")
    (ok (%twin-replace-outcome "defun" "impl" (format nil "#+ECL~%(defun impl (x) :up)"))
        "#+ECL")
    (ok (%twin-replace-outcome "defun" "impl" (format nil "#+(or ecl ccl)~%(defun impl (x) 1)"))
        "another expression false here")
    (ok (%twin-replace-outcome "defun" "impl"
                               (format nil "#+ecl #+cl-mcp-threads~%(defun impl (x) 1)"))
        "stacked expressions")
    (ok (%twin-replace-outcome "defun" "impl" (format nil "#-sbcl~%(defun impl (x) 1)"))
        "#-sbcl, which the twin's #+ecl is not spelled like"))
  (testing "an unconditional target with a twin is refused"
    (multiple-value-bind (message text)
        (%twin-replace-outcome "defun" "plain" (format nil "#+ecl~%(defun plain (x) :p)"))
      (ok message "is refused")
      (ok (equal *feature-twins-source* text) "and left as it was")))
  (testing "a method twin is matched by its whole signature"
    (ok (null (%twin-replace-outcome "defmethod" "area ((s symbol))"
                                     (format nil "#+ecl~%(defmethod area ((s symbol)) :e)")))
        "no #+ecl method on symbol exists, so this is a plain condition change")
    (ok (null (%twin-replace-outcome "defmethod" "area"
                                     (format nil "#+ecl~%(defmethod area ((s symbol)) :e)")))
        "the same with the method named by its name alone")
    (ok (%twin-replace-outcome "defmethod" "area ((s symbol))"
                               (format nil "#+ecl~%(defmethod area ((s string)) :e)"))
        "a #+ecl method on string exists, and the content is that method"))
  (testing "content that is the twin is refused whatever form_name named"
    (ok (%twin-replace-outcome "defun" "lone" (format nil "#+ecl~%(defun impl (x) :moved)"))
        "replacing lone with an #+ecl impl would put a second #+ecl impl in the file"))
  (testing "a condition false here is written when no skipped form is the same definition"
    (multiple-value-bind (message text)
        (%twin-replace-outcome "defun" "lone" (format nil "#+ccl~%(defun lone (x) :ccl)"))
      (ok (null message) "no skipped lone exists")
      (ok (search (format nil "#+ccl~%(defun lone (x) :ccl)") text)
          "the new condition is written"))
    (ok (null (%twin-replace-outcome "defun" "lone"
                                     (format nil "#+ccl ; other is here too~%(defun lone (x) 1)")))
        "a skipped form of another name under the same expression does not count"))
  (testing "content whose condition holds here is an ordinary replace"
    (multiple-value-bind (message text)
        (%twin-replace-outcome "defun" "impl" (format nil "#-ecl~%(defun impl (x) :edited)"))
      (ok (null message) "under the target's own expression")
      (ok (search (format nil "#-ecl~%(defun impl (x) :edited)") text) "applied")
      (ok (search ":ecl x" text) "the ECL twin untouched"))
    (ok (null (%twin-replace-outcome "defun" "impl" (format nil "#+sbcl~%(defun impl (x) 3)")))
        "under another expression that holds: this server keeps a definition"))
  (testing "a file read by the CL reader"
    (ok (%twin-replace-outcome "defun" "impl" (format nil "#+ecl~%(defun impl (x) :rt)")
                               :readtable :standard)
        "is refused the same way")
    (multiple-value-bind (message text)
        (%twin-replace-outcome "defun" "impl" "(defun impl (x) :rt-edited)"
                               :readtable :standard)
      (ok (null message) "a plain replace goes through")
      (ok (search (format nil "#+ecl~%(defun impl (x)~%  (list :ecl x))") text)
          "and leaves the skipped twin in place")
      (ok (search (format nil "#-ecl~%(defun impl (x) :rt-edited)") text)
          "while the target keeps its own expression")))
  (testing "a twin behind stacked expressions whose first holds"
    ;; The reader skips the guarded form and the outer #+sbcl takes the next
    ;; form, which came back as one node starting at the twin's #.
    (let ((source (format nil "(in-package :cl-user)~%~%#+sbcl #+ecl~%(defun impl (x) 2)~%~%~
                               #+sbcl #-ecl~%(defun impl (x) 1)~%~%(defun z () 3)~%")))
      (dolist (readtable '(nil :standard))
        (ok (%twin-replace-outcome "defun" "impl" (format nil "#+sbcl #+ecl~%(defun impl (x) 3)")
                                   :source source :readtable readtable)
            (format nil "content for the twin is refused (readtable ~S)" readtable))
        (multiple-value-bind (message text)
            (%twin-replace-outcome "defun" "impl" "(defun impl (x) 7)"
                                   :source source :readtable readtable)
          (ok (null message) (format nil "a plain replace goes through (readtable ~S)" readtable))
          (ok (search (format nil "#+sbcl #+ecl~%(defun impl (x) 2)") text)
              (format nil "and keeps the twin (readtable ~S)" readtable))
          (ok (search (format nil "#+sbcl #-ecl~%(defun impl (x) 7)") text)
              (format nil "while the target keeps its expressions (readtable ~S)" readtable))))))
  (testing "a twin written last in the file"
    (ok (%twin-replace-outcome "defun" "impl" (format nil "#+ecl~%(defun impl (x) 3)")
                               :source (format nil "(in-package :cl-user)~%~%#-ecl~%~
                                                    (defun impl (x) 1)~%~%#+ecl~%(defun impl (x) 2)~%"))
        "is found as well"))
  (testing "a skipped form that cannot be read is taken for a twin by its head and name"
    (ok (%twin-replace-outcome
         "defun" "impl" (format nil "#+ecl~%(defun impl (x) :v2)")
         :source (format nil "(in-package :cl-user)~%~%#+ecl~%~
                              (defun impl (x) sb-ext::cl-mcp-edit-test-locked)~%~%~
                              #-ecl~%(defun impl (x) 2)~%"))
        "refused")))

(defun %edit-feature-twins (&rest arguments)
  "Run LISP-EDIT-FORM (or, when ARGUMENTS starts with :PATCH, LISP-PATCH-FORM) on
*FEATURE-TWINS-SOURCE* with ARGUMENTS and return the refusal's message or NIL,
and the file's text afterwards."
  (let ((patch-p (eq (first arguments) :patch)))
    (with-temp-file "tests/tmp/edit-form-inactive-branch.lisp" *feature-twins-source*
      (lambda (path)
        (let ((message (handler-case
                           (progn (apply (if patch-p #'lisp-patch-form #'lisp-edit-form)
                                         :file-path path
                                         (if patch-p (rest arguments) arguments))
                                  nil)
                         (error (e) (princ-to-string e)))))
          (values message (fs-read-file path)))))))

(deftest lisp-edit-form-addresses-a-form-under-a-false-feature-expression
  ;; Issue #321: a form the reader skips here could not be named at all.
  (testing "its expressions in front of the name choose it over its active twin"
    (multiple-value-bind (message text)
        (%edit-feature-twins :form-type "defun" :form-name "#+ecl impl" :operation "replace"
                             :content (format nil "(defun impl (x)~%  (list :ecl-v2 x))"))
      (ok (null message) message)
      (ok (search (format nil "#+ecl~%(defun impl (x)~%  (list :ecl-v2 x))") text)
          "the #+ecl form is replaced and keeps its expression")
      (ok (search (format nil "#-ecl~%(defun impl (x)~%  \"SBCL path.\"") text)
          "the active twin is untouched")))
  (testing "a plain name reaches a skipped form when no form read here has it"
    (multiple-value-bind (message text)
        (%edit-feature-twins :form-type "defun" :form-name "other" :operation "replace"
                             :content "(defun other (x) (list :ccl x))")
      (ok (null message) message)
      (ok (search (format nil "#+ccl~%(defun other (x) (list :ccl x))") text))))
  (testing "a plain name still means the form this server reads"
    (multiple-value-bind (message text)
        (%edit-feature-twins :form-type "defun" :form-name "plain" :operation "replace"
                             :content "(defun plain (x) (list :edited x))")
      (ok (null message) message)
      (ok (search "(defun plain (x) (list :edited x))" text))
      (ok (search (format nil "#+ecl~%(defun plain (x) (list :ecl x))") text)
          "and the #+ecl twin is left alone")))
  (testing "a skipped method is named by its expressions and signature"
    (multiple-value-bind (message text)
        (%edit-feature-twins :form-type "defmethod" :form-name "#+ecl area ((s string))"
                             :operation "replace"
                             :content "(defmethod area ((s string)) :ecl-string-v2)")
      (ok (null message) message)
      (ok (search (format nil "#+ecl~%(defmethod area ((s string)) :ecl-string-v2)") text))))
  (testing "delete and patch reach it too"
    (multiple-value-bind (message text)
        (%edit-feature-twins :form-type "defun" :form-name "#+ccl other" :operation "delete")
      (ok (null message) message)
      (ok (null (search "(defun other" text)) "deleted, expression and all")
      (ok (null (search "#+ccl" text))))
    (multiple-value-bind (message text)
        (%edit-feature-twins :patch :form-type "defun" :form-name "#+ecl impl"
                             :old-text "(list :ecl x)" :new-text "(list :ecl-patched x)")
      (ok (null message) message)
      (ok (search (format nil "#+ecl~%(defun impl (x)~%  (list :ecl-patched x))") text))
      (ok (search "(list :sbcl x)" text) "the active twin is untouched")))
  (testing "expressions no form is written under find nothing"
    (let ((message (%edit-feature-twins :form-type "defun" :form-name "#+ccl impl"
                                        :operation "delete")))
      (ok (and message (search "not found" message)) message)))
  (testing "the not-found listing shows skipped forms and how to name them"
    (let ((message (%edit-feature-twins :form-type "defun" :form-name "missing"
                                        :operation "delete")))
      (ok (and message (search "#+ecl (defun impl)" message)) message)
      (ok (and message (search "#+ccl (defun other)" message)))
      (ok (and message (search "form_name \"#+ecl impl\"" message))))))

(defparameter *three-branch-source*
  (format nil "(in-package :cl-user)~%~%#+sbcl~%(defun impl () :sbcl)~%~%~
               #+ccl~%(defun impl () :ccl)~%~%#-(or sbcl ccl)~%(defun impl () :other)~%")
  "Portability code with three branches of one definition: on SBCL two are skipped.")

(deftest lisp-edit-form-inactive-target-is-no-twin-of-the-active-form
  ;; Review of PR #338: the #316 refusal took the other skipped branch for a
  ;; twin of the target and refused, though the active form is untouched.
  (flet ((replace-outcome (form-name content)
           (with-temp-file "tests/tmp/edit-form-three-branches.lisp" *three-branch-source*
             (lambda (path)
               (let ((message (handler-case
                                  (progn (lisp-edit-form :file-path path :form-type "defun"
                                                         :form-name form-name
                                                         :operation "replace" :content content)
                                         nil)
                                (error (e) (princ-to-string e)))))
                 (values message (fs-read-file path)))))))
    (testing "content restating the target's expression is a replace of that form"
      (multiple-value-bind (message text)
          (replace-outcome "#+ccl impl" (format nil "#+ccl~%(defun impl () :ccl-v2)"))
        (ok (null message) message)
        (ok (search (format nil "#+ccl~%(defun impl () :ccl-v2)") text))
        (ok (search "(defun impl () :sbcl)" text) "the active form is untouched")
        (ok (search "(defun impl () :other)" text))))
    (testing "content changing the expression is too"
      (multiple-value-bind (message text)
          (replace-outcome "#+ccl impl" (format nil "#+(or ccl clasp)~%(defun impl () :ccl)"))
        (ok (null message) message)
        (ok (search (format nil "#+(or ccl clasp)~%(defun impl () :ccl)") text)))))
  (testing "the result says the edited form is not read here"
    (with-temp-file "tests/tmp/edit-form-three-branches.lisp" *three-branch-source*
      (lambda (path)
        (ok (equal "#+ccl"
                   (nth-value 11 (lisp-edit-form :file-path path :form-type "defun"
                                                 :form-name "#+ccl impl" :operation "replace"
                                                 :content "(defun impl () :ccl-v3)"))))
        (ok (null (nth-value 11 (lisp-edit-form :file-path path :form-type "defun"
                                                :form-name "impl" :operation "replace"
                                                :content "(defun impl () :sbcl-v2)")))
            "nothing is said for the form the server reads")))))

(deftest lisp-patch-form-checks-the-expressions-of-an-inactive-form
  ;; Review of PR #338: the expressions were cut off before the check, so a
  ;; malformed one was written and the file no longer parsed.
  (dolist (case '(("#+ecl" "#+(bogus ecl)" "malformed")
                  ;; The defun is then taken for the expression.
                  ("#+ecl" "#+" "malformed")))
    (destructuring-bind (old new expected) case
      (multiple-value-bind (message text)
          (%edit-feature-twins :patch :form-type "defun" :form-name "#+ecl impl"
                               :old-text old :new-text new)
        (ok (and message (search expected message)) (format nil "~A: ~A" new message))
        (ok (equal *feature-twins-source* text) "nothing is written")))))

(deftest feature-verdict-names-each-feature-as-the-reader-judged-it
  (let ((verdict 'cl-mcp/src/lisp-edit-form-core::feature-verdict))
    (ok (equal "lack :ecl" (funcall verdict '(:sharpsign-plus . :ecl))))
    (ok (equal "lack :ecl, have :sbcl"
               (funcall verdict '(:sharpsign-plus . (:and :ecl (:not :sbcl))))))
    (ok (search "lack common-lisp-user::sbcl" (funcall verdict '(:sharpsign-plus . cl-user::sbcl)))
        "a feature written in another package is not the keyword :sbcl")))

(deftest lisp-edit-form-replace-feature-expressions-need-a-form-and-not-a-true-reading
  ;; Review of #216: a comment-only replace kept #+sbcl with no form after it,
  ;; so it applied to the next definition in the file or broke the read at
  ;; its end; and content opening with an expression false here (#-sbcl on
  ;; SBCL) was refused as "content is empty" unless a comment came first.
  (let ((source (format nil "#+sbcl~%(defun probe-b () :b)~%~%(defun probe-c () :c)~%")))
    (testing "a comment-only replace keeps no expression"
      (multiple-value-bind (text kept)
          (%replace-in-feature-fixture source "probe-b" (format nil ";; removed~%"))
        (ok (search ";; removed" text))
        (ok (not (search "#+sbcl" text))
            "nothing is left to fall onto probe-c or past the end of the file")
        (ok (null kept))))
    (testing "the same at the end of the file"
      (ok (not (search "#+sbcl" (%replace-in-feature-fixture
                                 (format nil "#+sbcl~%(defun probe-b () :b)~%")
                                 "probe-b" (format nil ";; removed~%"))))))
    (testing "content opening with an expression false here is validated by its form"
      (multiple-value-bind (text kept)
          (%replace-in-feature-fixture source "probe-b"
                                       (format nil "#-sbcl~%(defun probe-b () :other)"))
        (ok (search (format nil "#-sbcl~%(defun probe-b () :other)") text))
        (ok (not (search "#+sbcl" text)))
        (ok (null kept) "the content chose its own condition")))
    (testing "with or without a comment in front of it"
      (ok (search (format nil ";; why~%#-sbcl (defun probe-b () :other)")
                  (%replace-in-feature-fixture
                   source "probe-b" (format nil ";; why~%#-sbcl (defun probe-b () :other)")))))
    (testing "the form after it is repaired as any form is, and the expression kept"
      (ok (search (format nil "#-sbcl~%(defun probe-b ()~%  :other)")
                  (%replace-in-feature-fixture
                   source "probe-b" (format nil "#-sbcl~%(defun probe-b ()~%  :other")))))
    (testing "an expression with no form after it is still refused"
      (ok (handler-case
              (progn (%replace-in-feature-fixture source "probe-b"
                                                  (format nil "#+sbcl ;; nothing~%"))
                     nil)
            (error () t))))))

(deftest lisp-edit-form-replace-checks-the-content-s-own-feature-expressions
  ;; Second review of #216: setting the content's expressions aside to read
  ;; its form left the expressions themselves unchecked, so a malformed one
  ;; was written and the file then failed to read.
  (let ((source (format nil "#+sbcl~%(defun probe-b () :b)~%")))
    (dolist (bad '("#+(not sbcl ccl) (defun probe-b () :new)"
                   "#+(bogus sbcl) (defun probe-b () :new)"
                   "#-(not) (defun probe-b () :new)"
                   "#+sbcl #+(or sbcl (bogus)) (defun probe-b () :new)"
                   "#+\"sbcl\" (defun probe-b () :new)"))
      (testing (format nil "~A is refused and nothing is written" bad)
        (with-temp-file "tests/tmp/edit-form-feature-expression.lisp" source
          (lambda (path)
            (ok (handler-case
                    (progn (lisp-edit-form :file-path path :form-type "defun"
                                           :form-name "probe-b" :operation "replace"
                                           :content bad)
                           nil)
                  (error (e) (search "feature expression" (princ-to-string e)))))
            (ok (equal source (fs-read-file path)))))))
    (dolist (good '("#+(and) (defun probe-b () :new)"
                    "#-(or sbcl (and ccl (not x86-64))) (defun probe-b () :new)"
                    "#+(:or :sbcl :ccl) (defun probe-b () :new)"))
      (testing (format nil "~A is accepted, true here or not" good)
        (ok (search good (%replace-in-feature-fixture source "probe-b" good)))))
    (testing "checking an expression interns none of its feature names"
      (%replace-in-feature-fixture
       source "probe-b" "#+cl-mcp-never-a-feature-here (defun probe-b () :new)")
      (ok (null (find-symbol "CL-MCP-NEVER-A-FEATURE-HERE" "KEYWORD"))))))

(defvar *feature-read-evaluated* nil
  "Set by a #. in a feature expression if reading one ever evaluated it.")

(deftest lisp-edit-form-feature-expressions-are-read-without-evaluation
  ;; Finding the expressions in front of a form, in the file or the content,
  ;; and checking the content's own, both read text; neither may run #.
  (let ((source (format nil "#+sbcl~%(defun probe-b () :b)~%"))
        (content (concatenate
                  'string
                  "#+#.(progn (setf cl-mcp/tests/lisp-edit-form-test::*feature-read-evaluated* t)"
                  " :sbcl) (defun probe-b () :new)")))
    (setf *feature-read-evaluated* nil)
    (testing "a #. in the content's feature expression is read as the parser reads it, not run"
      ;; Accepted since #319: the file's parser reads it too, as holding.
      (ok (search "#+#.(progn" (%replace-in-feature-fixture source "probe-b" content)))
      (ok (null *feature-read-evaluated*)))
    (testing "nor is it run while finding where the content's form starts"
      (cl-mcp/src/lisp-edit-form::%feature-prefix-end content 0)
      (ok (null *feature-read-evaluated*)))))

(deftest lisp-edit-form-accepts-a-package-qualified-form-type
  (testing "form_type asdf:defsystem finds (asdf:defsystem ...), as defsystem does"
    (with-temp-file "tests/tmp/edit-form-qualified-type.asd"
        "(asdf:defsystem \"demo\"\n  :version \"0.1.0\")\n"
      (lambda (path)
        (lisp-patch-form :file-path path
                         :form-type "asdf:defsystem"
                         :form-name "demo"
                         :old-text "\"0.1.0\""
                         :new-text "\"0.1.1\"")
        (ok (search "\"0.1.1\"" (fs-read-file path)) "patched through asdf:defsystem")
        (lisp-edit-form :file-path path
                        :form-type "ASDF::DEFSYSTEM"
                        :form-name "demo"
                        :operation "replace"
                        :content "(asdf:defsystem \"demo\"\n  :version \"0.2.0\")")
        (ok (search "\"0.2.0\"" (fs-read-file path)) "any case, either separator")))))

(deftest locate-form-in-nodes-keeps-a-colon-inside-the-head-name
  (let ((nodes (parse-top-level-forms
                (format nil "(|DEF:THING| sample 1)~%~%(defsystem other)~%"))))
    (testing "a head whose name holds a colon still matches its whole name"
      (ok (locate-form-in-nodes nodes "def:thing" "sample"))
      (ok (locate-form-in-nodes nodes "DEF:THING" "sample")))
    (testing "the escaped spellings name the same head"
      (ok (locate-form-in-nodes nodes "|DEF:THING|" "sample"))
      (ok (locate-form-in-nodes nodes "def\\:thing" "sample")))
    (testing "an escaped colon is not a package marker"
      (ok (null (locate-form-in-nodes nodes "|def:thing|" "other")))
      (ok (null (locate-form-in-nodes nodes "|asdf:defsystem|" "other"))))
    (testing "a real package marker is still dropped"
      (ok (locate-form-in-nodes nodes "asdf:defsystem" "other"))
      (ok (locate-form-in-nodes nodes "asdf::defsystem" "other")))))

(deftest locate-form-in-nodes-refuses-a-form-type-read-two-ways
  (testing "raw name and package-qualified name matching different forms is ambiguous"
    (let ((nodes (parse-top-level-forms
                  (format nil "(|DEF:THING| sample 1)~%~%(thing sample 2)~%"))))
      (multiple-value-bind (node reason) (locate-form-in-nodes nodes "def:thing" "sample")
        (ok (null node) "neither reading is chosen")
        (ok (and reason (search "ambiguous" reason)))
        (ok (and reason (search "|def:thing|" reason))
            "the reason says how to ask for the name with the colon")
        (ok (and reason (search "\"thing\"" reason))
            "and how to ask for the unqualified one")))))

(deftest lisp-edit-form-not-found-names-the-forms-that-are-there
  (testing "an unmatched form_type/form_name lists the file's forms to choose from"
    (with-temp-file "tests/tmp/edit-form-not-found.lisp"
        "(in-package #:cl-user)\n\n(defun alpha () 1)\n\n(defun beta () 2)\n\n(defvar *gamma* 3)\n"
      (lambda (path)
        (let ((message (handler-case
                           (progn (lisp-edit-form :file-path path
                                                  :form-type "defun"
                                                  :form-name "alpah"
                                                  :operation "replace"
                                                  :content "(defun alpha () 9)")
                                  nil)
                         (error (e) (princ-to-string e)))))
          (ok (and message (search "not found" message)))
          (ok (and message (search "defun alpha" message)) "the near miss is listed")
          (ok (and message (search "defun beta" message)))
          (ok (and message (not (search "*gamma*" message)))
              "forms of other types are left out when some of the asked type exist"))
        (let ((message (handler-case
                           (progn (lisp-edit-form :file-path path
                                                  :form-type "defmacro"
                                                  :form-name "alpha"
                                                  :operation "delete")
                                  nil)
                         (error (e) (princ-to-string e)))))
          (ok (and message (search "no defmacro" message)))
          (ok (and message (search "defvar *gamma*" message))
              "with none of that type, every form is listed"))))))

(deftest lisp-edit-form-reaches-a-definition-inside-a-wrapper
  ;; Issue #322: (eval-when (...) (defclass ...)) could not be named at all.
  (with-temp-file "tests/tmp/edit-form-wrapped.lisp"
      (format nil "(in-package :cl-user)~%~%~
                   (eval-when (:compile-toplevel :load-toplevel :execute)~%~
                   ~2@T(defclass wrapped-322 () ())~%~2@T(defun wrapped-helper (x) x))~%~%~
                   (defcfun (\"strlen\" c-strlen-322) :int (s :string))~%")
    (lambda (path)
      (testing "a plain name reaches the definition inside the wrapper"
        (lisp-edit-form :file-path path :form-type "defun" :form-name "wrapped-helper"
                        :operation "replace" :content "(defun wrapped-helper (x) (list x))")
        (ok (search (format nil "~2@T(defclass wrapped-322 () ())~%~
                                 ~2@T(defun wrapped-helper (x) (list x)))")
                    (fs-read-file path))
            "replaced in place, the wrapper and its indentation kept"))
      (testing "an FFI definition is reached by its Lisp name"
        (lisp-edit-form :file-path path :form-type "defcfun" :form-name "c-strlen-322"
                        :operation "replace"
                        :content "(defcfun (\"strlen\" c-strlen-322) :long (s :string))")
        (ok (search "(defcfun (\"strlen\" c-strlen-322) :long (s :string))"
                    (fs-read-file path)))))))

(defparameter *wrapper-children-source*
  (format nil "(in-package :cl-user)~%~%(eval-when (:compile-toplevel :load-toplevel :execute)~%~
               ~2@T;; Point class.~%~2@T(defclass pt () ())~%~2@T(defun pt-helper (x) x))~%")
  "A wrapper whose last definition closes it on the same line, with a comment
above its first definition.")

(deftest lisp-edit-form-inserts-inside-a-conditional-wrapper
  (let ((prefix (format nil "#+(and)~%#-(or) (progn~%  ;; Keep this comment.~%  (defun s2 () 2)")))
    (ok (equal (%default-edit (format nil "~A)~%" prefix)
                              :form-type "defun" :form-name "s2" :operation "insert_after"
                              :content "(defun s3 () 3)")
               (format nil "~A~%  (defun s3 () 3))~%" prefix)))))

(deftest lisp-edit-form-refuses-an-inactive-twin-inside-a-wrapper
  (dolist (source '("#+(and) (progn #-(and) (defun foo () 0) #+(and) (defun foo () 1))"
                    ;; The reader puts the skipped FOO in BAR's prefix chain.
                    "#+(and) (progn #+(and) #-(and) (defun foo () 0)
                                    (defun bar () 3) #+(and) (defun foo () 1))"))
    (with-temp-file "tests/tmp/edit-wrapped-twin.lisp" source
      (lambda (path)
        (let ((failure
                (handler-case
                    (progn
                      (lisp-edit-form :file-path path :form-type "defun" :form-name "foo"
                                      :operation "replace" :content "#-(and) (defun foo () 2)")
                      nil)
                  (error (e) (princ-to-string e)))))
          (ok (and failure (search "Refusing to replace" failure)))
          (ok (not (search "form_name" (or failure ""))))
          (ok (equal source (fs-read-file path))))))))

(deftest lisp-edit-form-protects-a-skipped-sibling-inside-a-wrapper
  (let ((source "#+(and) (progn #+(and) #+(and) #-(and) (defun off () 0) (defun live () 1))"))
    (with-temp-file "tests/tmp/edit-skipped-sibling.lisp" source
      (lambda (path)
        (dolist (operation '("replace" "delete"))
          (let ((failure
                  (handler-case
                      (progn
                        (lisp-edit-form :file-path path :form-type "defun" :form-name "live"
                                        :operation operation
                                        :content (unless (equal operation "delete")
                                                   "(defun live () 2)"))
                        nil)
                    (error (e) (princ-to-string e)))))
            (ok (and failure (search "skipped" failure)))
            (ok (equal source (fs-read-file path))))))))
  (testing "comments and active feature prefixes are still safe to replace"
    (let ((prefix "#+(and) (progn #+(and) #| note |# #-(or) "))
      (ok (equal (concatenate 'string prefix "(defun live () 2))")
                 (%default-edit (concatenate 'string prefix "(defun live () 1))")
                                :form-type "defun" :form-name "live" :operation "replace"
                                :content "(defun live () 2)"))))))

(deftest lisp-edit-form-inserts-and-deletes-inside-a-wrapper
  ;; Review of PR #341.
  (testing "insert_after the last definition stays inside the wrapper, indented"
    (ok (equal (%default-edit *wrapper-children-source* :form-type "defun"
                              :form-name "pt-helper" :operation "insert_after"
                              :content "(defun pt-added (z) z)")
               (format nil "(in-package :cl-user)~%~%~
                            (eval-when (:compile-toplevel :load-toplevel :execute)~%~
                            ~2@T;; Point class.~%~2@T(defclass pt () ())~%~
                            ~2@T(defun pt-helper (x) x)~%~2@T(defun pt-added (z) z))~%"))))
  (testing "delete of the last definition closes the wrapper after the one before"
    (ok (equal (%default-edit *wrapper-children-source* :form-type "defun"
                              :form-name "pt-helper" :operation "delete")
               (format nil "(in-package :cl-user)~%~%~
                            (eval-when (:compile-toplevel :load-toplevel :execute)~%~
                            ~2@T;; Point class.~%~2@T(defclass pt () ()))~%"))))
  (testing "insert_before the first definition goes above its comment"
    (ok (search (format nil "(eval-when (:compile-toplevel :load-toplevel :execute)~%~
                             ~2@T(defclass first-one () ())~%~2@T;; Point class.~%~
                             ~2@T(defclass pt () ())")
                (%default-edit *wrapper-children-source* :form-type "defclass"
                               :form-name "pt" :operation "insert_before"
                               :content "(defclass first-one () ())"))))
  (testing "a not-found listing shows the definitions inside the wrapper"
    (let ((message (handler-case
                       (progn (%default-edit *wrapper-children-source* :form-type "defclass"
                                             :form-name "nope" :operation "delete")
                              nil)
                     (error (e) (princ-to-string e)))))
      (ok (and message (search "(defclass pt)" message)) (or message "no error")))))

(deftest lisp-edit-form-keeps-line-comments-off-a-wrapper-s-forms
  ;; A ; comment on the line where a wrapper's last definition ends swallowed
  ;; whatever was spliced after it on that line: an inserted form, or the
  ;; wrapper's own ).  The tool reported success.
  (flet ((wrapper (text)
           ;; The wrapper as read: TEXT after its (in-package ...), in this
           ;; package so that it compares with the forms quoted below.
           (with-input-from-string (in text)
             (let ((*package* (symbol-package 'wrapper)))
               (read in)
               (read in)))))
    (testing "insert_after a definition with a comment on its line goes below the comment"
      (let ((updated (%default-edit (format nil "(in-package :cl-user)~%~%~
                                                 (eval-when (:execute) (defun a () 1) ; note~%~
                                                 ~2@T)~%")
                                    :form-type "defun" :form-name "a"
                                    :operation "insert_after" :content "(defun b () 2)")))
        (ok (equal updated (format nil "(in-package :cl-user)~%~%~
                                        (eval-when (:execute) (defun a () 1) ; note~%~
                                        ~22@T(defun b () 2)~%~2@T)~%"))
            updated)
        (ok (equal (wrapper updated) '(eval-when (:execute) (defun a () 1) (defun b () 2))))))
    (testing "insert_after content ending in a comment keeps the wrapper's ) out of it"
      (let ((updated (%default-edit (format nil "(in-package :cl-user)~%~%~
                                                 (progn (defun c () 1))~%")
                                    :form-type "defun" :form-name "c"
                                    :operation "insert_after"
                                    :content "(defun d () 2) ; why")))
        (ok (equal updated (format nil "(in-package :cl-user)~%~%~
                                        (progn (defun c () 1) (defun d () 2) ; why~%)~%"))
            updated)
        (ok (equal (wrapper updated) '(progn (defun c () 1) (defun d () 2))))))
    (testing "delete of the last definition keeps the wrapper's ) out of the comment before"
      (let ((updated (%default-edit (format nil "(in-package :cl-user)~%~%~
                                                 (progn (defun x () 1) ; keep~%~
                                                 ~2@T(defun y () 2))~%")
                                    :form-type "defun" :form-name "y" :operation "delete")))
        (ok (equal updated (format nil "(in-package :cl-user)~%~%~
                                        (progn (defun x () 1) ; keep~%)~%"))
            updated)
        (ok (equal (wrapper updated) '(progn (defun x () 1))))))
    (testing "replace with content ending in a comment keeps the wrapper's ) out of it"
      (let ((updated (%default-edit (format nil "(in-package :cl-user)~%~%~
                                                 (progn (defun e () 1))~%")
                                    :form-type "defun" :form-name "e"
                                    :operation "replace"
                                    :content "(defun e () 2) ; changed")))
        (ok (equal (wrapper updated) '(progn (defun e () 2))) updated)))
    (testing "content ending in a comment adds no line break where the ) has one"
      (ok (equal (%default-edit (format nil "(progn~%~2@T(defun c () 1)~%~2@T)~%")
                                :form-type "defun" :form-name "c"
                                :operation "insert_after" :content "(defun d () 2) ; why")
                 (format nil "(progn~%~2@T(defun c () 1)~%~2@T(defun d () 2) ; why~%~2@T)~%"))))
    (testing "a block of forms ending in a comment keeps the ) out of it"
      (let ((updated (%default-edit (format nil "(in-package :cl-user)~%~%~
                                                 (progn (defun c () 1))~%")
                                    :form-type "defun" :form-name "c"
                                    :operation "insert_after"
                                    :content (format nil "(defun d () 2)~%(defun f () 3) ; why"))))
        (ok (equal (wrapper updated) '(progn (defun c () 1) (defun d () 2) (defun f () 3)))
            updated)))
    (testing "a ; that starts no comment adds no line break"
      (ok (equal (%default-edit (format nil "(progn (defparameter *sep* \";\")~%~
                                             ~2@T(defun y () 2))~%")
                                :form-type "defun" :form-name "y" :operation "delete")
                 (format nil "(progn (defparameter *sep* \";\"))~%")))
      (ok (equal (%default-edit (format nil "(progn (defun c () 1))~%")
                                :form-type "defun" :form-name "c"
                                :operation "insert_after"
                                :content "(defun d () (format nil \"a; b #\\\\;\"))")
                 (format nil "(progn (defun c () 1) ~
                              (defun d () (format nil \"a; b #\\\\;\")))~%")))
      (ok (equal (%default-edit (format nil "(progn (defun c () 1))~%")
                                :form-type "defun" :form-name "c"
                                :operation "insert_after" :content "(defun d (c) (char= c #\\;))")
                 (format nil "(progn (defun c () 1) (defun d (c) (char= c #\\;)))~%"))
          "a #\\; character in the content")
      (ok (equal (%default-edit (format nil "(progn (defun d (c) (char= c #\\;))~%~
                                             ~2@T(defun y () 2))~%")
                                :form-type "defun" :form-name "y" :operation "delete")
                 (format nil "(progn (defun d (c) (char= c #\\;)))~%"))
          "a #\\; character ending the definition before"))
    (testing "delete of the last definition under a comment of its own"
      (let ((updated (%default-edit (format nil "(in-package :cl-user)~%~%(progn~%~
                                                 ~2@T(defun x () 1)~%~2@T;; about y~%~
                                                 ~2@T(defun y () 2))~%")
                                    :form-type "defun" :form-name "y" :operation "delete")))
        (ok (equal (wrapper updated) '(progn (defun x () 1))) updated)))
    (testing "deleting what insert_after added gives the file back"
      (let* ((source (format nil "(eval-when (:execute) (defun a () 1) ; note~%~2@T)~%"))
             (inserted (%default-edit source :form-type "defun" :form-name "a"
                                             :operation "insert_after"
                                             :content "(defun b () 2)")))
        (ok (equal (%default-edit inserted :form-type "defun" :form-name "b"
                                           :operation "delete")
                   source)
            inserted)))
    (testing "the new line takes the target's indentation, tabs kept"
      (ok (equal (%default-edit (format nil "(progn~C(defun a () 1) ; n~%~C)~%" #\Tab #\Tab)
                                :form-type "defun" :form-name "a"
                                :operation "insert_after" :content "(defun b () 2)")
                 (format nil "(progn~C(defun a () 1) ; n~%~6@T~C(defun b () 2)~%~C)~%"
                         #\Tab #\Tab #\Tab))))
    (testing "a block that needed repair and ends in a comment keeps the ) out of it"
      (let ((updated (%default-edit (format nil "(in-package :cl-user)~%~%~
                                                 (progn (defun c () 1))~%")
                                    :form-type "defun" :form-name "c"
                                    :operation "insert_after"
                                    :content (format nil "(defun d () 2~%(defun f () 3) ; why"))))
        (ok (equal (wrapper updated) '(progn (defun c () 1) (defun d () 2) (defun f () 3)))
            updated)))
    (testing "comment-only content keeps the ) out of it"
      (ok (equal (%default-edit (format nil "(progn (defun c () 1))~%")
                                :form-type "defun" :form-name "c"
                                :operation "insert_after" :content ";; note")
                 (format nil "(progn (defun c () 1) ;; note~%)~%"))))
    (testing "a comment after a form the reader skips still moves the ) below it"
      (let ((updated (%default-edit (format nil "(in-package :cl-user)~%~%~
                                                 (progn (defun x () 1) ~
                                                 #+(or) (defun z () 0) ; gone~%~
                                                 ~2@T(defun y () 2))~%")
                                    :form-type "defun" :form-name "y" :operation "delete")))
        (ok (search (format nil "; gone~%)") updated) updated)
        (ok (equal (wrapper updated) '(progn (defun x () 1))) updated)))
    (testing "delete of the only definition under a comment on the wrapper's head"
      (ok (equal (%default-edit (format nil "(progn ; setup~%~2@T(defun a () 1))~%")
                                :form-type "defun" :form-name "a" :operation "delete")
                 (format nil "(progn ; setup~%)~%"))))
    (testing "in a CRLF file an insert_after breaks the lines with CRLF"
      (ok (equal (%default-edit (format nil "(progn (defun a () 1) ; n~C~C)~C~C"
                                        #\Return #\Newline #\Return #\Newline)
                                :form-type "defun" :form-name "a"
                                :operation "insert_after" :content "(defun b () 2) ; m")
                 (format nil "(progn (defun a () 1) ; n~C~C~7@T(defun b () 2) ; m~C~C)~C~C"
                         #\Return #\Newline #\Return #\Newline #\Return #\Newline))))
    (testing "in a CRLF file the added line breaks are CRLF"
      (let ((updated (%default-edit (format nil "(in-package :cl-user)~C~C~C~C~
                                                 (progn (defun x () 1) ; keep~C~C~
                                                 ~2@T(defun y () 2))~C~C"
                                            #\Return #\Newline #\Return #\Newline
                                            #\Return #\Newline #\Return #\Newline)
                                    :form-type "defun" :form-name "y" :operation "delete")))
        (ok (equal updated (format nil "(in-package :cl-user)~C~C~C~C~
                                        (progn (defun x () 1) ; keep~C~C)~C~C"
                                   #\Return #\Newline #\Return #\Newline
                                   #\Return #\Newline #\Return #\Newline))
            updated)))))

(deftest lisp-edit-form-replace-defun
  (testing "replace updates function body"
    (with-temp-file "tests/tmp/edit-form-replace.lisp"
        "(defun target (x)\n  (+ x 1))\n\n(defun untouched () :ok)\n"
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "target"
                        :operation "replace"
                        :content "(defun target (x)\n  (* x 2))")
        (let ((updated (fs-read-file path)))
          (ok (search "(* x 2)" updated))
          (ok (null (search "(+ x 1)" updated))))))))

(deftest lisp-edit-form-replace-with-comment-only
  (testing "replace accepts comment-only content as a deletion marker"
    (with-temp-file "tests/tmp/edit-form-replace-comment.lisp"
        "(defun keep (x) x)

(defun to-delete () :gone)

(defun also-keep () :ok)
"
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "to-delete"
                        :operation "replace"
                        :content ";; to-delete was removed by dogfooding cleanup")
        (let ((updated (fs-read-file path)))
          (ok (search ";; to-delete was removed" updated))
          (ok (null (search "(defun to-delete" updated)))
          (ok (search "(defun keep" updated))
          (ok (search "(defun also-keep" updated)))))))

(deftest lisp-edit-form-insert-after-comment-only
  (testing "insert_after accepts a bare comment as content"
    (with-temp-file "tests/tmp/edit-form-insert-comment.lisp"
        "(defun keep (x) x)
"
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "keep"
                        :operation "insert_after"
                        :content ";; TODO: add more helpers below")
        (let ((updated (fs-read-file path)))
          (ok (search ";; TODO: add more helpers below" updated))
          (ok (search "(defun keep" updated)))))))

(deftest lisp-edit-form-rejects-truly-empty-content
  (testing "whitespace-only content is still rejected"
    (with-temp-file "tests/tmp/edit-form-empty.lisp"
        "(defun target () :ok)
"
      (lambda (path)
        (let ((raised nil))
          (handler-case
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "target"
                              :operation "replace"
                              :content (format nil "   ~%  "))
            (error () (setf raised t)))
          (ok raised))))))

(deftest lisp-edit-form-dry-run-preview
  (testing "dry-run returns preview without writing the file"
    (with-temp-file "tests/tmp/edit-form-dry-run.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let ((before (fs-read-file path))
              (result (lisp-edit-form :file-path path
                                      :form-type "defun"
                                      :form-name "target"
                                      :operation "replace"
                                      :content "(defun target () :new)"
                                      :dry-run t)))
          (let ((after (fs-read-file path)))
            (ok (hash-table-p result))
            (ok (gethash "would_change" result))
            (ok (string= before after))
            (ok (string= "(defun target () :old)" (gethash "original" result)))
            (ok (search ":new" (gethash "preview" result)))))))))

(deftest lisp-edit-form-insert-before
  (testing "insert_before inserts helper before target defun"
    (with-temp-file "tests/tmp/edit-form-insert-before.lisp"
        "(defun target (x)\n  (+ x 1))\n"
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "target"
                        :operation "insert_before"
                        :content "(defun helper (y)\n  (- y 1))")
        (let* ((text (fs-read-file path))
               (helper-pos (search "defun helper" text))
               (target-pos (search "defun target" text)))
          (ok helper-pos)
          (ok target-pos)
          (ok (< helper-pos target-pos)))))))

(deftest lisp-edit-form-insert-before-normalizes-blank-lines
  (testing "insert_before normalizes blank lines around inserted form"
    (with-temp-file "tests/tmp/edit-form-insert-before-normalize-blank-lines.lisp"
        (format nil "(defun alpha () :a)~%(defun target () :t)~%")
      (lambda (path)
        (lisp-edit-form :file-path path :normalize-blank-lines t
                        :form-type "defun"
                        :form-name "target"
                        :operation "insert_before"
                        :content "(defun beta () :b)")
        (let ((text (fs-read-file path)))
          (ok (search (format nil "(defun alpha () :a)~%~%(defun beta () :b)") text))
          (ok (search (format nil "(defun beta () :b)~%~%(defun target () :t)") text))
          (ok (null (search
                     (format nil "(defun alpha () :a)~%(defun beta () :b)")
                     text)))
          (ok (null (search
                     (format nil "(defun beta () :b)~%(defun target () :t)")
                     text))))))))

(deftest lisp-edit-form-insert-after-defmethod
  (testing "insert_after matches defmethod with specializers"
    (with-temp-file "tests/tmp/edit-form-insert-after.lisp"
        "(defmethod describe ((obj widget))\n  (list :widget obj))\n"
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defmethod"
                        :form-name "describe ((obj widget))"
                        :operation "insert_after"
                        :content (concatenate 'string
                                   "(defmethod describe :after ((obj widget))"
                                   (format nil "~%  (format t \"done\")")))
        (let* ((text (fs-read-file path))
               (primary (search "defmethod describe ((obj widget))" text))
               (after (search "defmethod describe :after ((obj widget))" text)))
          (ok primary)
          (ok after)
          (ok (< primary after)))))))

(deftest lisp-edit-form-insert-after-preserves-newlines
  (testing "insert_after keeps following whitespace so new form starts on its own line"
    (with-temp-file "tests/tmp/edit-form-insert-after-newlines.lisp"
        (format nil "(defun summarize-tasks ()~%  :ok)~%~%(defun next () :next)~%")
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "summarize-tasks"
                        :operation "insert_after"
                        :content "(defun open-tasks (tasks)
  \"Return tasks whose status is :open.\"
  (remove-if-not (lambda (task) (eql :open (task-status task))) tasks))")
        (let* ((text (fs-read-file path))
               (open-pos (search "defun open-tasks" text))
               (next-pos (search "defun next" text)))
          (ok (search (format nil ")~%~%(defun open-tasks") text))
          (ok (null (search (format nil ")~%(defun open-tasks") text)))
          (ok open-pos)
          (ok next-pos)
          (ok (< open-pos next-pos)))))))

(deftest lisp-edit-form-insert-after-adds-blank-line
  (testing "insert_after ensures a blank line when inserting after the final form"
    (with-temp-file "tests/tmp/edit-form-insert-after-blank-line.lisp"
        "(defun alpha () :a)\n"
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "alpha"
                        :operation "insert_after"
                        :content "(defun beta () :b)")
        (let* ((text (fs-read-file path))
               (alpha-pos (search "(defun alpha () :a)" text))
               (beta-pos (search "(defun beta () :b)" text))
               (after-alpha (and alpha-pos (+ alpha-pos (length "(defun alpha () :a)"))))
               (between (and after-alpha beta-pos (subseq text after-alpha beta-pos))))
          (ok alpha-pos)
          (ok beta-pos)
          (ok between)
          (ok (search (format nil "~C~C" #\Newline #\Newline) between))
          (ok (null (search (make-string 3 :initial-element #\Newline) between))))))))

(deftest lisp-edit-form-insert-after-keeps-existing-blank-line
  (testing "insert_after does not add extra blank lines when whitespace already exists"
    (with-temp-file "tests/tmp/edit-form-insert-after-preserve-blank.lisp"
        "(defun alpha () :a)\n\n(defun gamma () :g)\n"
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "alpha"
                        :operation "insert_after"
                        :content "(defun beta () :b)")
        (let* ((text (fs-read-file path))
               (alpha-pos (search "(defun alpha () :a)" text))
               (beta-pos (search "(defun beta () :b)" text))
               (after-alpha (and alpha-pos (+ alpha-pos (length "(defun alpha () :a)"))))
               (between (and after-alpha beta-pos (subseq text after-alpha beta-pos))))
          (ok alpha-pos)
          (ok beta-pos)
          (ok between)
          (ok (search (format nil "~C~C" #\Newline #\Newline) between))
          (ok (null (search (make-string 3 :initial-element #\Newline) between)))
          (ok (search "(defun gamma () :g)" text)))))))

(deftest lisp-edit-form-replace-normalizes-blank-lines-around-target
  (testing "replace normalizes blank lines before and after the edited form"
    (with-temp-file "tests/tmp/edit-form-replace-normalize-blank-lines.lisp"
        (format nil
                "(defun alpha () :a)~%~%~%(defun target () :old)~%(defun omega () :z)~%")
      (lambda (path)
        (lisp-edit-form :file-path path :normalize-blank-lines t
                        :form-type "defun"
                        :form-name "target"
                        :operation "replace"
                        :content "(defun target () :new)")
        (let ((text (fs-read-file path)))
          (ok (search (format nil "(defun alpha () :a)~%~%(defun target () :new)") text))
          (ok (null (search
                     (format nil "(defun alpha () :a)~%~%~%(defun target () :new)")
                     text)))
          (ok (search (format nil "(defun target () :new)~%~%(defun omega () :z)") text))
          (ok (null (search
                     (format nil "(defun target () :new)~%(defun omega () :z)")
                     text))))))))

(deftest lisp-edit-form-replace-preserves-spacing-when-normalization-disabled
  (testing "replace keeps existing spacing when normalize_blank_lines is nil"
    (with-temp-file "tests/tmp/edit-form-replace-preserve-spacing.lisp"
        (format nil
                "(defun alpha () :a)~%(defun target () :old)~%~%~%(defun omega () :z)~%")
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "target"
                        :operation "replace"
                        :content "(defun target () :new)"
                        :normalize-blank-lines nil)
        (let ((text (fs-read-file path)))
          (ok (search (format nil "(defun alpha () :a)~%(defun target () :new)") text))
          (ok (search
               (format nil "(defun target () :new)~%~%~%(defun omega () :z)")
               text))
          (ok (null (search
                     (format nil "(defun alpha () :a)~%~%(defun target () :new)")
                     text))))))))

(deftest lisp-edit-form-insert-after-normalizes-following-boundary
  (testing "insert_after ensures one blank line before both adjacent forms"
    (with-temp-file "tests/tmp/edit-form-insert-after-following-boundary.lisp"
        (format nil "(defun alpha () :a)~%(defun omega () :z)~%")
      (lambda (path)
        (lisp-edit-form :file-path path :normalize-blank-lines t
                        :form-type "defun"
                        :form-name "alpha"
                        :operation "insert_after"
                        :content "(defun beta () :b)")
        (let ((text (fs-read-file path)))
          (ok (search (format nil "(defun alpha () :a)~%~%(defun beta () :b)") text))
          (ok (search (format nil "(defun beta () :b)~%~%(defun omega () :z)") text))
          (ok (null (search
                     (format nil "(defun beta () :b)~%(defun omega () :z)")
                     text))))))))

(defparameter *compact-forms-source*
  (format nil "~%(in-package :cl-user)~%(defcfun a :int)~%(defcfun b :int)~%~
               #-sbcl~%(defun impl () :other)~%#+sbcl~%(defun impl () :sbcl)~%~%~%~
               (defun last-one () 1)~%")
  "Forms written the way real libraries write them: a leading blank line, a run of
one-line definitions, a #-/#+ pair with no blank line between, and two blank
lines before the last form.")

(defun %default-edit (source &rest arguments)
  "Run LISP-EDIT-FORM with ARGUMENTS on SOURCE with its default blank-line
handling and return the file's text afterwards."
  (with-temp-file "tests/tmp/edit-form-default-spacing.lisp" source
    (lambda (path)
      (apply #'lisp-edit-form :file-path path arguments)
      (fs-read-file path))))

(deftest lisp-edit-form-by-default-changes-only-the-form
  ;; Issue #326: the default normalization moved blank lines outside the edited
  ;; form in 70 of 221 real replaces, so a replace and its undo did not restore
  ;; the file.
  (testing "a replace changes the form's text and nothing else"
    (ok (equal (%default-edit *compact-forms-source* :form-type "defcfun" :form-name "a"
                              :operation "replace" :content "(defcfun a :long)")
               (format nil "~%(in-package :cl-user)~%(defcfun a :long)~%(defcfun b :int)~%~
                            #-sbcl~%(defun impl () :other)~%#+sbcl~%(defun impl () :sbcl)~%~%~%~
                            (defun last-one () 1)~%"))))
  (testing "a replace by the form's own text restores the file byte for byte"
    (dolist (case '(("defcfun" "b" "(defcfun b :int)")
                    ("defun" "impl" "(defun impl () :sbcl)")
                    ("defun" "last-one" "(defun last-one () 1)")))
      (destructuring-bind (type name original) case
        (let ((once (%default-edit *compact-forms-source* :form-type type :form-name name
                                   :operation "replace" :content "(defun changed ())")))
          (with-temp-file "tests/tmp/edit-form-default-spacing-undo.lisp" once
            (lambda (path)
              (lisp-edit-form :file-path path :form-type "defun" :form-name "changed"
                              :operation "replace" :content original)
              (ok (equal *compact-forms-source* (fs-read-file path))
                  (format nil "~A restored" name))))))))
  (testing "an insert takes the gap the file already has beside the target"
    (ok (search (format nil "(defcfun a :int)~%(defcfun new :int)~%(defcfun b :int)")
                (%default-edit *compact-forms-source* :form-type "defcfun" :form-name "a"
                               :operation "insert_after" :content "(defcfun new :int)"))
        "insert_after in a compact run stays compact")
    (ok (search (format nil "(defcfun a :int)~%(defcfun new :int)~%(defcfun b :int)")
                (%default-edit *compact-forms-source* :form-type "defcfun" :form-name "b"
                               :operation "insert_before" :content "(defcfun new :int)"))
        "insert_before likewise")
    (ok (search (format nil "(defun last-one () 1)~%~%~%(defun after-last () 2)~%")
                (%default-edit *compact-forms-source* :form-type "defun" :form-name "last-one"
                               :operation "insert_after" :content "(defun after-last () 2)"))
        "after the last form, the gap before it is mirrored"))
  (testing "a delete removes the form and the gap after it"
    (ok (equal (%default-edit *compact-forms-source* :form-type "defcfun" :form-name "a"
                              :operation "delete")
               (format nil "~%(in-package :cl-user)~%(defcfun b :int)~%~
                            #-sbcl~%(defun impl () :other)~%#+sbcl~%(defun impl () :sbcl)~%~%~%~
                            (defun last-one () 1)~%")))
    (ok (equal (%default-edit *compact-forms-source* :form-type "defun" :form-name "last-one"
                              :operation "delete")
               (format nil "~%(in-package :cl-user)~%(defcfun a :int)~%(defcfun b :int)~%~
                            #-sbcl~%(defun impl () :other)~%#+sbcl~%(defun impl () :sbcl)~%"))
        "the last form takes the gap before it, and the file keeps one final newline")))

(deftest lisp-edit-form-by-default-keeps-comments-line-ends-and-one-line-forms
  ;; Review of PR #339.
  (testing "a comment on the rest of the target's line goes with it"
    (let ((source (format nil "(defun a () 1) ; about a~%(defun b () 2)~%")))
      (ok (equal (%default-edit source :form-type "defun" :form-name "a"
                                :operation "insert_after" :content "(defun n () 0)")
                 (format nil "(defun a () 1) ; about a~%(defun n () 0)~%(defun b () 2)~%")))
      (ok (equal (%default-edit source :form-type "defun" :form-name "a" :operation "delete")
                 (format nil "(defun b () 2)~%")))))
  (testing "after the last form, the gap before its comment block is the file's spacing"
    (ok (equal (%default-edit (format nil "(defun a () 1)~%~%;; about b~%(defun b () 2)~%")
                              :form-type "defun" :form-name "b"
                              :operation "insert_after" :content "(defun n () 0)")
               (format nil "(defun a () 1)~%~%;; about b~%(defun b () 2)~%~%(defun n () 0)~%"))))
  (testing "a CRLF file gets CRLF line breaks"
    (let ((crlf (coerce '(#\Return #\Newline) 'string)))
      (flet ((lines (&rest parts) (format nil "~{~A~}" parts)))
        (ok (equal (%default-edit (lines "(defun a () 1)" crlf crlf "(defun b () 2)" crlf)
                                  :form-type "defun" :form-name "b"
                                  :operation "insert_after" :content "(defun n () 0)")
                   (lines "(defun a () 1)" crlf crlf "(defun b () 2)" crlf crlf
                          "(defun n () 0)" crlf)))
        (ok (equal (%default-edit (lines "(defun a () 1)" crlf crlf "(defun b () 2)" crlf)
                                  :form-type "defun" :form-name "b" :operation "delete")
                   (lines "(defun a () 1)" crlf))))))
  (testing "forms on one line: insert_before is set apart as insert_after is"
    (ok (equal (%default-edit (format nil "(defun a () 1) (defun b () 2)~%")
                              :form-type "defun" :form-name "b"
                              :operation "insert_before" :content "(defun n () 0)")
               (format nil "(defun a () 1)~%~%(defun n () 0)~%~%(defun b () 2)~%")))))

(deftest lisp-edit-form-replace-keeps-a-trailing-comment-from-swallowing-the-line
  ;; Codex on PR #339: content ending in a ; comment, trimmed, commented out a
  ;; form that followed the target on its line.
  (let ((after (%default-edit (format nil "(defun a () 1) (defun b () 2)~%")
                              :form-type "defun" :form-name "a" :operation "replace"
                              :content (format nil "(defun a () 3) ; explanation~%"))))
    (ok (search (format nil "(defun a () 3) ; explanation~%") after) after)
    (ok (search "(defun b () 2)" after))
    (ok (= 2 (count :expr (cl-mcp/src/cst:parse-top-level-forms after)
                    :key #'cl-mcp/src/cst:cst-node-kind))
        "both forms still read")))

(deftest lisp-edit-form-keeps-a-trailing-comment-on-replacement
  (let ((source (format nil "(in-package #:cl-user)~%~%~
                             (defun coord-a () 1)~C; returns one  ~%~
                             (defun coord-b () 2)~%" #\Tab))
        (single "(defun coord-a () 11)")
        (multi (format nil "(defun coord-a ()~%  11)"))
        (literal "(defun coord-a () \";\")"))
    (dolist (normalize '(nil t))
      (loop for (content expected-replacement) in
            (list (list single single)
                  (list multi multi)
                  (list literal literal)
                  (list (concatenate 'string single " ; new note")
                        (format nil "~A ; new note~%" single)))
            do (testing (format nil "~S with normalization ~S" content normalize)
                 (with-temp-file "tests/tmp/edit-form-trailing-replace.lisp" source
                   (lambda (path)
                     (let* ((args (list :file-path path :form-type "defun" :form-name "coord-a"
                                        :operation "replace" :content content
                                        :normalize-blank-lines normalize))
                            (preview (apply #'lisp-edit-form :dry-run t args))
                            (expected (format nil "(in-package #:cl-user)~%~%~
                                                   ~A~C; returns one  ~%~:[~;~%~]~
                                                   (defun coord-b () 2)~%"
                                              expected-replacement #\Tab normalize)))
                       (ok (gethash "would_change" preview))
                       (ok (string= (gethash "preview" preview) expected))
                       (ok (string= (fs-read-file path) source))
                       (apply #'lisp-edit-form args)
                       (ok (string= (fs-read-file path) expected))))))))))

(deftest lisp-edit-form-keeps-a-line-break-after-reader-discarded-forms
  (loop for (content ends-in-comment) in
        '(("(defun a () 3) #+(or) (defun absent () 3) ; new note" t)
          ("(defun a () 3) #+(or) (list \";\" #\\; '|x;y|) #| ; block |#" nil)
          ("(defun a () 3) #+(or) #\\;" nil))
        do (dolist (normalize '(nil t))
             (dolist (old-comment '("" " ; original note"))
               (testing (format nil "~S, normalize ~S, old comment ~S"
                                content normalize old-comment)
                 (let* ((has-old-comment (plusp (length old-comment)))
                        (source (if has-old-comment
                                    (format nil "(defun a () 1)~A~%(defun b () 2)~%" old-comment)
                                    (format nil "(defun a () 1) (defun b () 2)~%")))
                        (expected (format nil "~A~A~A~A(defun b () 2)~%"
                                          content
                                          (if (and ends-in-comment has-old-comment)
                                              (string #\Newline) "")
                                          old-comment
                                          (cond (normalize (format nil "~%~%"))
                                                (has-old-comment (string #\Newline))
                                                (ends-in-comment (format nil "~% "))
                                                (t " "))))
                        (actual (%default-edit source :form-type "defun" :form-name "a"
                                               :operation "replace" :content content
                                               :normalize-blank-lines normalize)))
                   (ok (string= actual expected))
                   (ok (= 2 (count :expr (parse-top-level-forms actual)
                                   :key #'cl-mcp/src/cst:cst-node-kind)))))))))

(deftest lisp-edit-form-keeps-a-readtable-escape-outside-the-target
  (let ((name :cl-mcp-test-edit-tab-escape)
        (table (copy-readtable nil))
        (suffix (format nil "~C;name (defun b () 2)~%" #\Tab)))
    (set-syntax-from-char #\Tab #\\ table)
    (named-readtables:register-readtable name table)
    (unwind-protect
         (dolist (normalize '(nil t))
           (loop for (operation content) in
                 '(("replace" "(defun a () 3)")
                   ("insert_before" "(defun added () 0)")
                   ("insert_after" "(defun added () 0)")
                   ("delete" nil))
                 do (testing (format nil "~A with normalization ~S" operation normalize)
                      (let* ((source (concatenate 'string "(defun a () 1)" suffix))
                             (edited (%default-edit source :form-type "defun" :form-name "a"
                                                    :operation operation :content content
                                                    :normalize-blank-lines normalize
                                                    :readtable name))
                             (suffix-start (- (length edited) (length suffix))))
                        (ok (and (>= suffix-start 0)
                                 (string= suffix edited :start2 suffix-start)))
                        (let ((*readtable* table)
                              (*package* (symbol-package 'b)))
                          (with-input-from-string (stream edited)
                            (loop for form = (read stream nil :eof)
                                  until (eq form :eof)
                                  collect form into forms
                                  finally (ok (equal '(defun b () 2)
                                                     (car (last forms)))))))))))
      (named-readtables:unregister-readtable name))))

(deftest lisp-edit-form-checks-replacement-comments-with-the-active-readtable
  (let* ((name :cl-mcp-test-edit-replacement-comment)
         (standard (copy-readtable nil))
         (source (format nil "(defparameter a 1) (defparameter b 2)~%"))
         (left-paren (get-macro-character #\( standard)))
    (loop for (content configure) in
          (list (list "(defparameter a 3) #|; note |#"
                      (lambda (table)
                        (set-dispatch-macro-character
                         #\# #\| (lambda (stream sub-char count)
                                   (declare (ignore stream sub-char count))
                                   (values))
                         table)))
                (list "(defparameter a 3) #+(or) :ignored ; note"
                      (lambda (table)
                        (set-macro-character
                         #\( (lambda (stream char)
                               (or (funcall left-paren stream char) #()))
                         nil table)))
                (list "(defparameter a 3) #+(or) :ignored ; note"
                      (lambda (table)
                        (set-macro-character
                         #\( (lambda (stream char)
                               (let ((form (funcall left-paren stream char)))
                                 (if form form (values))))
                         nil table))))
          do (let ((table (copy-readtable standard)))
               (funcall configure table)
               (named-readtables:register-readtable name table)
               (unwind-protect
                    (dolist (normalize '(nil t))
                      (testing (format nil "~A with normalization ~S" content normalize)
                        (let ((edited (%default-edit source :form-type "defparameter"
                                                     :form-name "a" :operation "replace"
                                                     :content content :readtable name
                                                     :normalize-blank-lines normalize))
                              (*readtable* table)
                              (*package* (symbol-package 'b)))
                          (with-input-from-string (stream edited)
                            (let ((first (read stream nil :eof))
                                  (second (read stream nil :eof)))
                              (ok (equal '(defparameter a 3) first))
                              (ok (equal '(defparameter b 2) second)))))))
                 (named-readtables:unregister-readtable name))))))

(deftest lisp-edit-form-protects-source-with-a-wrapped-semicolon-reader
  (let* ((name :cl-mcp-test-edit-comment-wrapper)
         (table (copy-readtable nil))
         (original (get-macro-character #\; table))
         (adjacent (format nil "(defun a () 1) (defun b () 2)~%"))
         (commented (format nil "(defun a () 1) ; old note~%(defun b () 2)~%")))
    (set-macro-character #\; (lambda (stream char) (funcall original stream char)) nil table)
    (named-readtables:register-readtable name table)
    (unwind-protect
         (dolist (normalize '(nil t))
           (testing (format nil "wrapped semicolon, normalize ~S" normalize)
             (let ((edited (%default-edit adjacent :form-type "defun" :form-name "a"
                                          :operation "replace" :readtable name
                                          :normalize-blank-lines normalize
                                          :content "(defun a () 3) ; new note")))
               (let ((*readtable* table)
                     (*package* (symbol-package 'b)))
                 (with-input-from-string (stream edited)
                   (let ((first (read stream nil :eof))
                         (second (read stream nil :eof)))
                     (ok (equal '(defun a () 3) first))
                     (ok (equal '(defun b () 2) second))))))
             (ok (string= (%default-edit commented :form-type "defun" :form-name "a"
                                         :operation "replace" :readtable name
                                         :normalize-blank-lines normalize
                                         :content "(defun a () 3)")
                          (format nil "(defun a () 3) ; old note~%~:[~;~%~](defun b () 2)~%"
                                  normalize)))
             (ok (string= (%default-edit commented :form-type "defun" :form-name "a"
                                         :operation "delete" :readtable name
                                         :normalize-blank-lines normalize)
                          (format nil "(defun b () 2)~%")))))
      (named-readtables:unregister-readtable name))))

(deftest lisp-edit-form-preserves-semicolon-source-with-noncomment-semantics
  (let ((name :cl-mcp-test-edit-semicolon-form)
        (table (copy-readtable nil))
        (source (format nil "(defun a () 1) ; (defun b () 2)~%")))
    (set-macro-character #\; (lambda (stream char) (declare (ignore stream char)) :marker)
                         nil table)
    (named-readtables:register-readtable name table)
    (unwind-protect
         (dolist (normalize '(nil t))
           (testing (format nil "semicolon as a form, normalize ~S" normalize)
             (let ((result (%default-edit source :form-type "defun" :form-name "a"
                                          :operation "delete" :readtable name
                                          :normalize-blank-lines normalize)))
               (ok (string= result (format nil "; (defun b () 2)~%")))
               (let ((*readtable* table)
                     (*package* (symbol-package 'b)))
                 (with-input-from-string (stream result)
                   (let ((first (read stream nil :eof))
                         (second (read stream nil :eof)))
                     (ok (eq :marker first))
                     (ok (equal '(defun b () 2) second))))))))
      (named-readtables:unregister-readtable name))))

(deftest lisp-edit-form-normalizes-around-a-form-and-its-trailing-comment
  (let ((source (format nil "(defun a () 1) ; about a~%;; about b~%(defun b () 2)~%"))
         (inserted "(defun n () 0)")
         (following (format nil ";; about b~%(defun b () 2)~%")))
    (loop for (operation content expected) in
          (list (list "insert_after" inserted
                      (format nil "(defun a () 1) ; about a~%~%~A~%~%~A" inserted following))
                (list "insert_before" inserted (format nil "~A~%~%~A" inserted source))
                (list "delete" nil following))
          do (testing operation
               (with-temp-file "tests/tmp/edit-form-trailing-normalization.lisp" source
                 (lambda (path)
                   (let* ((args (list :file-path path :form-type "defun" :form-name "a"
                                      :operation operation :content content
                                      :normalize-blank-lines t))
                          (preview (apply #'lisp-edit-form :dry-run t args)))
                     (ok (gethash "would_change" preview))
                     (ok (string= (gethash "preview" preview) expected))
                     (ok (string= (fs-read-file path) source))
                     (apply #'lisp-edit-form args)
                     (ok (string= (fs-read-file path) expected)))))))))

(deftest lisp-edit-form-normalizes-trailing-comments-with-the-files-line-endings
  (let ((crlf (coerce '(#\Return #\Newline) 'string)))
    (let ((source (format nil "(defun a () 1) ; about a~A(defun b () 2)~A" crlf crlf))
          (expected (format nil "(defun a () 3) ; about a~A~A(defun b () 2)~A"
                            crlf crlf crlf)))
      (ok (string= (%default-edit source :form-type "defun" :form-name "a"
                                :operation "replace" :content "(defun a () 3)"
                                :normalize-blank-lines t)
                   expected)))))

(deftest lisp-edit-form-uses-the-files-line-endings-in-submitted-forms
  (let ((lf (string #\Newline))
         (crlf (coerce '(#\Return #\Newline) 'string))
         ;; This literal belongs to a different form and contains a lone Return.
         (before (format nil "(defvar *keep* \"a~Cb\")" #\Return))
         (after "(defun last-one () :keep)"))
    (dolist (nl (list crlf lf))
      (let* ((source (format nil "~A~A~A(defun target ()~A  1)~A~A~A~A"
                             before nl nl nl nl nl after nl))
             (other (if (string= nl crlf) lf crlf))
             (input (format nil "(defun changed ()~A  \"a~%b\")" other))
             (form (format nil "(defun changed ()~A  \"a~%b\")" nl))
             (gap (concatenate 'string nl nl)))
        (dolist (normalize '(nil t))
          (dolist (op '("replace" "insert_before" "insert_after" "delete"))
            (let* ((target (format nil "(defun target ()~A  1)" nl))
                   (forms (cond ((string= op "replace") (list before form after))
                                ((string= op "insert_before") (list before form target after))
                                ((string= op "insert_after") (list before target form after))
                                (t (list before after))))
                   (expected (format nil "~{~A~}~A"
                                     (loop for (x . more) on forms collect x
                                           when more collect gap)
                                     nl)))
              (ok (string= expected
                           (%default-edit source :operation op :form-name "target"
                                          :form-type "defun" :content input
                                          :normalize-blank-lines normalize))))))))))

(deftest lisp-edit-form-keeps-verbatim-replacement-in-a-mixed-file
  (let* ((crlf (coerce '(#\Return #\Newline) 'string))
         (form (format nil "(defun target ()~%  1)"))
         (source (format nil ";; one~A;; two~A~A~A~A" crlf crlf crlf form crlf)))
    (ok (string= source (%default-edit source :operation "replace" :form-name "target"
                                          :form-type "defun" :content form
                                          :normalize-blank-lines t)))))

(deftest lisp-edit-form-normalizes-inserted-block-gaps-with-the-dominant-line-ending
  (let* ((crlf (coerce '(#\Return #\Newline) 'string))
         (input (format nil "(defun a () 1) ; first~A(defun b () 2)" crlf)))
    (dolist (nl (list crlf (string #\Newline)))
      (let* ((prefix (format nil ";; isolated CRLF~A;; another~A;; more~A" crlf nl nl))
             (source (format nil "~A(defun target () 0)~A" prefix nl)))
        (ok (string= (format nil "~A(defun target () 0)~A~A(defun a () 1) ; first~A~A~
                                 (defun b () 2)~A" prefix nl nl nl nl nl)
                     (%default-edit source :operation "insert_after" :form-name "target"
                                    :form-type "defun" :content input
                                    :normalize-blank-lines t)))))))

(deftest lisp-edit-form-formats-only-known-gaps-under-a-custom-readtable
  (let* ((name :cl-mcp-test-edit-line-ending-readtable)
         (table (copy-readtable nil))
         (crlf (coerce '(#\Return #\Newline) 'string))
         (source (format nil "(defun target () 0)~A" crlf))
         (form (format nil "(defun a () !~%data)")))
    (set-syntax-from-char #\! #\\ table)
    (named-readtables:register-readtable name table)
    (unwind-protect
         (ok (string= (format nil "~A~A~A ; note~A~A(defun b () 2)~A"
                              source crlf form crlf crlf crlf)
                      (%default-edit source :operation "insert_after" :form-name "target"
                                     :form-type "defun" :normalize-blank-lines t :readtable name
                                     :content (format nil "~A ; note~A(defun b () 2)" form crlf))))
      (named-readtables:unregister-readtable name))))

(deftest lisp-edit-form-distinguishes-a-token-sharp-from-dispatch
  (let* ((crlf (coerce '(#\Return #\Newline) 'string))
         (source (format nil ";; one~A(defun target () nil)~A" crlf crlf)))
    (flet ((body (nl)
             (format nil "(defun target ()~A  '(pre#|a~%b| pre\\ #|c~%d|~A~
                         |e|#|f~%g| #\\# #| comment~Acontinues |# \"h~%i\"))"
                     nl nl nl)))
      (let ((edited (%default-edit source :form-type "defun" :form-name "target"
                                   :operation "replace" :content (body (string #\Newline)))))
        (ok (string= (format nil ";; one~A~A~A" crlf (body crlf) crlf) edited))
        (ok (equal (read-from-string (body (string #\Newline))) (read-from-string edited)))))))

(deftest lisp-edit-form-keeps-a-literal-return-before-a-submitted-line-ending
  (let* ((crlf (coerce '(#\Return #\Newline) 'string))
         (source (format nil ";; heading~A(defun target () nil)~A" crlf crlf))
         (prefix (format nil "(defun target () (list #\\~C" #\Return))
         (submitted (format nil "~A~%  :next))" prefix))
         (edited (%default-edit source :form-type "defun" :form-name "target"
                                :operation "replace" :content submitted)))
    (ok (string= (format nil ";; heading~A~A~A  :next))~A" crlf prefix crlf crlf) edited))
    (ok (equal (read-from-string submitted) (read-from-string edited)))))

(deftest lisp-edit-form-copies-the-adjacent-gap-in-a-mixed-file
  (let* ((crlf (coerce '(#\Return #\Newline) 'string))
         (prefix (format nil ";; first~A;; second~A(defun target () 1)" crlf crlf))
         (suffix (format nil "~%(defun next () 3)~A" crlf))
         (source (concatenate 'string prefix suffix)))
    (ok (string= (format nil "~A~%(defun added ()~A  2)~A" prefix crlf suffix)
                 (%default-edit source :form-type "defun" :form-name "target"
                                :operation "insert_after"
                                :content (format nil "(defun added ()~%  2)"))))))

(deftest lisp-edit-form-setf-name-matches-without-its-package-prefix
  ;; Issue #326: (setf c::top-level-lambda-max) was reported unmatched by
  ;; "(setf top-level-lambda-max)"; a package prefix inside a (setf ...) name is
  ;; ignored as it is in a method's name.
  (with-temp-file "tests/tmp/edit-form-setf-prefix.lisp"
      (format nil "(in-package :cl-user)~%~%(defun (setf sb-c::top-level-lambda-max) (v o)~%  v)~%~%~
                   (defun (setf no-such-pkg-326::other-326) (v o)~%  o)~%")
    (lambda (path)
      (dolist (name '("(setf top-level-lambda-max)" "(setf sb-c::top-level-lambda-max)"))
        (ok (lisp-edit-form :file-path path :form-type "defun" :form-name name
                            :operation "replace" :dry-run t
                            :content "(defun (setf sb-c::top-level-lambda-max) (v o) o)")
            name))
      (ok (lisp-edit-form :file-path path :form-type "defun" :form-name "(setf other-326)"
                          :operation "replace" :dry-run t
                          :content "(defun (setf no-such-pkg-326::other-326) (v o) v)")))))

(deftest lisp-edit-form-missing-form-errors
  (testing "missing form signals an error and leaves file unchanged"
    (with-temp-file "tests/tmp/edit-form-missing.lisp"
        "(defun present () :ok)\n"
      (lambda (path)
        (let ((before (fs-read-file path)))
          (ok (handler-case
                  (progn
                    (lisp-edit-form :file-path path
                                    :form-type "defun"
                                    :form-name "absent"
                                    :operation "replace"
                                    :content "(defun absent () nil)")
                    nil)
                (error () t)))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-edit-form-invalid-content-errors
  (testing "invalid content is rejected before touching the file"
    (with-temp-file "tests/tmp/edit-form-invalid.lisp"
        (format nil "(defun sample () :ok)~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (ok (handler-case
                  (progn
                    (lisp-edit-form :file-path path
                                    :form-type "defun"
                                    :form-name "sample"
                                    :operation "replace"
                                    ;; Multiple forms - cannot be single valid form
                                    :content (format nil "(defun sample () 1) (defun other () 2)"))
                    nil)
                (error (e)
                  (setf err-msg (princ-to-string e))
                  t)))
          (ok (stringp err-msg))
          (ok (search "replace takes exactly one top-level form" err-msg))
          (ok (search "insert_after" err-msg))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-edit-form-trailing-garbage-errors
  (testing "trailing malformed content is not classified as multiple forms"
    (with-temp-file "tests/tmp/edit-form-trailing-garbage.lisp"
        (format nil "(defun sample () :ok)~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err-msg nil))
          (ok (handler-case
                  (progn
                    (lisp-edit-form :file-path path
                                    :form-type "defun"
                                    :form-name "sample"
                                    :operation "replace"
                                    :content "(defun sample () :new) #<")
                    nil)
                (error (e)
                  (setf err-msg (princ-to-string e))
                  t)))
          (ok (stringp err-msg))
          (ok (search "trailing malformed characters" err-msg))
          (ok (null (search "multiple forms are not supported in a single call" err-msg)))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-edit-form-addresses-a-long-declaim-by-the-name-it-lists
  ;; A list-valued name was matched against its PRINC text, which the pretty
  ;; printer broke over several lines and wrote :PACKAGE as PACKAGE, while the
  ;; "not found" listing showed it flattened: the name the error offered never
  ;; matched.
  (let ((source (format nil "(declaim (ftype (function (string &key (:package (or null package symbol string)))~%~
                          (values (or null string) (or null integer) t &optional))~%~
                code-find-definition))~%~%(defun code-find-definition (s &key package)~%  ~
                (declare (ignore package))~%  (values s 1 t))~%")))
    (with-temp-file "tests/tmp/edit-form-long-declaim.lisp" source
      (lambda (path)
        (let ((listed nil))
          (testing "the not-found listing gives the name on one line, keywords kept"
            (handler-case
                (lisp-edit-form :file-path path :form-type "declaim" :form-name "nope"
                                :operation "replace" :content "(declaim (optimize speed))"
                                :dry-run t)
              (error (e)
                (let* ((text (princ-to-string e))
                       (start (search "(declaim (ftype" text))
                       (end (and start (search "code-find-definition))" text :start2 start))))
                  (setf listed (and end (subseq text (+ start (length "(declaim "))
                                                (+ end (length "code-find-definition)"))))))))
            (ok listed)
            (ok (and listed (null (find #\Newline listed))) listed)
            (ok (and listed (search "&key (:package" listed)) listed))
          (testing "that name, and the same name with other whitespace, both address the form"
            (dolist (name (list listed
                                ;; As earlier versions listed it: PRINC text, no colon.
                                "(ftype (function (string &key (package (or null package symbol string))) (values (or null string) (or null integer) t &optional)) code-find-definition)"
                                (format nil "(ftype~%  (function (string &key (:package (or null package symbol string)))~%    (values (or null string) (or null integer) t &optional))~%  code-find-definition)")))
              (ok (handler-case
                      (progn
                        (lisp-edit-form :file-path path :form-type "declaim" :form-name name
                                        :operation "replace" :dry-run t
                                        :content "(declaim (ftype function code-find-definition))")
                        t)
                    (error (e) (princ-to-string e)))
                  name)))
          (ok (string= source (fs-read-file path)) "dry runs wrote nothing"))))))

(deftest lisp-edit-form-list-name-normalization-keeps-strings-and-escapes
  (flet ((addresses-p (path form-type form-name)
           (handler-case
               (progn
                 (lisp-edit-form :file-path path :form-type form-type :form-name form-name
                                 :operation "replace" :dry-run t
                                 :content "(defun replaced () nil)")
                 t)
             (error (e) (princ-to-string e)))))
    (testing "a string name that starts with ( is compared as written"
      (with-temp-file "tests/tmp/edit-form-paren-string-name.lisp"
          (format nil "(defmacro defthing (name &body body) `(list ,name ,@body))~%~%~
                       (defthing \"(pkg:value)\" 1)~%")
        (lambda (path)
          (ok (eq t (addresses-p path "defthing" "(pkg:value)"))))))
    (testing "a string name is never matched by another string's normalized text"
      (with-temp-file "tests/tmp/edit-form-paren-string-names.lisp"
          (format nil "(defmacro defthing (name &body body) `(list ,name ,@body))~%~%~
                       (defthing \"(value)\" :short)~%~%~
                       (defthing \"(pkg:value)\" :qualified)~%")
        (lambda (path)
          (let ((preview (lisp-edit-form :file-path path :form-type "defthing"
                                         :form-name "(pkg:value)" :operation "replace"
                                         :dry-run t :content "(defthing \"x\" 1)")))
            (ok (search ":qualified" (gethash "original" preview))
                "(pkg:value) picks its own form, without an ambiguity error")))))
      (with-temp-file "tests/tmp/edit-form-paren-string-name-only-short.lisp"
          (format nil "(defmacro defthing (name &body body) `(list ,name ,@body))~%~%~
                       (defthing \"(value)\" :short)~%")
        (lambda (path)
          (ok (stringp (addresses-p path "defthing" "(pkg:value)"))
              "\"(value)\" is not \"(pkg:value)\"")))
    (testing "a name the listing writes with |...| escapes addresses its form"
      (with-temp-file "tests/tmp/edit-form-escaped-setf-name.lisp"
          (format nil "(defun (setf |foo:bar|) (new x) (list new x))~%~%~
                       (defun (setf bar) (new x) (list x new))~%")
        (lambda (path)
          (let ((listed (handler-case
                            (progn (lisp-edit-form :file-path path :form-type "defun"
                                                   :form-name "nope" :operation "replace"
                                                   :dry-run t :content "(defun nope () nil)")
                                   nil)
                          (error (e) (princ-to-string e)))))
            (ok (search "(defun (setf |foo:bar|))" listed) listed))
          (ok (eq t (addresses-p path "defun" "(setf |foo:bar|)")))
          (let ((preview (lisp-edit-form :file-path path :form-type "defun"
                                         :form-name "(setf bar)" :operation "replace"
                                         :dry-run t :content "(defun (setf bar) (new x) x)")))
            (ok (search "(list x new)" (gethash "original" preview))
                "(setf bar) is the plain one, never the |foo:bar| one")))))))

(deftest escaped-form-names-select-only-their-own-definition
  (with-temp-file "tests/tmp/edit-form-symbol-spelling.lisp"
      (format nil "(defun |Foo| () :mixed)~%(defun foo () :plain)~%~
                   (defun |foo| () :lower)~%(defun |weird name)| () :odd)~%~
                   (defun |a  b#:C| () :spaces)~%(defun |x\\|Y| () :pipe)~%~
                   (defun (setf |Foo|) (v) :writer)~%(defun (setf foo) (v) :other)~%~
                   (defmethod |Foo| ((x |Bar|)) :method)~%(defmethod foo ((x bar)) :usual)~%")
    (lambda (path)
      (flet ((original (name &optional (type "defun"))
               (handler-case
                   (gethash "original"
                            (lisp-edit-form :file-path path :form-type type :form-name name
                                            :operation "replace" :dry-run t
                                            :content "(defun preview () t)"))
                 (error (e) (princ-to-string e)))))
        (loop for (name needle) in '(("foo" ":plain") ("FoO" ":plain") ("|Foo|" ":mixed")
                                     ("|FOO|" ":plain") ("F\\o\\o" ":mixed")
                                     ("|foo|" ":lower") ("|weird name)|" ":odd")
                                     ("weird name)" ":odd") ("|a  b#:C|" ":spaces")
                                     ("|x\\|Y|" ":pipe") ("(setf |Foo|)" ":writer")
                                     ("(SETF FOO)" ":other") ("(setf |FOO|)" ":other"))
              do (let ((text (original name))) (ok (search needle text) text)))
        (ok (search ":method" (original "|Foo| ((x |Bar|))" "defmethod")))
        (ok (search ":usual" (original "foo ((x bar))" "defmethod")))
        (ok (search ":usual" (original "|FOO| ((x |BAR|))" "defmethod")))
        (ok (search "(defun |Foo|)" (original "missing")))
        (lisp-patch-form :file-path path :form-type "defun" :form-name "|Foo|"
                         :old-text ":mixed" :new-text ":patched")
        (lisp-edit-form :file-path path :form-type "defun" :form-name "foo" :operation "delete")
        (let ((after (fs-read-file path)))
          (ok (search "(defun |Foo| () :patched)" after))
          (ok (search "(defun |foo| () :lower)" after))
          (ng (search ":plain" after)))))))

(deftest method-keyword-escapes-survive-normalization
  (with-temp-file "tests/tmp/edit-form-keyword-spaces.lisp"
      (format nil "(defmethod f ((x (eql :|A  B|))) :two)~%~
                   (defmethod f ((x (eql :|A B|))) :one)~%~
                   (defmethod g :|A  B| (x) :two)~%(defmethod g :|A B| (x) :one)~%")
    (lambda (path)
      (dolist (name '("f ((x (eql :|A  B|)))" "g :|A  B| (x)"))
        (let ((preview (lisp-edit-form :file-path path :form-type "defmethod"
                                      :form-name name :operation "delete" :dry-run t)))
          (ok (search ":two" (gethash "original" preview))))))))

(deftest a-flattened-name-does-not-select-another-definition
  (with-temp-file "tests/tmp/edit-form-newline-name.lisp"
      (format nil "(defun |X~%Y| () :newline)~%(defun |x y| () :space)~%~
                   (defun (setf |X~%Y|) (v) :writer)~%(defun (setf |X Y|) (v) :other)~%")
    (lambda (path)
      (flet ((preview (name)
               (handler-case
                   (gethash "original"
                            (lisp-edit-form :file-path path :form-type "defun"
                                            :form-name name :operation "delete" :dry-run t))
                 (error (e) (princ-to-string e)))))
        (ok (search "Multiple matches" (preview "X Y")))
        (ok (search ":newline" (preview (format nil "|X~%Y|"))))
        (ok (search ":space" (preview "|x y|")))
        (ok (search ":writer" (preview (format nil "(setf |X~%Y|)"))))
        (ok (search ":other" (preview "(setf |X Y|)")))))))

(deftest selectors-ignore-the-callers-print-escape
  (with-temp-file "tests/tmp/edit-form-print-escape.lisp"
      (format nil "(defun |Foo| () :mixed)~%")
    (lambda (path)
      (let ((*print-escape* nil))
        (ok (handler-case
                (progn
                  (lisp-edit-form :file-path path :form-type "defun" :form-name "foo"
                                  :operation "delete" :dry-run t)
                  nil)
              (error (e) (search "not found" (princ-to-string e)))))))))

(deftest potential-numbers-keep-their-source-spelling
  (with-temp-file "tests/tmp/edit-form-potential-numbers.lisp"
      (format nil "(defclass 3d () ())~%(defclass |3d| () ())~%(defun 4x4 () :plain)~%~
                   (defun (setf 3d) (v) v)~%(defmethod area ((x 3d)) x)~%")
    (lambda (path)
      (loop for (type name expected)
              in '(("defclass" "3d" "defclass 3d") ("defclass" "|3D|" "defclass 3d")
                   ("defclass" "|3d|" "defclass |3d|") ("defun" "(setf 3d)" "(setf 3d)")
                   ("defmethod" "area ((x 3d))" "((x 3d))"))
            do (let ((preview (lisp-edit-form :file-path path :form-type type
                                              :form-name name :operation "delete" :dry-run t)))
                 (ok (search expected (gethash "original" preview)))))
      (lisp-patch-form :file-path path :form-type "defun" :form-name "4x4"
                       :old-text ":plain" :new-text ":patched")
      (ok (search "(defun 4x4 () :patched)" (fs-read-file path))))))

(deftest symbol-escapes-do-not-reinterpret-string-names
  (with-temp-file "tests/tmp/edit-form-bar-string-name.lisp"
      (format nil "(defthing \"|FOO|\" :bars)~%(defthing \"foo\" :plain)~%")
    (lambda (path)
      (let ((preview (lisp-edit-form :file-path path :form-type "defthing"
                                     :form-name "|FOO|" :operation "delete" :dry-run t)))
        (ok (search ":bars" (gethash "original" preview)))))))

(deftest a-plain-name-never-falls-back-to-a-case-distinct-symbol
  (dolist (pair '(("foo" "|Foo|") ("foo" "|foo|") ("(setf foo)" "(setf |Foo|)")))
    (destructuring-bind (requested defined) pair
      (with-temp-file "tests/tmp/edit-form-symbol-refusal.lisp"
          (format nil "(defun ~A () :untouched)~%" defined)
        (lambda (path)
          (let ((before (fs-read-file path)))
            (flet ((refuses (operation)
                     (handler-case (progn (funcall operation) nil)
                       (error (e) (search "not found" (princ-to-string e))))))
              (ok (refuses (lambda ()
                             (lisp-edit-form :file-path path :form-type "defun"
                                             :form-name requested :operation "replace"
                                             :content "(defun foo () :wrong)" :dry-run t))))
              (ok (refuses (lambda ()
                             (lisp-patch-form :file-path path :form-type "defun"
                                              :form-name requested :old-text ":untouched"
                                              :new-text ":wrong" :dry-run t))))
              (ok (refuses (lambda ()
                             (lisp-edit-form :file-path path :form-type "defun"
                                             :form-name requested :operation "delete"))))
              (ok (string= before (fs-read-file path))))))))))

(deftest out-of-range-index-pluralizes-match
  (with-temp-file "tests/tmp/edit-form-plural.lisp"
      (format nil "(defun f () 1)~%(defun f () 2)~%(defun g () 3)~%")
    (lambda (path)
      (flet ((message (name)
               (handler-case
                   (lisp-edit-form :file-path path :form-type "defun" :form-name name
                                   :operation "delete" :dry-run t)
                 (error (e) (princ-to-string e)))))
        (ok (search "only 2 matches found" (message "f[2]")))
        (ok (search "only 1 match found" (message "g[1]")))))))

(deftest lisp-edit-form-index-counts-the-forms-the-ambiguity-listing-shows
  (with-temp-file "tests/tmp/edit-form-index-listing.lisp"
      (format nil "(defun (setf |Foo|) (v) :escaped)~%~%~
                   (defun (setf foo) (v) :first)~%~%~
                   (defun (setf foo) (v) :second)~%")
    (lambda (path)
      (flet ((original (name)
               (gethash "original"
                        (lisp-edit-form :file-path path :form-type "defun" :form-name name
                                        :operation "replace" :dry-run t
                                        :content "(defun (setf foo) (v) v)"))))
        (let ((listing (handler-case (progn (original "(setf foo)") nil)
                         (error (e) (princ-to-string e)))))
          (ok (search "[0] (setf foo)" listing) listing)
          (ok (search "[1] (setf foo)" listing) listing)
          (ok (null (search "[2]" listing)) listing))
        (ok (search ":first" (original "(setf foo)[0]")))
        (ok (search ":second" (original "(setf foo)[1]")))))))

(deftest lisp-edit-form-ambiguity-listing-names-the-exact-form-name-to-pass
  ;; An index is relative to the caller's original form_name, including its whitespace.
  (with-temp-file "tests/tmp/edit-form-ambiguity-form-names.lisp"
      (format nil "(defun (setf foo) (v) :first)~%~%(defun (setf foo) (v) :second)~%")
    (lambda (path)
      (let ((listing (handler-case
                         (progn (lisp-edit-form :file-path path :form-type "defun"
                                                :form-name "  (setf foo)" :operation "replace"
                                                :dry-run t :content "(defun (setf foo) (v) v)")
                                nil)
                       (error (e) (princ-to-string e)))))
        (ok (search "Multiple matches" listing)
            "leading whitespace does not hide a list-valued name")
        (ok (search "form_name \"  (setf foo)[1]\"" listing)
            "the hint is the caller's own text, so it is the same query")))))

(deftest lisp-edit-form-whitespace-in-names-is-kept-where-it-names-something
  (flet ((original (path type name)
           (handler-case
               (gethash "original"
                        (lisp-edit-form :file-path path :form-type type :form-name name
                                        :operation "replace" :dry-run t
                                        :content "(defthing \"x\" 1)"))
             (error (e) (princ-to-string e)))))
    (testing "a string name's own spaces still tell it apart"
      (with-temp-file "tests/tmp/edit-form-spaced-string-names.lisp"
          (format nil "(defmacro defthing (name &body body) `(list ,name ,@body))~%~%~
                       (defthing \"foo\" :a)~%~%(defthing \"foo \" :b)~%~%(defthing \" /x \" :c)~%")
        (lambda (path)
          (ok (search ":b" (original path "defthing" "foo ")))
          (ok (search ":a" (original path "defthing" "foo")))
          (ok (search ":c" (original path "defthing" " /x "))))))
    (testing "the form_name a listing spells round-trips for a multi-line name"
      (with-temp-file "tests/tmp/edit-form-multiline-index.lisp"
          (format nil "(defmethod foo ((x t)) :first)~%~%(defmethod foo ((x t)) :second)~%~%~
                       (defun (setf bar) (v) :one)~%~%(defun (setf bar) (v) :two)~%")
        (lambda (path)
          (dolist (case (list (list "defmethod" (format nil "foo~%  ((x t))") ":second")
                              (list "defun" (format nil "(setf~%  bar)") ":two")))
            (destructuring-bind (type name expected) case
              (let* ((listing (original path type name))
                     (start (search "(form_name \"" listing :from-end t))
                     (spelled (and start
                                   (read-from-string listing t nil
                                                     :start (+ start (length "(form_name "))))))
                (ok (stringp spelled) listing)
                (ok (and (stringp spelled) (search expected (original path type spelled)))
                    spelled)))))))
    (testing "a name matching a form as written wins over forms it matches only normalized"
      (with-temp-file "tests/tmp/edit-form-verbatim-first.lisp"
          (format nil "(defmacro defthing (name &body body) `(list ',name ,@body))~%~%~
                       (defthing \" (x)\" :string)~%~%(defthing (x) :list)~%~%~
                       (defun (setf foo) (v x) :plain)~%~%(defun (setf |a:foo|) (v x) :escaped)~%")
        (lambda (path)
          (ok (search ":string" (original path "defthing" " (x)")))
          (ok (search ":list" (original path "defthing" "(x)")))
          (ok (search ":escaped" (original path "defun" "(setf a:foo)"))
              "the PRINC text an earlier listing showed still selects its own form"))))
    (testing "every hint in a mixed string/list listing selects the form on its line"
      (with-temp-file "tests/tmp/edit-form-mixed-hints.lisp"
          (format nil "(defmacro defthing (name &body body) `(list ',name ,@body))~%~%~
                       (defthing \"(a b)\" :string)~%~%(defthing (a b) :list-1)~%~%~
                       (defthing (a  b) :list-2)~%")
        (lambda (path)
          (let* ((listing (original path "defthing" "(a  b)"))
                 (hints (let ((found '()) (start 0))
                          (loop for pos = (search "(form_name " listing :start2 start)
                                while pos
                                do (multiple-value-bind (hint end)
                                       (read-from-string listing t nil
                                                         :start (+ pos (length "(form_name ")))
                                     (push hint found)
                                     (setf start end)))
                          (nreverse found))))
            (ok (= 2 (length hints)) listing)
            (when (= 2 (length hints))
              (ok (search ":list-1" (original path "defthing" (first hints))) (first hints))
              (ok (search ":list-2" (original path "defthing" (second hints)))
                  (second hints)))))))))

(deftest lisp-edit-form-not-found-listing-survives-a-long-literal-list
  ;; %NAMES-ONLY recursed on the cdr, so a top-level form whose second
  ;; element is a long list exhausted the stack while the "not found"
  ;; listing was built.
  (with-temp-file "tests/tmp/edit-form-long-literal-list.lisp"
      (format nil "(defun foo () 1)~%~%(register-data '(~{~D~^ ~}))~%"
              (loop for i below 100000 collect i))
    (lambda (path)
      (let ((message (handler-case
                         (progn (lisp-edit-form :file-path path :form-type "defun"
                                                :form-name "bar" :operation "replace"
                                                :dry-run t :content "(defun bar () 2)")
                                nil)
                       (error (e) (princ-to-string e)))))
        (ok (and message (search "Its defun forms are: (defun foo)." message)) message))))
  (testing "a long vector literal is no slower to list than a long list"
    (with-temp-file "tests/tmp/edit-form-long-literal-vector.lisp"
        (format nil "(defun foo () 1)~%~%(register-data '#(~{~D~^ ~}))~%"
                (loop for i below 100000 collect i))
      (lambda (path)
        (let* ((start (get-internal-real-time))
               (message (handler-case
                            (progn (lisp-edit-form :file-path path :form-type "defun"
                                                   :form-name "bar" :operation "replace"
                                                   :dry-run t :content "(defun bar () 2)")
                                   nil)
                          (error (e) (princ-to-string e))))
               (seconds (/ (- (get-internal-real-time) start)
                           internal-time-units-per-second)))
          (ok (and message (search "Its defun forms are: (defun foo)." message)) message)
          (ok (< seconds 5) (format nil "listing took ~,1Fs" seconds)))))))

(deftest lisp-edit-form-read-eval-disabled
  (testing "a file holding #. is edited without the #. ever being evaluated"
    (let* ((flag-path (project-path "tests/tmp/read-eval-flag"))
           (read-eval-form
             (format nil
                     (concatenate
                      'string
                      "#.(progn (with-open-file "
                      "(s \"~A\" :direction :output "
                      ":if-exists :supersede :if-does-not-exist :create) "
                      "(write-line \"executed\" s)) "
                      "'(defun target () :ok))")
                     flag-path))
           (content (format nil "~A~%(defun target () :ok)~%" read-eval-form)))
      (ignore-errors (delete-file flag-path))
      (unwind-protect
           (with-temp-file "tests/tmp/edit-form-read-eval.lisp"
             content
             (lambda (path)
               (lisp-edit-form :file-path path
                               :form-type "defun"
                               :form-name "target"
                               :operation "replace"
                               :content "(defun target () :updated)")
               (let ((after (fs-read-file path)))
                 (ok (search "(defun target () :updated)" after) "the defun is replaced")
                 (ok (eql 0 (search read-eval-form after)) "the #. form is kept as written"))
               (ok (not (probe-file flag-path)) "the #. was never evaluated")))
        (ignore-errors (delete-file flag-path))))))

(deftest lisp-edit-form-cannot-write-what-it-cannot-read-back
  (testing "content holding SBCL's character names, #. and #S is written and edited again"
    (with-temp-file "tests/tmp/edit-form-reader-parity.lisp"
        (format nil "(defun f () :old)~%")
      (lambda (path)
        (dolist (content '("(defun f () (string #\\Nul))"
                           "(defun f () (list #\\Esc #\\RIGHTWARDS_DOUBLE_ARROW #\\U+2192))"
                           "(defun f () (list #.(+ 1 2) #S(point :x 1)))"
                           "(defun f () (uiop:no-such-function-336 1))"
                           "(defun f () (list #+#.(cl:if t '(:and) '(:or)) :kept))"
                           "(defun f () :done)"))
          (lisp-edit-form :file-path path :form-type "defun" :form-name "f"
                          :operation "replace" :content content)
          (ok (search content (fs-read-file path)) content)))))
  (testing "a typo of a real package's symbol leaves the file editable (#320)"
    (with-temp-file "tests/tmp/edit-form-symbol-typo.lisp"
        (format nil "(in-package #:cl-user)~%~%(defun f (l) (uiop:no-such-function-320 l))~%")
      (lambda (path)
        (lisp-edit-form :file-path path :form-type "defun" :form-name "f"
                        :operation "replace" :content "(defun f (l) (uiop:getenv l))")
        (ok (search "(defun f (l) (uiop:getenv l))" (fs-read-file path)))
        (ok (null (find-symbol "NO-SUCH-FUNCTION-320" "UIOP"))
            "reading the typo interned nothing into UIOP")))))

(deftest lisp-edit-form-missing-symbol-under-a-readtable-names-the-way-out
  ;; Under a named readtable SBCL's reader reads the file, and it can only
  ;; intern a symbol the package lacks, so the parse stops there (#320): the
  ;; error must not send the caller to the readtable argument, and the file
  ;; must still be rewritable.
  (if (not (find-package "NAMED-READTABLES"))
      (skip "named-readtables not available")
      (progn
        (with-temp-file "tests/tmp/edit-form-missing-symbol-rt.lisp"
            (format nil "(named-readtables:in-readtable :standard)~%~%~
                         (defun f (l) (uiop:no-such-function-336-rt l))~%")
          (lambda (path)
            (let ((message (handler-case
                               (progn (lisp-edit-form :file-path path :form-type "defun"
                                                      :form-name "f" :operation "replace"
                                                      :content "(defun f (l) l)")
                                      nil)
                             (error (e) (princ-to-string e)))))
              (ok (and message (search "lacks that symbol" message)) message)
              (ok (and message (null (search "pass the readtable parameter" message)))
                  "no readtable advice"))
            (ok (eq :missing-symbol
                    (nth-value 1 (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                                  (pathname path))))
                "the overwrite path is open")
            (ok (null (find-symbol "NO-SUCH-FUNCTION-336-RT" "UIOP")))))
        ;; Review of PR #336: content was checked with stand-ins while the file
        ;; is read by SBCL's reader, so an edit wrote what no tool read back.
        (with-temp-file "tests/tmp/edit-form-missing-symbol-rt-content.lisp"
            (format nil "(in-package #:cl-user)~%~%(named-readtables:in-readtable :standard)~%~%~
                         (defun f (l) l)~%~%(defun g () 1)~%")
          (lambda (path)
            (let ((before (fs-read-file path)))
              (ok (handler-case
                      (progn (lisp-edit-form :file-path path :form-type "defun" :form-name "f"
                                             :operation "replace"
                                             :content "(defun f (l) (uiop:no-such-fn-336-rt l))")
                             nil)
                    (error () t))
                  "content the file's reader cannot read back is refused")
              (ok (equal before (fs-read-file path)) "and nothing is written")
              (ok (null (find-symbol "NO-SUCH-FN-336-RT" "UIOP")))))))))

(deftest lisp-edit-form-auto-repair-missing-parens
  (testing "missing closing parentheses are automatically added via parinfer"
    (with-temp-file "tests/tmp/edit-form-auto-repair.lisp"
        (format nil "(defun original (x)~%  (+ x 1))~%")
      (lambda (path)
        ;; Provide content with missing closing parens
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "original"
                        :operation "replace"
                        :content (format nil "(defun original (x)~%  (* x 2"))
        (let ((updated (fs-read-file path)))
          ;; Verify the function was replaced and parens were auto-completed
          (ok (search "(* x 2)" updated))
          (ok (null (search "(+ x 1)" updated)))
          ;; Verify the updated content is valid Lisp (can be read)
          (ok (handler-case
                  (let ((*read-eval* nil))
                    (read-from-string updated)
                    t)
                (error () nil))))))))

(deftest lisp-edit-form-auto-repair-extra-trailing-paren
  (testing "extra trailing close paren is auto-repaired"
    (with-temp-file "tests/tmp/edit-form-auto-repair-extra-close.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        ;; Content has an extra trailing ")" but should still be repairable.
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "target"
                        :operation "replace"
                        :content "(defun target () :new))")
        (let ((updated (fs-read-file path)))
          (ok (search "(defun target () :new)" updated))
          (ok (null (search ":old" updated)))
          (ok (handler-case
                  (let ((*read-eval* nil))
                    (read-from-string updated)
                    t)
                (error () nil))))))))


(deftest lisp-edit-form-auto-repair-dry-run-extra-trailing-paren
  (testing "dry-run preview applies auto-repair but does not write"
    (with-temp-file "tests/tmp/edit-form-auto-repair-dry-run-extra-close.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (result (lisp-edit-form :file-path path
                                      :form-type "defun"
                                      :form-name "target"
                                      :operation "replace"
                                      :content "(defun target () :new))"
                                      :dry-run t)))
          (ok (hash-table-p result))
          (ok (gethash "would_change" result))
          (ok (search "(defun target () :new)" (gethash "preview" result)))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-edit-form-auto-repair-insert-after-extra-trailing-paren
  (testing "insert_after with extra trailing close paren is auto-repaired"
    (with-temp-file "tests/tmp/edit-form-auto-repair-insert-after-extra-close.lisp"
        (format nil "(defun anchor () :ok)~%")
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "anchor"
                        :operation "insert_after"
                        :content "(defun repaired () :ok))")
        (let ((updated (fs-read-file path)))
          (ok (search "(defun anchor () :ok)" updated))
          (ok (search "(defun repaired () :ok)" updated))
          (ok (handler-case
                  (let ((*read-eval* nil)
                        (forms 0))
                    (with-input-from-string (s updated)
                      (loop for form = (read s nil :eof)
                            until (eq form :eof)
                            do (incf forms)))
                    (= forms 2))
                (error () nil))))))))

(deftest lisp-edit-form-auto-repair-preserves-neighbor-forms
  (testing "auto-repair only updates target form and keeps neighbors unchanged"
    (with-temp-file "tests/tmp/edit-form-auto-repair-preserve-neighbors.lisp"
        (format nil
                "(defun target (x)~%  (+ x 1))~%~%(defun neighbor () :keep)~%")
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "target"
                        :operation "replace"
                        :content (format nil "(defun target (x)~%  (* x 3"))
        (let ((updated (fs-read-file path)))
          (ok (search "(* x 3)" updated))
          (ok (search "(defun neighbor () :keep)" updated))
          (ok (null (search "(+ x 1)" updated))))))))

(deftest lisp-edit-form-auto-repair-crlf-missing-parens
  (testing "auto-repair handles CRLF content with missing close parens"
    (with-temp-file "tests/tmp/edit-form-auto-repair-crlf.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "target"
                        :operation "replace"
                        :content (format nil
                                         "(defun target (x)~C~C  (* x 2"
                                         #\Return #\Newline))
        (let ((updated (fs-read-file path)))
          (ok (search "(* x 2)" updated))
          (ok (handler-case
                  (let ((*read-eval* nil))
                    (read-from-string updated)
                    t)
                (error () nil))))))))

(deftest lisp-edit-form-content-with-trailing-whitespace
  (testing "single form content with trailing whitespace is accepted"
    (with-temp-file "tests/tmp/edit-form-trailing-whitespace.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "target"
                        :operation "replace"
                        :content (format nil "(defun target () :new)~%~%  ~%"))
        (let ((updated (fs-read-file path)))
          (ok (search "(defun target () :new)" updated))
          (ok (null (search ":old" updated))))))))

(deftest lisp-edit-form-content-with-string-parens
  (testing "parenthesis-like characters inside strings do not confuse parsing"
    (with-temp-file "tests/tmp/edit-form-string-parens.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "target"
                        :operation "replace"
                        :content "(defun target () \"(())\")")
        (let ((updated (fs-read-file path)))
          (ok (search "\"(())\"" updated))
          (ok (handler-case
                  (let ((*read-eval* nil))
                    (read-from-string updated)
                    t)
                (error () nil))))))))

(deftest lisp-edit-form-auto-repair-nested-missing-parens
  (testing "nested forms with missing parens are auto-repaired"
    (with-temp-file "tests/tmp/edit-form-auto-repair-nested.lisp"
        (format nil "(defun helper () :ok)~%")
      (lambda (path)
        ;; Insert a function with multiple missing closing parens
        (let ((content (concatenate 'string
                         "(defun process (data)" (string #\Newline)
                         "  (when data" (string #\Newline)
                         "    (print data)" (string #\Newline)
                         "    (+ 1 2")))
          (lisp-edit-form :file-path path
                          :form-type "defun"
                          :form-name "helper"
                          :operation "insert_after"
                          :content content))
        (let ((updated (fs-read-file path)))
          (ok (search "(defun helper () :ok)" updated))
          (ok (search "(defun process (data)" updated))
          ;; Verify all forms in the file are valid
          (ok (handler-case
                  (let ((*read-eval* nil)
                        (forms 0))
                    (with-input-from-string (s updated)
                      (loop for form = (read s nil :eof)
                            until (eq form :eof)
                            do (incf forms)))
                    (= forms 2))
                (error () nil))))))))

(defun %try-load (system)
  "Attempt to load SYSTEM via Quicklisp or ASDF. Returns T on success, NIL on failure."
  (handler-case
      (cond
        ((find-package :ql)
         (funcall (find-symbol "QUICKLOAD" :ql) system :silent t)
         t)
        ((asdf:find-system system nil)
         (asdf:load-system system)
         t)
        (t nil))
    (error () nil)))

(deftest lisp-edit-form-with-custom-readtable
  (testing "readtable parameter enables editing files with custom reader macros"
    (handler-case
        (progn
          (unless (%try-load :cl-interpol) (error "not available"))
          (with-temp-file "tests/tmp/edit-form-interpol.lisp"
              (format nil "(in-package :cl-user)~%~%(defun greet (name)~%  #?\"Hello, ${name}!\")~%")
            (lambda (path)
              ;; Edit a file containing cl-interpol #? reader macro
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "greet"
                              :operation "replace"
                              :content (format nil "(defun greet (name)~%  #?\"Hi, ${name}!\")")
                              :readtable :interpol-syntax)
              (let ((updated (fs-read-file path)))
                (ok (search "#?\"Hi, ${name}!\"" updated))
                (ok (null (search "#?\"Hello, ${name}!\"" updated)))))))
      (error ()
        (skip "cl-interpol not available")))))

(deftest lisp-edit-form-ignores-blank-readtable
  (testing "blank readtable arguments are treated as omitted"
    (with-temp-file "tests/tmp/edit-form-blank-readtable.lisp"
        (format nil "(defun greet ()~%  :hello)~%")
      (lambda (path)
        (let ((args (make-hash-table :test #'equal)))
          (setf (gethash "file_path" args) path
                (gethash "form_type" args) "defun"
                (gethash "form_name" args) "greet"
                (gethash "operation" args) "replace"
                (gethash "content" args) (format nil "(defun greet ()~%  :hi)~%")
                (gethash "readtable" args) "")
          (cl-mcp/src/lisp-edit-form::lisp-edit-form-handler
           (cl-mcp/src/state:make-state) 1 args))
        (let ((updated (fs-read-file path)))
          (ok (search ":hi" updated))
          (ok (null (search ":hello" updated))))))))

(deftest lisp-edit-form-auto-detects-in-readtable
  (testing "in-readtable form triggers automatic readtable switching"
    (handler-case
        (progn
          (unless (%try-load :cl-interpol) (error "not available"))
          (with-temp-file "tests/tmp/edit-form-in-readtable.lisp"
              (format nil "(in-package :cl-user)~%(named-readtables:in-readtable :interpol-syntax)~%~%(defun greet (name)~%  #?\"Hello, ${name}!\")~%")
            (lambda (path)
              ;; Without explicit readtable parameter, in-readtable should be auto-detected
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "greet"
                              :operation "replace"
                              :content (format nil "(defun greet (name)~%  #?\"Hi, ${name}!\")"))
              (let ((updated (fs-read-file path)))
                (ok (search "#?\"Hi, ${name}!\"" updated))
                (ok (null (search "#?\"Hello, ${name}!\"" updated)))))))
      (error ()
        (skip "cl-interpol not available")))))

(deftest lisp-edit-form-defmethod-qualifier-only
  (testing "defmethod matches by name + qualifier without lambda-list"
    (with-temp-file "tests/tmp/edit-form-qualifier.lisp"
        (format nil "(defmethod resize ((s shape) factor)~%  (* (slot-value s 'size) factor))~%~%(defmethod resize :after ((s shape) factor)~%  (format t \"resized\"))~%")
      (lambda (path)
        ;; Match by "name :qualifier" pattern (Fix #1)
        (lisp-edit-form :file-path path
                        :form-type "defmethod"
                        :form-name "resize :after"
                        :operation "replace"
                        :content (format nil "(defmethod resize :after ((s shape) factor)~%  (format t \"resize complete\"))"))
        (let ((updated (fs-read-file path)))
          ;; Verify the :after method was updated
          (ok (search "resize complete" updated))
          (ok (null (search "resized" updated)))
          ;; Verify the primary method is untouched
          (ok (search "(slot-value s 'size)" updated)))))))

(deftest lisp-edit-form-defmethod-uninterned-specializer
  (testing "defmethod with #: uninterned symbols in specializer matches plain form-name"
    (with-temp-file "tests/tmp/edit-form-uninterned.lisp"
        (format nil
                "(defmethod evaluate ((#:e #:binary-op-expr))~%  :binary)~%~%(defmethod evaluate ((#:e #:num-expr))~%  :num)~%")
      (lambda (path)
        ;; User typed form_name without #: prefixes, as in ordinary source
        (lisp-edit-form :file-path path
                        :form-type "defmethod"
                        :form-name "evaluate ((e binary-op-expr))"
                        :operation "replace"
                        :content
                        (format nil "(defmethod evaluate ((e binary-op-expr))~%  :binary-replaced)"))
        (let ((updated (fs-read-file path)))
          (ok (search ":binary-replaced" updated))
          (ok (null (search ":binary)" updated)))
          (ok (search ":num)" updated))))))
  (testing "defmethod with #: also matches when form-name is written with #:"
    (with-temp-file "tests/tmp/edit-form-uninterned-hash.lisp"
        (format nil
                "(defmethod evaluate ((#:e #:binary-op-expr))~%  :binary)~%~%(defmethod evaluate ((#:e #:num-expr))~%  :num)~%")
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defmethod"
                        :form-name "evaluate ((#:e #:num-expr))"
                        :operation "replace"
                        :content
                        (format nil "(defmethod evaluate ((e num-expr))~%  :num-replaced)"))
        (let ((updated (fs-read-file path)))
          (ok (search ":num-replaced" updated))
          (ok (null (search ":num)" updated)))
          (ok (search ":binary)" updated)))))))

(deftest lisp-edit-form-defmethod-preserves-hash-colon-in-strings
  (testing "#: inside an EQL string specializer is not stripped by the normalizer"
    (with-temp-file "tests/tmp/edit-form-string-hash-colon.lisp"
        (format nil
                "(defmethod tag ((x (eql \"#:keep\")))~%  :hash-keep)~%~%(defmethod tag ((x (eql \"keep\")))~%  :plain-keep)~%")
      (lambda (path)
        ;; Two methods with EQL string specializers differ only by whether
        ;; the literal begins with #:. If %strip-hash-colon blindly removes
        ;; every '#:' substring the two candidates collide and lisp-edit-form
        ;; cannot target either one unambiguously. Matching the quoted form
        ;; exactly must resolve to the '#:keep' variant only.
        (lisp-edit-form :file-path path
                        :form-type "defmethod"
                        :form-name "tag ((x (eql \"#:keep\")))"
                        :operation "replace"
                        :content
                        (format nil "(defmethod tag ((x (eql \"#:keep\")))~%  :hash-keep-replaced)"))
        (let ((updated (fs-read-file path)))
          (ok (search ":hash-keep-replaced" updated))
          (ok (null (search ":hash-keep)" updated)))
          ;; The plain "keep" method must be untouched.
          (ok (search ":plain-keep" updated)))))))

(deftest lisp-edit-form-defmethod-in-another-package
  (testing "a defmethod read in a package of its own matches name + lambda list"
    (with-temp-file "tests/tmp/edit-form-method-package.lisp"
        (format nil "(in-package #:cl-mcp-edit-form-method-fixture)~%~%~
(defmethod paint ((w widget) stream)~%  (list :widget w stream))~%~%~
(defmethod paint ((g gadget) stream)~%  (list :gadget g stream))~%")
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defmethod"
                        :form-name "paint ((g gadget) stream)"
                        :operation "replace"
                        :content (format nil "(defmethod paint ((g gadget) stream)~%  ~
(list :gadget-replaced g stream))"))
        (let ((updated (fs-read-file path)))
          (ok (search ":gadget-replaced" updated))
          (ok (search "(list :widget w stream)" updated)))))))

(deftest lisp-edit-form-defmethod-ignores-prefixes-and-line-breaks
  (testing "package prefixes and line breaks in form_name do not matter"
    (with-temp-file "tests/tmp/edit-form-method-prefix.lisp"
        (format nil "(in-package #:cl-mcp-edit-form-method-fixture)~%~%~
(defmethod paint ((w widget) stream)~%  (list :widget w stream))~%")
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defmethod"
                        :form-name (format nil "cl-mcp-edit-form-method-fixture::paint ~
((w cl-mcp-edit-form-method-fixture::widget)~%    stream)")
                        :operation "replace"
                        :content (format nil "(defmethod paint ((w widget) stream)~%  ~
(list :widget-replaced w stream))"))
        (ok (search ":widget-replaced" (fs-read-file path)))))))

(deftest lisp-edit-form-defmethod-long-lambda-list
  (testing "a lambda list longer than a printed line still matches on one line"
    (with-temp-file "tests/tmp/edit-form-method-long.lisp"
        (format nil "(defmethod write-out ((stream sink) string &optional (start 0) end ~
(fill-pointer-output nil) (element-type 'character))~%  ~
(list stream string start end fill-pointer-output element-type))~%")
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defmethod"
                        :form-name (concatenate 'string
                            "write-out ((stream sink) string &optional (start 0) end "
                            "(fill-pointer-output nil) (element-type 'character))")
                        :operation "replace"
                        :content (format nil "(defmethod write-out ((stream sink) string ~
&optional (start 0) end (fill-pointer-output nil) (element-type 'character))~%  :long-replaced)"))
        (ok (search ":long-replaced" (fs-read-file path)))))))

(deftest lisp-edit-form-defmethod-prefers-the-exact-signature
  (testing "a primary method's full signature does not also pick the :around method"
    (with-temp-file "tests/tmp/edit-form-method-around.lisp"
        (format nil "(defmethod area ((s circle))~%  :primary)~%~%~
(defmethod area :around ((s circle))~%  (call-next-method))~%")
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defmethod"
                        :form-name "area ((s circle))"
                        :operation "replace"
                        :content (format nil "(defmethod area ((s circle))~%  :primary-replaced)"))
        (let ((updated (fs-read-file path)))
          (ok (search ":primary-replaced" updated))
          (ok (search "(call-next-method)" updated)))))))

(deftest lisp-edit-form-string-name-with-colon
  (testing "a string form name holding a colon matches, with or without its quotes"
    (dolist (form-name '("my-lib:feature" "\"my-lib:feature\""))
      (with-temp-file "tests/tmp/edit-form-string-colon.lisp"
          (format nil "(deftest \"my-lib:feature\"~%  (ok t))~%~%(defun untouched () :ok)~%")
        (lambda (path)
          (lisp-edit-form :file-path path
                          :form-type "deftest"
                          :form-name form-name
                          :operation "replace"
                          :content (format nil "(deftest \"my-lib:feature\"~%  (ok :replaced))"))
          (let ((updated (fs-read-file path)))
            (ok (search "(ok :replaced)" updated) form-name)
            (ok (search "(defun untouched () :ok)" updated))))))))

(deftest lisp-edit-form-string-name-with-two-spaces
  (testing "a string form name holding two consecutive spaces still matches"
    (dolist (form-name '("adds  two" "\"adds  two\""))
      (with-temp-file "tests/tmp/edit-form-string-spaces.lisp"
          (format nil "(deftest \"adds  two\"~%  (ok t))~%~%(deftest \"adds two\"~%  (ok t))~%")
        (lambda (path)
          (lisp-edit-form :file-path path
                          :form-type "deftest"
                          :form-name form-name
                          :operation "replace"
                          :content (format nil "(deftest \"adds  two\"~%  (ok :replaced))"))
          (let ((updated (fs-read-file path)))
            (ok (search "(ok :replaced)" updated) form-name)
            (ok (search (format nil "(deftest \"adds two\"~%  (ok t))") updated))))))))

(deftest lisp-edit-form-with-package-qualified-readtable
  (call-with-qualified-readtable
   (lambda (name client-name)
     (with-temp-file "tests/tmp/edit-form-pkg-qualified-rt.lisp"
         (format nil "(defun target () #?:before)~%")
       (lambda (path)
         (testing "The Lisp API accepts the readtable's symbol"
           (lisp-edit-form :file-path path :form-type "defun" :form-name "target"
                           :operation "replace" :content "(defun target () #?:direct)"
                           :readtable name)
           (ok (search "(defun target () #?:direct)" (fs-read-file path))))
         (testing "A JSON tool call accepts its package-qualified name"
           (let ((result (call-readtable-tool
                          "lisp-edit-form"
                          (make-ht "file_path" path "form_type" "defun" "form_name" "target"
                                   "operation" "replace" "content" "(defun target () #?:client)"
                                   "readtable" client-name))))
             (ok (string= "target" (gethash "form_name" result)))
             (ok (search "(defun target () #?:client)" (fs-read-file path))))))))))

(deftest named-readtable-edits-through-a-worker-package
  (call-with-qualified-readtable
   (lambda (name client-name)
     (declare (ignore name))
     (dolist (declared '(nil t))
       (let* ((start (format nil "(named-readtables:in-readtable ~A)~%" client-name))
              (prefix (format nil "~A(defun before () #?:ok)~%" (if declared start "")))
              (middle "(defun uses (x) #?(worker-pkg-239::helper x))")
              (tail "(defun after () 2)"))
         (with-temp-file "tests/tmp/named-rt-edit-worker-package.lisp"
             (format nil "~A~A~%~A~%" prefix middle tail)
           (lambda (path)
             (flet ((call (tool form &rest args)
                      (let ((input (apply #'make-ht "file_path" path "form_type" "defun"
                                          "form_name" form args)))
                        (unless declared (setf (gethash "readtable" input) client-name))
                        (call-readtable-tool tool input))))
               (let ((preview (call "lisp-edit-form" "after" "operation" "delete"
                                    "dry_run" t)))
                 (ok (equal tail (gethash "original" preview)))
                 (ok (eql (if declared 4 3) (gethash "line" preview))))
               (call "lisp-patch-form" "uses"
                     "old_text" "helper x" "new_text" "helper :changed")
               (call "lisp-edit-form" "after" "operation" "replace"
                     "content" "(defun after () #?(worker-pkg-239:public 3))")
               (call "lisp-patch-form" "after" "old_text" "public 3" "new_text" "public 5")
               (ok (equal (format nil "~A(defun uses (x) #?(worker-pkg-239::helper :changed))~%~
                                       (defun after () #?(worker-pkg-239:public 5))~%"
                                  prefix)
                          (fs-read-file path)))
               (ng (find-package "WORKER-PKG-239"))))))))))

(deftest lisp-edit-form-multiple-matches-error
  (testing "multiple matches without index signals descriptive error"
    (with-temp-file "tests/tmp/edit-form-multi-match.lisp"
        (format nil "(defmethod process ((x string))~%  (string-upcase x))~%~%(defmethod process ((x integer))~%  (* x 2))~%")
      (lambda (path)
        (let ((before (fs-read-file path)))
          ;; Matching just "process" should error since there are 2 methods
          (ok (handler-case
                  (progn
                    (lisp-edit-form :file-path path
                                    :form-type "defmethod"
                                    :form-name "process"
                                    :operation "replace"
                                    :content "(defmethod process ((x string)) :replaced)")
                    nil)
                (error (e)
                  ;; Error message should mention multiple matches and indices
                  (let ((msg (princ-to-string e)))
                    (and (search "Multiple matches" msg)
                         (search "[0]" msg)
                         (search "[1]" msg))))))
          ;; File should be unchanged
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-edit-form-numeric-brackets-can-be-part-of-the-name
  (with-temp-file "tests/tmp/edit-bracket-name.lisp"
      (format nil "(defun foo[1] () :old)~%~%(defun after () 2)~%")
    (lambda (path)
      (lisp-edit-form :file-path path :form-type "defun" :form-name "foo[1]"
                      :operation "replace" :content "(defun foo[1] () :new)")
      (ok (equal (format nil "(defun foo[1] () :new)~%~%(defun after () 2)~%")
                 (fs-read-file path))))))

(deftest numeric-brackets-never-silently-redirect-an-edit
  (let ((source (format nil "(defun foo () 1)~%~%(defun foo[0] () 2)~%")))
    (with-temp-file "tests/tmp/edit-bracket-collision.lisp" source
      (lambda (path)
        (flet ((replace-name (name)
                 (lisp-edit-form :file-path path :form-type "defun" :form-name name
                                 :operation "replace" :content "(defun foo[0] () 3)")))
          (ok (handler-case (progn (replace-name "foo[0]") nil)
                (error (e) (search "ambiguous" (princ-to-string e)))))
          (ok (equal source (fs-read-file path)))
          (multiple-value-bind (node reason)
              (locate-form-in-nodes (parse-top-level-forms source) "defun" "foo[00]")
            (ok (null reason))
            (ok (eql 1 (cl-mcp/src/cst:cst-node-start-line node))))
          (replace-name "foo[0][0]")
          (ok (equal (format nil "(defun foo () 1)~%~%(defun foo[0] () 3)~%")
                     (fs-read-file path))))))))

(deftest numeric-brackets-check-both-readings-across-lookup-scopes
  (dolist (source (list (format nil "(defun foo[1] () :literal)~%~
                                     (progn~%  (defun foo () :a)~%  (defun foo () :b))~%")
                        (format nil "(defun foo () :a)~%(defun foo () :b)~%~
                                     (progn (defun foo[1] () :literal))~%")
                        (format nil "(defun foo[1] () :literal)~%~
                                     #+(or) (defun foo () :a)~%#+(or) (defun foo () :b)~%")
                        (format nil "(defun foo () :a)~%(defun foo () :b)~%~
                                     #+(or) (defun foo[1] () :literal)~%")))
    (with-temp-file "tests/tmp/edit-bracket-scopes.lisp" source
      (lambda (path)
        (ok (handler-case
                (progn
                  (lisp-edit-form :file-path path :form-type "defun" :form-name "foo[1]"
                                  :operation "delete")
                  nil)
              (error (e) (search "ambiguous" (princ-to-string e))))
            source)
        (ok (equal source (fs-read-file path))))))
  (testing "an out-of-range top-level index does not hide a literal inside a wrapper"
    (let ((updated (%replace-in-feature-fixture
                    (format nil "(defun foo () :a)~%(progn (defun foo[1] () :old))~%")
                    "foo[1]" "(defun foo[1] () :new)")))
      (ok (search "(defun foo () :a)" updated))
      (ok (search "(defun foo[1] () :new)" updated)))))

(deftest literal-name-does-not-mask-an-ambiguous-indexed-form-type
  (dolist (literal '("(defun foo[0] () 3)" "(progn (defun foo[0] () 3))"))
    (let ((source (format nil "(defun foo () 1)~%(|cl:defun| foo () 2)~%~A~%" literal)))
      (with-temp-file "tests/tmp/edit-bracket-type-conflict.lisp" source
        (lambda (path)
          (ok (handler-case
                  (progn
                    (lisp-edit-form :file-path path :form-type "cl:defun" :form-name "foo[0]"
                                    :operation "delete")
                    nil)
                (error (e)
                  (let ((message (princ-to-string e)))
                    (and (search "form_type" message) (search "ambiguous" message))))))
          (ok (equal source (fs-read-file path))))))))

(deftest lisp-edit-form-index-syntax-selects-match
  (testing "index syntax [N] selects specific match from multiple"
    (with-temp-file "tests/tmp/edit-form-index-select.lisp"
        (format nil "(defmethod process ((x string))~%  (string-upcase x))~%~%(defmethod process ((x integer))~%  (* x 2))~%")
      (lambda (path)
        ;; Use [1] to select the second match (integer specializer)
        (lisp-edit-form :file-path path
                        :form-type "defmethod"
                        :form-name "process[1]"
                        :operation "replace"
                        :content "(defmethod process ((x integer))~%  (* x 10))")
        (let ((updated (fs-read-file path)))
          ;; Second method (integer) should be updated
          (ok (search "(* x 10)" updated))
          (ok (null (search "(* x 2)" updated)))
          ;; First method (string) should be untouched
          (ok (search "(string-upcase x)" updated)))))))

(deftest normalize-string-uses-symbol-name
  (testing "%normalize-string returns just the symbol name, not package-qualified"
    (let* ((pkg-name "NORMALIZE-TEST-PKG")
           (pkg (or (find-package pkg-name)
                    (make-package pkg-name :use nil))))
      (unwind-protect
           (let ((sym (intern "MY-FUNC" pkg)))
             (ok (string= "my-func"
                          (%normalize-string sym)))
             ;; Also verify non-symbol input still works
             (ok (string= "hello"
                          (%normalize-string "HELLO"))))
        (delete-package pkg-name)))))

(deftest validate-content-with-unknown-package
  (testing "%validate-and-repair-content handles unknown package-qualified symbols"
    (let ((content "(defun process (x) (unknown-val-pkg:transform x))"))
      (ok (stringp
           (cl-mcp/src/lisp-edit-form::%validate-and-repair-content content))))))

(deftest lisp-edit-form-synthesizes-same-file-local-nickname-context
  (testing "lisp-edit-form works when package local nicknames exist only in the file header"
    (let* ((pkg-name "CL-MCP-TMP-LN-SAME-FILE-USER")
           (target-name "CL-MCP-TMP-LN-SAME-FILE-TARGET")
           (relative "tests/tmp/edit-form-local-nickname-same-file.lisp")
           (content
             (format nil
                     "(defpackage #:~A~%  (:use #:cl)~%  (:local-nicknames (#:ad #:~A)))~%~%~
(in-package #:~A)~%~%~
(defun make-thing ()~%  (ad:make-dual 1.0 0.0))~%~%~
(defun other-thing ()~%  (ad:make-dual 2.0 1.0))~%"
                     pkg-name target-name pkg-name)))
      (when (find-package pkg-name)
        (delete-package pkg-name))
      (when (find-package target-name)
        (delete-package target-name))
      (with-temp-file relative content
        (lambda (path)
          (ok (null (find-package pkg-name))
              "user package is not preloaded in parent")
          (ok (null (find-package target-name))
              "nickname target package is not preloaded in parent")
          (lisp-edit-form :file-path path
                          :form-type "defun"
                          :form-name "make-thing"
                          :operation "replace"
                          :content "(defun make-thing ()
  (ad:make-dual 99.0 0.0))")
          (let ((updated (fs-read-file path)))
            (ok (search "99.0" updated))
            (ok (search "other-thing" updated)))
          (ok (null (find-package pkg-name))
              "synthesized user package is cleaned up")
          (ok (null (find-package target-name))
              "synthesized target package is cleaned up"))))))

(deftest lisp-edit-form-parinfer-warning-returned
  (testing "parinfer warning is returned when content is auto-repaired"
    ;; M-4 fix: lisp-edit-form returns parinfer warning as second value
    ;; when closing delimiters are added.
    (with-temp-file "tests/tmp/edit-form-parinfer-warning.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (multiple-value-bind (updated warning)
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "replace"
                            :content "(defun target (x)
  (when x
    (print x")
          (declare (ignore updated))
          (ok (stringp warning)
              "should return a parinfer warning string")
          (ok (search "closing delimiter" warning)
              "warning should mention closing delimiters")
          (ok (search "parinfer" warning)
              "warning should mention parinfer")))))
  (testing "no parinfer warning when content is already balanced"
    (with-temp-file "tests/tmp/edit-form-no-parinfer-warning.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (multiple-value-bind (updated warning)
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "replace"
                            :content "(defun target () :new)")
          (declare (ignore updated))
          (ok (null warning)
              "should not return warning for balanced content")))))
  (testing "dry-run includes parinfer_warning in result hash-table"
    (with-temp-file "tests/tmp/edit-form-parinfer-warning-dry-run.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (let ((result (lisp-edit-form :file-path path
                                      :form-type "defun"
                                      :form-name "target"
                                      :operation "replace"
                                      :content "(defun target (x)
  (list x"
                                      :dry-run t)))
          (ok (hash-table-p result))
          (ok (gethash "parinfer_warning" result)
              "dry-run result should include parinfer_warning key")
          (ok (search "closing delimiter" (gethash "parinfer_warning" result))
              "dry-run warning should mention closing delimiters"))))))

(deftest lisp-edit-form-replace-no-op
  (testing "replace with identical content does not write file"
    (with-temp-file "tests/tmp/edit-form-replace-noop.lisp"
        (format nil "(defun target () :same)~%")
      (lambda (path)
        (let* ((before (fs-read-file path))
               (content "(defun target () :same)")
               (log-stream (make-string-output-stream))
               (returned-values
                 (let ((*log-level* :debug)
                       (*log-stream* log-stream))
                   (multiple-value-list
                    (lisp-edit-form :file-path path
                                    :form-type "defun"
                                    :form-name "target"
                                    :operation "replace"
                                    :content content))))
               (log (get-output-stream-string log-stream)))
          (ok (equal returned-values
                     (list before nil nil nil content nil nil nil nil nil 1 nil))
              "a no-op returns all twelve values with changed-p nil")
          (ok (search "\"event\":\"lisp.edit.form\"" log)
              "the edit event was captured")
          (ok (not (search "\"event\":\"fs.write.open\"" log))
              "a no-op does not invoke the file write")
          (ok (string= before (fs-read-file path))))))))

;;; ============================================================
;;; Schema and handler tests
;;; ============================================================

(deftest lisp-edit-form-schema-avoids-top-level-combinators
  (testing "inputSchema has 4-value operation enum (incl delete), content optional, no old_text/new_text"
    (let* ((descriptor (cl-mcp/src/lisp-edit-form::lisp-edit-form-descriptor))
           (schema (gethash "inputSchema" descriptor)))
      (ok (string= "object" (gethash "type" schema))
          "inputSchema should remain a top-level object schema")
      (ok (null (gethash "oneOf" schema))
          "top-level oneOf should be absent")
      (ok (null (gethash "allOf" schema))
          "top-level allOf should be absent")
      (ok (null (gethash "anyOf" schema))
          "top-level anyOf should be absent")
      (let* ((properties (gethash "properties" schema))
             (operation (gethash "operation" properties))
             (content (gethash "content" properties))
             (required (gethash "required" schema)))
        (ok operation "operation property should exist")
        (ok content "content property should exist")
        ;; operation enum should have exactly 3 values
        (let ((enum (gethash "enum" operation)))
          (ok (= 4 (length enum))
              "operation enum should have exactly 4 values")
          (ok (find "replace" enum :test #'string=))
          (ok (find "insert_before" enum :test #'string=))
          (ok (find "insert_after" enum :test #'string=))
          (ok (find "delete" enum :test #'string=)))
        ;; content should be in required list
        (ok (find "file_path" required :test #'string=)
            "file_path should remain globally required")
        (ok (find "form_type" required :test #'string=)
            "form_type should remain globally required")
        (ok (find "form_name" required :test #'string=)
            "form_name should remain globally required")
        (ok (find "operation" required :test #'string=)
            "operation should remain globally required")
        (ok (not (find "content" required :test #'string=))
            "content should NOT be globally required (optional for delete)")))))

(deftest lisp-edit-form-handler-returns-tool-error
  (testing "handler returns isError for operational errors on new protocol"
    (with-temp-file "tests/tmp/edit-handler-tool-error.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        (let* ((state (cl-mcp/src/state:make-state))
               (_ (setf (cl-mcp/src/state:protocol-version state) "2025-11-25"))
               (handler #'cl-mcp/src/lisp-edit-form::lisp-edit-form-handler)
               (args (cl-mcp/src/tools/helpers:make-ht
                      "file_path" path
                      "form_type" "defun"
                      "form_name" "nonexistent-function"
                      "operation" "replace"
                      "content" "(defun nonexistent-function () nil)")))
          (declare (ignore _))
          (let* ((response (funcall handler state "test-id-1" args))
                 (result-obj (gethash "result" response))
                 (is-error (and result-obj (gethash "isError" result-obj)))
                 (content (and result-obj (gethash "content" result-obj)))
                 (text (and content (> (length content) 0)
                            (gethash "text" (aref content 0)))))
            (ng (gethash "error" response)
                "replace error should not produce rpc error -32603")
            (ok result-obj "response should have result field")
            (ok is-error "result should have isError = true")
            (ok (and text (search "not found" text))
                "error message should mention not found")))))))

(deftest lisp-edit-form-broken-file-gives-guidance
  (testing "editing a file that does not parse names the open form and the next tool"
    (with-temp-file "tests/tmp/edit-form-broken-file.lisp"
        (format nil "(in-package #:cl-user)~%~%(defun probe-a (x)~%  (let ((y (* x 2)))~%    (if (> y 10)~%        (format t \"big\")~%        (format t \"small\")~%    y))~%~%(defun probe-c (x)~%  (list x x x))~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err nil))
          (handler-case
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "probe-c"
                              :operation "replace"
                              :content "(defun probe-c (x) (list x))")
            (file-unparseable-error (e)
              (setf err (princ-to-string e))))
          (ok err "should signal file-unparseable-error")
          (ok (search "unclosed (form starting at line 3: \"(defun probe-a (x)\")" err))
          (ok (search "Likely fix, inferred from indentation:" err))
          (ok (search "line 7:" err))
          (ok (search "Next top-level form probably begins at line 10" err))
          (ok (search "The file itself does not parse, so lisp-edit-form and lisp-patch-form" err))
          (ok (search "cannot locate any form in it." err))
          (ok (search "Run lisp-check-parens with path=" err))
          (ok (search "starting at line 3" err))
          (ok (search "write the whole file back with fs-write-file" err)
              "recovery path must be executable with cl-mcp tools alone")
          (ng (search "use lisp-edit-form (operation" err)
              "must not send the caller back into the tool that just failed")
          (ok (string= before (fs-read-file path)) "file untouched"))))))

(deftest file-unparseable-hook-denies-truncated-reads
  (testing "a valid file larger than the read cap is not classified as unparseable"
    (with-temp-file "tests/tmp/edit-form-large-valid.lisp"
        (format nil "(defun target ()~%  (list 1 2 3 4 5 6 7 8 9 10))~%")
      (lambda (path)
        (let ((cl-mcp/src/fs::*fs-read-max-bytes* 16))
          (ok (null (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                     (pathname path)))
              "a truncated read must keep the overwrite guard in place")))))
  (testing "editing such a file reports the read limit, not a paren diagnosis"
    (with-temp-file "tests/tmp/edit-form-large-valid-2.lisp"
        (format nil "(defun target ()~%  (list 1 2 3 4 5 6 7 8 9 10))~%")
      (lambda (path)
        (let ((cl-mcp/src/fs::*fs-read-max-bytes* 16)
              (err nil))
          (handler-case
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "target"
                              :operation "replace"
                              :content "(defun target () 1)")
            (error (e) (setf err (princ-to-string e))))
          (ok (search "read limit" err)
              "message names the cause instead of guessing at parentheses")
          (ok (null (search "Likely fix" err))))))))

(deftest file-unparseable-hook-requires-delimiter-breakage
  (testing "custom syntax failing the default reader is not unparseable, even with odd parens"
    (with-temp-file "tests/tmp/edit-form-custom-syntax.lisp"
        (format nil "(defun f ()~%  #?[(])~%")
      (lambda (path)
        (ok (null (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                   (pathname path)))
            "the unknown #? macro may consume the ( as data, so the guard must hold"))))
  (testing "a missing ) and an extra ) are delimiter failures no readtable can fix"
    (with-temp-file "tests/tmp/edit-form-missing-close.lisp"
        (format nil "(defun a ()~%  (list 1)~%")
      (lambda (path)
        (ok (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
             (pathname path)))))
    (with-temp-file "tests/tmp/edit-form-extra-close.lisp"
        (format nil "(defun a ()~%  (list 1)))~%")
      (lambda (path)
        (ok (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
             (pathname path))))))
  (testing "the reader-level failure message points at the readtable parameter"
    (with-temp-file "tests/tmp/edit-form-custom-syntax-2.lisp"
        (format nil "(defun greet (name)~%  #?\"Hello ${name}\")~%")
      (lambda (path)
        (let ((err nil))
          (handler-case
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "greet"
                              :operation "replace"
                              :content "(defun greet (name) name)")
            (file-unparseable-error (e)
              (setf err (princ-to-string e))))
          (ok err "without a readtable the file does not parse")
          (ok (search "readtable" err) "message mentions the readtable parameter")
          (ok (null (search "overwriting is allowed" err))
              "must not promise an overwrite that the guard will refuse"))))))

(deftest file-unparseable-hook-opens-for-a-hash-no-readtable-reads
  ;; #< is an error in every standard readtable, so a file holding one and no
  ;; readtable of its own is broken for good -- it was classified as custom
  ;; syntax, and no tool could change it.
  (with-temp-file "tests/tmp/edit-form-hash-angle.lisp"
      (format nil "(defun a () 1)~%(defun b ()~%  (eq nil #<ledger>))~%")
    (lambda (path)
      (multiple-value-bind (unparseable why)
          (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p (pathname path))
        (ok unparseable)
        (ok (eq :unreadable-dispatch why)))
      (let ((err (handler-case (progn (lisp-edit-form :file-path path
                                                      :form-type "defun"
                                                      :form-name "a"
                                                      :operation "delete")
                                      nil)
                   (error (e) (princ-to-string e)))))
        (ok (search "#< at line 3, column 11" err) err)
        (ok (search "allow_unparseable_overwrite=true" err))
        (ok (null (search "keeps refusing" err)))
        (ok (null (search "specify the 'readtable' parameter" err))
            "no advice the next sentence takes back"))))
  (testing "#? is still custom syntax, and an in-readtable keeps the guard"
    (dolist (text (list (format nil "(defun a ()~%  #?\"x\")~%")
                        (format nil "(named-readtables:in-readtable :standard)~%(eq nil #<x>)~%")))
      (with-temp-file "tests/tmp/edit-form-hash-angle-2.lisp" text
        (lambda (path)
          (ok (null (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                     (pathname path)))
              text))))))

(deftest file-unparseable-message-for-open-block-comment
  (testing "a file ending inside #| gets closing guidance, not a reference to a likely fix"
    (with-temp-file "tests/tmp/edit-form-open-block-comment.lisp"
        (format nil "(defun target () 1)~%#| never closed~%")
      (lambda (path)
        (let ((err nil))
          (handler-case
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "nonexistent"
                              :operation "replace"
                              :content "(defun nonexistent () 1)")
            (file-unparseable-error (e)
              (setf err (princ-to-string e))))
          (ok err "the open comment makes the file unparseable")
          (ok (search "Close it with |#" err))
          (ok (search "apply the change described above" err))
          (ok (null (search "Likely fix" err)) "no likely fix exists for a comment problem")
          (ok (search "offset=1, limit=1" err)
              "no likely fix, so the offset falls back to the opener's line")
          (ok (search "allow_unparseable_overwrite=true" err)
              "an open comment is a delimiter failure, so the recovery path applies"))))))

(deftest file-unparseable-after-in-readtable-switch
  ;; After (in-readtable ...) the CST parser reads with the standard CL reader
  ;; and swallows read errors, returning the nodes it has. That path only
  ;; exists when named-readtables is loaded and the readtable resolves.
  (if (and (%try-load "named-readtables")
           (cl-mcp/src/cst::%try-switch-readtable :standard))
      (progn
        (testing "a form broken after an in-readtable switch still counts as unparseable"
          (with-temp-file "tests/tmp/edit-form-in-readtable-broken.lisp"
              (format nil "(in-readtable :standard)~%(defun a () 1)~%(defun b ()~%  (list 1)~%")
            (lambda (path)
              (ok (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                   (pathname path))
                  "the swallowed read error must make the hook return T")
              (let ((err nil))
                (handler-case
                    (lisp-edit-form :file-path path
                                    :form-type "defun"
                                    :form-name "b"
                                    :operation "replace"
                                    :content "(defun b () 2)")
                  (file-unparseable-error (e)
                    (setf err (princ-to-string e))))
                (ok err "editing the broken form signals file-unparseable-error, not not-found")
                (ok (search "write the whole file back with fs-write-file" err)
                    "recovery path is present")))))
        (testing "a stray ) after the switch is classified structurally, not by reader wording"
          (with-temp-file "tests/tmp/edit-form-in-readtable-stray.lisp"
              (format nil "(in-readtable :standard)~%(defun a () 1))~%(defun b () 2)~%")
            (lambda (path)
              (ok (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                   (pathname path))
                  "the stray ) is a delimiter failure"))))
        (testing "a stray ) behind a line or block comment is still recognised"
          (with-temp-file "tests/tmp/edit-form-in-readtable-stray-comment.lisp"
              (format nil "(in-readtable :standard)~%(defun a () 1)~%;; note~%)~%(defun b () 2)~%")
            (lambda (path)
              (ok (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                   (pathname path))
                  "line comment before the stray )")))
          (with-temp-file "tests/tmp/edit-form-in-readtable-stray-block.lisp"
              (format nil "(in-readtable :standard)~%(defun a () 1)~%#| x #| y |# |# )~%")
            (lambda (path)
              (ok (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                   (pathname path))
                  "nested block comment before the stray )"))))
        (testing "an unterminated #| comment after the switch is a delimiter failure"
          (with-temp-file "tests/tmp/edit-form-in-readtable-open-block.lisp"
              (format nil "(in-readtable :standard)~%(defun a () 1)~%~
                           #| never closed~%(defun b () 2)~%")
            (lambda (path)
              (ok (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                   (pathname path))
                  "EOF inside a block comment must not look like a clean end of file"))))
        (testing "a readtable that redefines ) is left to interpret it itself"
          ;; Bracket-list syntax: [ and ] read lists, ) is a plain constituent.
          (let ((rt (funcall (find-symbol "MAKE-READTABLE" "NAMED-READTABLES")
                             :cl-mcp-test-bracket-lists :merge '(:standard))))
            (set-macro-character #\[ (get-macro-character #\( ) nil rt)
            (set-macro-character #\] (get-macro-character #\) ) nil rt)
            (set-syntax-from-char #\) #\a rt)
            (unwind-protect
                 (with-temp-file "tests/tmp/edit-form-bracket-readtable.lisp"
                     (format nil "(in-readtable :cl-mcp-test-bracket-lists)~%~
                                  [defun a [] 1]~%)foo~%")
                   (lambda (path)
                     (ok (null (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                                (pathname path)))
                         ")foo is a symbol under this readtable, not a stray paren")))
              (funcall (find-symbol "UNREGISTER-READTABLE" "NAMED-READTABLES")
                       :cl-mcp-test-bracket-lists))))
        (testing "a readtable that redefines ; keeps its own reading of it"
          ;; ; reads the following form (like quote), so ;(defun ...) is a defun.
          (let ((rt (funcall (find-symbol "MAKE-READTABLE" "NAMED-READTABLES")
                             :cl-mcp-test-semicolon-reads :merge '(:standard))))
            (set-macro-character #\; (lambda (s c) (declare (ignore c)) (read s t nil t))
                                 nil rt)
            (unwind-protect
                 (with-temp-file "tests/tmp/edit-form-semicolon-readtable.lisp"
                     (format nil "(in-readtable :cl-mcp-test-semicolon-reads)~%~
                                  ;(defun target () 1)~%")
                   (lambda (path)
                     (ok (null (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                                (pathname path))))
                     (lisp-edit-form :file-path path
                                     :form-type "defun"
                                     :form-name "target"
                                     :operation "replace"
                                     :content "(defun target () 2)")
                     (ok (search "(defun target () 2)" (fs-read-file path))
                         "the form behind the redefined ; was located and replaced")))
              (funcall (find-symbol "UNREGISTER-READTABLE" "NAMED-READTABLES")
                       :cl-mcp-test-semicolon-reads))))
        (testing "a readtable that makes Newline a macro character keeps its forms"
          ;; Each newline reads as the keyword :nl, so it must reach READ.
          (let ((rt (funcall (find-symbol "MAKE-READTABLE" "NAMED-READTABLES")
                             :cl-mcp-test-newline-macro :merge '(:standard))))
            (set-macro-character #\Newline (lambda (s c) (declare (ignore s c)) :nl) nil rt)
            (unwind-protect
                 (with-temp-file "tests/tmp/edit-form-newline-readtable.lisp"
                     ;; The newline ending the ; comment must reach the macro too.
                     (format nil "(in-readtable :cl-mcp-test-newline-macro)~%~
                                  (defun a () 1) ; trailing comment~%")
                   (lambda (path)
                     (let* ((nodes (cl-mcp/src/cst:parse-top-level-forms
                                    (fs-read-file path) :source-path (pathname path)))
                            (newline-forms (count :nl nodes
                                                  :key #'cl-mcp/src/cst:cst-node-value)))
                       ;; The newline right after the in-readtable form is
                       ;; consumed by Eclector's READ before the switch; the
                       ;; one after the defun reaches the CL-reader pass and
                       ;; must be handed to the macro (0 would mean discarded).
                       (ok (= newline-forms 1)
                           "the newline after the switch was read by the macro"))))
              (funcall (find-symbol "UNREGISTER-READTABLE" "NAMED-READTABLES")
                       :cl-mcp-test-newline-macro))))
        (testing "a stray ) reached through a zero-value Newline macro is still classified"
          ;; Newline reads as nothing, so READ itself runs into the ) and the
          ;; structural peek never sees it; the native error is normalised.
          (let ((rt (funcall (find-symbol "MAKE-READTABLE" "NAMED-READTABLES")
                             :cl-mcp-test-newline-void :merge '(:standard))))
            (set-macro-character #\Newline (lambda (s c) (declare (ignore s c)) (values))
                                 nil rt)
            (unwind-protect
                 (with-temp-file "tests/tmp/edit-form-newline-void-stray.lisp"
                     (format nil "(in-readtable :cl-mcp-test-newline-void)~%(defun a () 1)~%)~%")
                   (lambda (path)
                     (ok (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                          (pathname path))
                         "the stray ) behind the void macro counts as a delimiter failure")))
              (funcall (find-symbol "UNREGISTER-READTABLE" "NAMED-READTABLES")
                       :cl-mcp-test-newline-void))))
        (testing "a macro that consumes a balanced ) and then fails is not a stray paren"
          ;; #S(...) with an unknown structure reads its balanced list and then
          ;; signals; the stream stops right after ), which must not be
          ;; mistaken for an unmatched close.
          (with-temp-file "tests/tmp/edit-form-in-readtable-struct.lisp"
              (format nil "(in-readtable :standard)~%(defun a () 1)~%~
                           #S(cl-mcp-no-such-struct-xyz :a 1)~%")
            (lambda (path)
              (ok (null (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                         (pathname path)))
                  "a reader error after a balanced ) is not a delimiter failure"))))
        (testing "a stray ) behind a value-less macro that swallowed a ( is still classified"
          ;; #[ ... ] is a custom comment that returns no values; the ( it
          ;; contains must not make the following stray ) look balanced.
          (let ((rt (funcall (find-symbol "MAKE-READTABLE" "NAMED-READTABLES")
                             :cl-mcp-test-bracket-comment :merge '(:standard))))
            (set-dispatch-macro-character
             #\# #\[
             (lambda (s c n)
               (declare (ignore c n))
               (loop for ch = (read-char s nil nil)
                     until (or (null ch) (char= ch #\])))
               (values))
             rt)
            (unwind-protect
                 (with-temp-file "tests/tmp/edit-form-bracket-comment-stray.lisp"
                     (format nil "(in-readtable :cl-mcp-test-bracket-comment)~%~
                                  (defun a () 1)~%#[ignored (]~%)~%")
                   (lambda (path)
                     (ok (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                          (pathname path))
                         "the readtable itself reads nothing before the ), so it is stray")))
              (funcall (find-symbol "UNREGISTER-READTABLE" "NAMED-READTABLES")
                       :cl-mcp-test-bracket-comment))))
        (testing "a form before the breakage can still be edited"
          (with-temp-file "tests/tmp/edit-form-in-readtable-broken-2.lisp"
              (format nil "(in-readtable :standard)~%(defun a () 1)~%(defun b ()~%  (list 1)~%")
            (lambda (path)
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "a"
                              :operation "replace"
                              :content "(defun a () 2)")
              (ok (search "(defun a () 2)" (fs-read-file path)))))))
      (skip "named-readtables not available; in-readtable switch path not exercised")))

(deftest file-unparseable-message-outside-project-root-promises-no-overwrite
  (testing "a recoverable file the project root does not contain gets no fs-write-file path"
    (let* ((root (system-source-directory :cl-mcp))
           (narrow (merge-pathnames* "tests/tmp/narrow-root/" root))
           (outside (merge-pathnames* "tests/tmp/outside-broken.lisp" root))
           (text (format nil "(defun a ()~%  (list 1)~%")))
      (ensure-directories-exist narrow)
      (with-open-file (out outside :direction :output :if-exists :supersede)
        (write-string text out))
      (unwind-protect
           (let* ((cl-mcp/src/project-root:*project-root* narrow)
                  (cause (handler-case
                             (progn (cl-mcp/src/cst:parse-top-level-forms text) nil)
                           (error (e) e)))
                  (message (file-unparseable-message
                            (make-file-unparseable-condition (truename outside) text cause))))
             (ok cause "the fixture must fail to parse")
             (ok (search "outside the project root" message))
             (ok (search "fix it outside cl-mcp" message))
             (ng (search "fs-write-file (path=" message)
                 "no overwrite instruction for a path fs-write-file would reject")
             (ok (search "unclosed (form starting at line 1" message)
                 "the diagnosis itself is still given"))
        (ignore-errors (delete-file outside)))))
  (testing "the same file under the project root keeps the recovery path"
    (let* ((root (system-source-directory :cl-mcp))
           (inside (merge-pathnames* "tests/tmp/inside-broken.lisp" root))
           (text (format nil "(defun a ()~%  (list 1)~%")))
      (with-open-file (out inside :direction :output :if-exists :supersede)
        (write-string text out))
      (unwind-protect
           (let* ((cl-mcp/src/project-root:*project-root* root)
                  (cause (handler-case
                             (progn (cl-mcp/src/cst:parse-top-level-forms text) nil)
                           (error (e) e)))
                  (message (file-unparseable-message
                            (make-file-unparseable-condition (truename inside) text cause))))
             (ok (search "fs-write-file (path=\"tests/tmp/inside-broken.lisp\"" message))
             (ng (search "outside the project root" message)))
        (ignore-errors (delete-file inside))))))

(deftest lisp-edit-form-old-protocol-error-returns-rpc-error
  (testing "old protocol errors return -32603 rpc-error, not isError"
    (with-temp-file "tests/tmp/edit-old-proto.lisp"
        (format nil "(defun target (x)~%  (+ x 1))~%")
      (lambda (path)
        ;; Test with nil protocol version (no initialize handshake)
        (let ((state (cl-mcp/src/state:make-state))
               (handler #'cl-mcp/src/lisp-edit-form::lisp-edit-form-handler)
               (args (cl-mcp/src/tools/helpers:make-ht
                      "file_path" path
                      "form_type" "defun"
                      "form_name" "nonexistent"
                      "operation" "replace"
                      "content" "(defun nonexistent () nil)")))
          ;; nil protocol → should get rpc error -32603
          (let* ((response (funcall handler state "test-nil-proto" args))
                 (err (gethash "error" response)))
            (ok err "nil protocol should produce rpc error")
            (ok (eql -32603 (gethash "code" err))
                "error code should be -32603 for nil protocol")))
        ;; Test with old protocol version
        (let* ((state (cl-mcp/src/state:make-state))
               (_ (setf (cl-mcp/src/state:protocol-version state) "2024-11-05"))
               (handler #'cl-mcp/src/lisp-edit-form::lisp-edit-form-handler)
               (args (cl-mcp/src/tools/helpers:make-ht
                      "file_path" path
                      "form_type" "defun"
                      "form_name" "nonexistent"
                      "operation" "replace"
                      "content" "(defun nonexistent () nil)")))
          (declare (ignore _))
          ;; old protocol → should get rpc error -32603
          (let* ((response (funcall handler state "test-old-proto" args))
                 (err (gethash "error" response)))
            (ok err "old protocol should produce rpc error")
            (ok (eql -32603 (gethash "code" err))
                "error code should be -32603 for old protocol")))))))

(deftest lisp-edit-form-dry-run-carries-preview-form
  (testing "dry-run result exposes the edited form separately from the whole file"
    (with-temp-file "tests/tmp/edit-form-dry-run-preview-form.lisp"
        "(defun keep () :keep)

(defun target () :old)
"
      (lambda (path)
        (let ((before (fs-read-file path))
              (replaced (lisp-edit-form :file-path path
                                        :form-type "defun"
                                        :form-name "target"
                                        :operation "replace"
                                        :content "(defun target () :new)"
                                        :dry-run t))
              (deleted (lisp-edit-form :file-path path
                                       :form-type "defun"
                                       :form-name "target"
                                       :operation "delete"
                                       :dry-run t))
              (inserted (lisp-edit-form :file-path path
                                        :form-type "defun"
                                        :form-name "target"
                                        :operation "insert_after"
                                        :content "(defun added () :added)"
                                        :dry-run t)))
          (ok (string= "(defun target () :new)" (gethash "preview_form" replaced))
              "replace preview_form is the new form only")
          (ok (string= "(form removed)" (gethash "preview_form" deleted))
              "delete preview_form is a marker, not the file")
          (ok (string= "(defun added () :added)" (gethash "preview_form" inserted))
              "insert_after preview_form is the inserted form only")
          (ok (equal "(defun target () :new)" (gethash "validated_content" replaced)))
          (ok (equal "(defun added () :added)" (gethash "validated_content" inserted)))
          (ok (not (nth-value 1 (gethash "validated_content" deleted))))
          (ok (search "(defun keep" (gethash "preview" replaced))
              "preview still holds the whole updated file (replace)")
          (ok (search "(defun keep" (gethash "preview" deleted))
              "preview still holds the whole updated file (delete)")
          (ok (string= before (fs-read-file path))
              "dry-run writes nothing to disk"))))))

(defun %check-preview-summary (preview changed inserted replaced deleted delta)
  "Verify the Lisp API's counts and the correspondence with its existing flag."
  (let ((summary (gethash "summary" preview)))
    (ok (hash-table-p summary))
    (when summary
      (ok (nth-value 1 (gethash "would_change" summary)))
      (ok (eq changed (gethash "would_change" summary)))
      (ok (eq changed (gethash "would_change" preview)))
      (ok (eql inserted (gethash "inserted_forms" summary)))
      (ok (eql replaced (gethash "replaced_forms" summary)))
      (ok (eql deleted (gethash "deleted_forms" summary)))
      (ok (eql delta (gethash "line_delta" summary))))))

(deftest lisp-edit-form-dry-run-summarizes-each-operation
  (let* ((form "(defun anchor (x) x)")
         (source (format nil "~A~%" form)))
    (with-temp-file "tests/tmp/edit-preview-operations.lisp" source
      (lambda (path)
        (flet ((preview (op &optional content)
                 (let* ((p (lisp-edit-form :file-path path :form-type "defun" :form-name "anchor"
                                           :operation op :content content :dry-run t))
                        (target (gethash "target" p)))
                   (ok (equal form (gethash "original" p)))
                   (ok (equal "(defun anchor (x))" (gethash "matched_signature" p)))
                   (ok (hash-table-p target))
                   (when target
                     (ok (equal path (gethash "file_path" target)))
                     (ok (equal "defun" (gethash "form_type" target)))
                     (ok (equal "anchor" (gethash "form_name" target)))
                     (ok (equal op (gethash "operation" target)))
                     (ok (eql 1 (gethash "line" target)))
                     (ok (eql 0 (gethash "start" target)))
                     (ok (eql (length form) (gethash "end" target))))
                   (ok (string= source (fs-read-file path)))
                   p)))
          (let* ((new (format nil "(defun anchor (x)~%  (1+ x))"))
                 (replace (preview "replace" new))
                 (before (preview "insert_before" "(defun a () 1)"))
                 (after (preview "insert_after" (format nil "(defun a () 1)~%(defun b () 2)")))
                 (delete (preview "delete"))
                 (noop (preview "replace" form)))
            (%check-preview-summary replace t 0 1 0 1)
            (%check-preview-summary before t 1 0 0 2)
            (%check-preview-summary after t 2 0 0 3)
            (%check-preview-summary delete t 0 0 1 -1)
            (%check-preview-summary noop nil 0 0 0 0)
            (ok (equal source (gethash "preview" noop)))
            (ok (equal "" (gethash "diff" noop)))
            (ok (equal (format nil "@@ -1,1 +1,2 @@~%-~A~%+(defun anchor (x)~%+  (1+ x))~%" form)
                       (gethash "diff" replace)))
            (ok (equal (format nil "@@ -0,0 +1,2 @@~%+(defun a () 1)~%+~%")
                       (gethash "diff" before)))
            (ok (equal (format nil "@@ -1,0 +2,3 @@~%+~%+(defun a () 1)~%+(defun b () 2)~%")
                       (gethash "diff" after)))
            (ok (equal (format nil "@@ -1,1 +0,0 @@~%-~A~%" form) (gethash "diff" delete)))
            (ok (equal 2 (gethash "forms" after)))
            (ok (equal new (gethash "preview_form" replace)))
            (ok (equal (gethash "preview" replace)
                       (lisp-edit-form :file-path path :form-type "defun" :form-name "anchor"
                                       :operation "replace" :content new)))))))))

(deftest lisp-edit-form-dry-run-identifies-the-matched-definition
  (let* ((method (format nil "(defmethod draw :after~%    ((s picture) stream)~%  :old)"))
         (second "(defun repeated (y) :second)")
         (source (format nil "(defmethod draw ((s picture) stream) :primary)~%~A~%~
                             (defun repeated (x) :first) ~A~%~
                             #-sbcl (defun portable (z) z)~%" method second)))
    (with-temp-file "tests/tmp/edit-preview-signature.lisp" source
      (lambda (path)
        (flet ((check (type selector original signature line &optional readtable)
                 (let* ((r (lisp-edit-form :file-path path :form-type type :form-name selector
                                           :operation "delete" :dry-run t :readtable readtable))
                        (target (gethash "target" r)))
                   (ok (equal original (gethash "original" r)))
                   (ok (equal signature (gethash "matched_signature" r)))
                   (ok (hash-table-p target))
                   (when target
                     (ok (equal selector (gethash "form_name" target)))
                     (ok (eql line (gethash "line" target)))
                     (ok (eql (search original source) (gethash "start" target)))
                     (ok (equal original (subseq source (gethash "start" target)
                                                (gethash "end" target))))))))
          (dolist (table '(nil :standard))
            (check "defmethod" "draw :after" method
                   "(defmethod draw :after ((s picture) stream))" 2 table)
            (check "defun" "repeated[1]" second "(defun repeated (y))" 5 table))
          (check "defun" "#-sbcl portable" "#-sbcl (defun portable (z) z)"
                 "#-sbcl (defun portable (z))" 6)
          (ok (equal source (fs-read-file path))))))))

(deftest lisp-edit-form-dry-run-counts-the-final-splice
  (let* ((crlf (format nil "~C~%" #\Return))
         (source (format nil "(defun a () 1)~A(defun b () 2)~A(defun c () 3)~A" crlf crlf crlf)))
    (with-temp-file "tests/tmp/edit-preview-splice.lisp" source
      (lambda (path)
        (flet ((preview (op content &optional normalize)
                 (lisp-edit-form :file-path path :form-type "defun" :form-name "b"
                                 :operation op :content content :dry-run t
                                 :normalize-blank-lines normalize)))
          (let ((repair (preview "replace" (format nil "(defun b ()~%  4")))
                (normalized (preview "replace" "(defun b () 4)" t))
                (noop (preview "replace" "(defun b () 2" t))
                (comment (preview "insert_after" ";; just a note"))
                (block (preview "insert_before"
                                (format nil "#-sbcl (defun z () 0)~%(defun y () -1)"))))
            (%check-preview-summary repair t 0 1 0 1)
            (%check-preview-summary normalized t 0 1 0 2)
            (%check-preview-summary noop nil 0 0 0 0)
            (%check-preview-summary comment t 0 0 0 1)
            (%check-preview-summary block t 2 0 0 2)
            (ok (gethash "parinfer_warning" repair))
            (ok (search "+  4)" (gethash "diff" repair)))
            (ok (equal "" (gethash "diff" noop)))
            (ok (equal source (fs-read-file path))))))))
  (with-temp-file "tests/tmp/edit-preview-no-final-newline.lisp" "(defun b () 2)"
    (lambda (path)
      (let ((p (lisp-edit-form :file-path path :form-type "defun" :form-name "b"
                               :operation "delete" :dry-run t)))
        (%check-preview-summary p t 0 0 1 -1)
        (ok (search "\\ No newline at end of file" (gethash "diff" p)))))))

(deftest lisp-edit-form-dry-run-bounds-the-diff
  (let* ((payload (make-string 5000 :initial-element #\x))
         (old (format nil "(defun large (value) (list :old value \"~A\"))" payload))
         (new (format nil "(defun large (value) (list :new value \"~A\"))" payload))
         (source (format nil "(defun unrelated () nil)~%~A~%" old)))
    (with-temp-file "tests/tmp/edit-preview-bounds.lisp" source
      (lambda (path)
        (let* ((p (lisp-edit-form :file-path path :form-type "defun" :form-name "large"
                                  :operation "replace" :content new :dry-run t))
               (diff (gethash "diff" p)))
          (ok (equal "(defun large (value))" (gethash "matched_signature" p)))
          (ok (equal old (gethash "original" p)))
          (ok (search new (gethash "preview" p)))
          (ok (equal new (gethash "preview_form" p)))
          (ok (and (stringp diff) (<= (length diff) 2048)))
          (ok (search "truncated" diff))
          (ok (search "-(defun large (value) (list :old" diff))
          (ok (search "+(defun large (value) (list :new" diff))
          (ng (search "unrelated" diff))
          (ok (equal source (fs-read-file path))))))))

(deftest lisp-edit-form-diff-stays-at-the-selected-copy
  (let* ((form "(defun f () 1)")
         (source (format nil "~A~%~A~%~A~%" form form form)))
    (with-temp-file "tests/tmp/edit-preview-duplicates.lisp" source
      (lambda (path)
        (dotimes (index 3)
          (let ((name (format nil "f[~D]" index)))
            (flet ((diff (op)
                     (let* ((p (lisp-edit-form :file-path path :form-type "defun" :form-name name
                                               :operation op :content form :dry-run t))
                            (target (gethash "target" p)))
                       (ok (eql (1+ index) (gethash "line" target)))
                       (gethash "diff" p))))
              (ok (equal (format nil "@@ -~D,1 +~D,0 @@~%-~A~%" (1+ index) index form)
                         (diff "delete")))
              (ok (equal (format nil "@@ -~D,0 +~D,1 @@~%+~A~%" index (1+ index) form)
                         (diff "insert_before")))
              (ok (equal (format nil "@@ -~D,0 +~D,1 @@~%+~A~%" (1+ index) (+ 2 index) form)
                         (diff "insert_after"))))))
        (ok (equal source (fs-read-file path)))))))

(deftest lisp-edit-form-diff-shows-late-edits-on-long-lines
  (let* ((padding (make-string 5000 :initial-element #\x))
         (old (format nil "(defun f () (list \"~A\" :old))" padding))
         (new (format nil "(defun f () (list \"~A\" :new))" padding)))
    (with-temp-file "tests/tmp/edit-preview-long-prefix.lisp" old
      (lambda (path)
        (let* ((p (lisp-edit-form :file-path path :form-type "defun" :form-name "f"
                                  :operation "replace" :content new :dry-run t))
               (diff (gethash "diff" p)))
          (ok (search ":old" diff))
          (ok (search ":new" diff))
          (ok (search "truncated" diff))
          (ok (<= (length diff) 2048))
          (ok (equal old (fs-read-file path))))))))

(deftest lisp-edit-form-bounds-signatures-without-shortening-the-target
  (let* ((name (make-string 1500 :initial-element #\v))
         (form (format nil "(defun f (#:~A) :body)" name)))
    (with-temp-file "tests/tmp/edit-preview-signature-size.lisp" form
      (lambda (path)
        (dolist (table '(nil :standard))
          (let* ((p (lisp-edit-form :file-path path :form-type "defun" :form-name "f"
                                    :operation "delete" :readtable table :dry-run t))
                 (signature (gethash "matched_signature" p)))
            (ok (<= (length signature) 512))
            (ok (search "truncated" signature))
            ;; A bounded printer may stop before it knows the total length.
            (ng (search "total chars" signature))
            (ng (search ":body" signature))
            (ok (equal form (gethash "original" p)))
            (ok (= (length form) (gethash "end" (gethash "target" p))))))))))

(deftest lisp-edit-form-matches-signature-parts-to-the-read-form
  (with-temp-file "tests/tmp/edit-preview-signature-parts.lisp"
      (format nil "(defmethod draw :after . (((s circle)) nil))~%~
                   (defmethod paint . (:before ((s square)) :body))~%~
                   (defun f . ((x) x))~%~
                   (defun . (g (y) y))~%~
                   (defun #+(or) ignored h (z) z)~%")
    (lambda (path)
      (flet ((check (type selector signature)
               (let ((p (lisp-edit-form :file-path path :form-type type :form-name selector
                                        :operation "delete" :dry-run t)))
                 (ok (equal signature (gethash "matched_signature" p))))))
        ;; A dotted tail and a skipped name both have their own source ranges.
        ;; Only the name and lambda list of the actual definition belong here.
        (check "defmethod" "draw" "(defmethod draw :after ((s circle)))")
        (check "defmethod" "paint" "(defmethod paint :before ((s square)))")
        (check "defun" "f" "(defun f (x))")
        (check "defun" "g" "(defun g (y))")
        (check "defun" "h" "(defun h (z))")))))

(deftest lisp-edit-form-shows-the-diff-when-a-preview-is-shortened
  (flet ((body (arg)
           (with-output-to-string (out)
             (format out "(defun target (x y)~%")
             (dotimes (i 401)
               (format out "  (step-~D ~A)~%" i (if (= i 390) arg "x")))
             (write-string "  y)" out))))
    (let ((old (body "x"))
          (new (body "y"))
          (short "(defun target (x y) x)"))
      (dolist (case (list (list old new t) (list old short t) (list short new t)
                          (list old old nil) (list short "(defun target (x y) y)" nil)))
        (destructuring-bind (original replacement show-diff) case
          (with-temp-file "tests/tmp/edit-preview-text-diff.lisp"
              (format nil "~A~%(defun unrelated () t)~%" original)
            (lambda (path)
              (let* ((args (make-ht "file_path" path "form_type" "defun" "form_name" "target"
                                    "operation" "replace" "content" replacement "dry_run" t))
                     (reply (cl-mcp/src/lisp-edit-form::lisp-edit-form-handler
                             (cl-mcp/src/state:make-state) 59 args))
                     (p (gethash "result" reply))
                     (text (gethash "text" (aref (gethash "content" p) 0))))
                (if show-diff
                    (ok (search (gethash "diff" p) text))
                    (ng (search "--- diff ---" text)))
                (when (and (eq original old) (eq replacement new))
                  (ok (search "-  (step-390 x)" text))
                  (ok (search "+  (step-390 y)" text)))
                (ng (search "unrelated" text))
                (ok (equal replacement (gethash "preview_form" p)))
                (ok (equal original (gethash "original" p)))))))))))

(deftest lisp-edit-form-dry-run-summary-excludes-whole-file
  (testing "dry-run replace summary shows the edited form, not the updated file"
    (with-temp-file "tests/tmp/edit-form-dry-run-large.lisp"
        (large-file-source 500)
      (lambda (path)
        (let* ((before (fs-read-file path))
               (state (cl-mcp/src/state:make-state))
               (handler #'cl-mcp/src/lisp-edit-form::lisp-edit-form-handler)
               (args (cl-mcp/src/tools/helpers:make-ht
                      "file_path" path
                      "form_type" "defun"
                      "form_name" "target"
                      "operation" "replace"
                      "content" "(defun target () :new)"
                      "dry_run" t))
               (response (funcall handler state "dry-run-large" args))
               (result-obj (gethash "result" response))
               (text (gethash "text" (aref (gethash "content" result-obj) 0))))
          (ok (> (length before) 20000)
              "fixture file is large enough to make inlining obvious")
          (ok (search ":new" text)
              "summary shows the edited form")
          (ok (search "(defun target () :old)" text)
              "summary still shows the original form")
          (ok (null (search "filler-499" text))
              "summary does not inline the rest of the file")
          (ok (< (length text) 2000)
              "summary stays bounded regardless of file size")
          (ok (search "filler-499" (gethash "preview" result-obj))
              "sibling preview field still carries the whole updated file")
          (ok (string= "(defun target () :new)" (gethash "preview_form" result-obj))
              "sibling preview_form field carries the edited form")
          (ok (string= before (fs-read-file path))
              "dry-run writes nothing to disk"))))))

(deftest lisp-edit-form-dry-run-delete-summary-excludes-whole-file
  (testing "dry-run delete summary reports the removal without inlining the file"
    (with-temp-file "tests/tmp/edit-form-dry-run-delete-large.lisp"
        (large-file-source 500)
      (lambda (path)
        (let* ((before (fs-read-file path))
               (state (cl-mcp/src/state:make-state))
               (handler #'cl-mcp/src/lisp-edit-form::lisp-edit-form-handler)
               ;; No content argument: delete must work without one.
               (args (cl-mcp/src/tools/helpers:make-ht
                      "file_path" path
                      "form_type" "defun"
                      "form_name" "target"
                      "operation" "delete"
                      "dry_run" t))
               (response (funcall handler state "dry-run-delete-large" args))
               (result-obj (gethash "result" response))
               (text (gethash "text" (aref (gethash "content" result-obj) 0))))
          (ng (gethash "error" response)
              "delete dry-run without content is not an error")
          (ok (search "Dry-run delete" text)
              "summary names the delete operation")
          (ok (search "(form removed)" text)
              "summary marks the form as removed")
          (ok (search "(defun target () :old)" text)
              "summary still shows the form being deleted")
          (ok (null (search "filler-499" text))
              "summary does not inline the rest of the file")
          (ok (< (length text) 2000)
              "summary stays bounded regardless of file size")
          (ok (search "filler-499" (gethash "preview" result-obj))
              "sibling preview field still carries the whole updated file")
          (ok (null (search "(defun target" (gethash "preview" result-obj)))
              "sibling preview field reflects the deletion")
          (ok (string= before (fs-read-file path))
              "dry-run writes nothing to disk"))))))

(deftest lisp-edit-form-warning-distinguishes-added-and-dropped
  (testing "extra closing parens are reported as dropped, never as a negative count"
    (with-temp-file "tests/tmp/edit-form-dropped.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (multiple-value-bind (updated warning changed-p fixes)
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "replace"
                            :content (format nil "(defun target (x)~%  (let ((y 1))~%    (+ x y))))"))
          (declare (ignore updated changed-p))
          (ok (search "1 extra closing delimiter dropped by parinfer" warning))
          (ng (search "-1" warning))
          (ok (= (length fixes) 1))
          (ok (= (getf (first fixes) :line) 3))
          (ok (= (getf (first fixes) :delta) -1)))))))

(deftest lisp-edit-form-warning-counts-gross-edits
  (testing "a relocated ) reports one added and one dropped, not a net zero"
    (with-temp-file "tests/tmp/edit-form-relocated.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (multiple-value-bind (updated warning)
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "replace"
                            :content ")(defun target () 1")
          (declare (ignore updated))
          (ok (search "1 closing delimiter added by parinfer" warning))
          (ok (search "1 extra closing delimiter dropped by parinfer" warning))
          (ng (search "content repaired by parinfer" warning)))))))

(deftest lisp-edit-form-repair-ignores-parens-in-multiple-escape
  (testing "a ( inside a |...| symbol is not counted, so the repair adds exactly one )"
    (with-temp-file "tests/tmp/edit-form-multiple-escape.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (multiple-value-bind (updated warning)
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "replace"
                            :content (format nil "(defun target ()~%  (list '|a(b| 1)"))
          (declare (ignore updated))
          (ok (search "1 closing delimiter added by parinfer" warning))
          (ok (search "(list '|a(b| 1))" (fs-read-file path))
              "one ) was added after the form, the symbol untouched"))))))

(deftest lisp-edit-form-warning-added-wording
  (testing "missing closing parens are reported as added"
    (with-temp-file "tests/tmp/edit-form-added.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (multiple-value-bind (updated warning changed-p fixes)
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "replace"
                            :content (format nil "(defun target (x)~%  (let ((y 1)~%    (+ x y)))"))
          (declare (ignore updated changed-p))
          (ok (search "1 closing delimiter added by parinfer" warning))
          (ok (= (getf (first fixes) :line) 2))
          (ok (search "(let ((y 1))" (fs-read-file path))
              "the binding list was closed on line 2, not at the end"))))))

(deftest lisp-edit-form-refuses-stray-bracket
  (testing "content with ] where ) was meant is rejected and nothing is written"
    (with-temp-file "tests/tmp/edit-form-stray-bracket.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err nil))
          (handler-case
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "target"
                              :operation "replace"
                              :content (format nil "(defun target (x)~%  (let ((y 1]~%    (+ x y)))"))
            (cl-mcp/src/lisp-edit-form::content-unrepairable-error (e)
              (setf err (princ-to-string e))))
          (ok err "should signal content-unrepairable-error")
          (ok (search "Unbalanced parentheses in content: expected \")\" but found \"]\" at line 2, column 13." err))
          (ok (search "replace it with \")\"." err))
          (ok (string= before (fs-read-file path)) "file untouched"))))))

(deftest lisp-edit-form-repairs-content-with-bracket-symbols
  (testing "an unmatched [ that may be a symbol character does not block the repair"
    (with-temp-file "tests/tmp/edit-form-bracket-symbol-repair.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (multiple-value-bind (updated warning)
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "replace"
                            :content (format nil "(defun target (x)~%  (list a[b x)"))
          (declare (ignore updated))
          (ok (search "closing delimiter" warning)
              "the missing ) is added by parinfer as on main")
          (ok (search "(list a[b x))" (fs-read-file path))
              "a[b is left alone and the form is closed")))))
  (testing "an unmatched [ opener with no other breakage is not refused either"
    (with-temp-file "tests/tmp/edit-form-bracket-opener-repair.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (multiple-value-bind (updated warning)
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "replace"
                            :content (format nil "(defun target (x)~%  (foo [bar x"))
          (declare (ignore updated))
          (ok (search "(foo [bar x))" (fs-read-file path)))
          (ok (search (format nil "2 closing delimiters added by parinfer. If the \"[\" at ~
                                   line 2, column 8 was meant as \"(\", the \")\" added ~
                                   are wrong: replace it and edit again.")
                      warning)
              "the warning ends with the shared opener caveat, naming the ["))))))

(deftest lisp-edit-form-repairs-content-ending-in-a-comment
  (testing "a missing ) on a line with a trailing comment is repaired before the comment"
    (with-temp-file "tests/tmp/edit-form-trailing-comment-repair.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (multiple-value-bind (updated warning)
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "replace"
                            :content (format nil "(defun target (x)~%  (list x) ; done"))
          (declare (ignore updated))
          (ok (search "closing delimiter" warning))
          (ok (search "(list x)) ; done" (fs-read-file path))
              "the ) is inserted before the comment, so the form reads"))))))

(deftest lisp-edit-form-summary-flags-a-relocating-repair
  (testing "a closer inserted before the last code line is called out in the summary"
    ;; Indentation puts (g x) and (h x) outside the when; parinfer closes the
    ;; when on line 2, which the changed-lines list alone would not make plain.
    (let ((summary (cl-mcp/src/lisp-edit-form::%repair-summary
                    "1 closing delimiter added by parinfer"
                    '((:line 2 :original "  (when x" :repaired "  (when x)"
                       :delta 1 :added 1 :removed 0))
                    (format nil "(defun t1 (x)~%  (when x)~%  (g x)~%  (h x))"))))
      (ok (search "NOTE: the fix on line 2 closes a form there" summary))
      (ok (search "no longer inside that form" summary))))
  (testing "a closer before a trailing comment line is not a relocation either"
    (let ((summary (cl-mcp/src/lisp-edit-form::%repair-summary
                    "1 closing delimiter added by parinfer"
                    '((:line 2 :original "  (list 1 2)" :repaired "  (list 1 2))"
                       :delta 1 :added 1 :removed 0))
                    (format nil "(defun f ()~%  (list 1 2))~%;; note~%"))))
      (ng (search "NOTE:" summary) "only a comment follows; nothing moved")))
  (testing "an append on the last line is not a relocation"
    (let ((summary (cl-mcp/src/lisp-edit-form::%repair-summary
                    "1 closing delimiter added by parinfer"
                    '((:line 2 :original "  (list 1)" :repaired "  (list 1))"
                       :delta 1 :added 1 :removed 0))
                    (format nil "(defun t1 ()~%  (list 1))~%"))))
      (ng (search "NOTE:" summary)))))

(deftest lisp-edit-form-refusal-hides-reader-internals
  (testing "the reader error kept in a refusal carries no SBCL stream object"
    (with-temp-file "tests/tmp/edit-form-refusal-sanitized.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (let ((err nil))
          (handler-case
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "target"
                              :operation "replace"
                              :content (format nil "(defun target (x)~%  (let ((y 1]~%~
                                                    (+ x y)))"))
            (cl-mcp/src/lisp-edit-form::content-unrepairable-error (e)
              (setf err (princ-to-string e))))
          (ok err "should signal content-unrepairable-error")
          (ok (search "(reader: " err) "the reader's own error is still appended")
          (ok (null (search "#<" err)) "the reader's own string stream is not named")
          (ok (search "replace it with \")\"." err)
              "the multi-line diagnosis itself is untouched"))))))

(deftest lisp-edit-form-refusal-hides-the-cl-reader-s-stream
  (testing "with a readtable the CL reader reads the content, and its errors name its stream"
    (with-temp-file "tests/tmp/edit-form-refusal-cl-reader.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (loop for (content expected) in '(("(defun target () :new) foo::" "after reading a colon")
                                          ("(defun target () #\\" "after escape")
                                          ("(defun target () 1/0)" "failed to build ratio"))
              for message = (handler-case
                                (progn (lisp-edit-form :file-path path
                                                       :form-type "defun"
                                                       :form-name "target"
                                                       :operation "replace"
                                                       :readtable :standard
                                                       :content content)
                                       "")
                              (error (e) (princ-to-string e)))
              do (ok (search expected message) message)
                 (ng (search "#<" message)
                     (format nil "the server's string stream is not named for ~A" content)))))))

(deftest lisp-edit-form-refusal-does-not-instruct-when-the-reader-failed-elsewhere
  (testing "a ] the scan trips over is only described when the reader stopped on #?"
    (with-temp-file "tests/tmp/edit-form-refusal-reader-elsewhere.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (let ((err nil))
          (handler-case
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "target"
                              :operation "replace"
                              :content "(defun target () (list a] #?x))")
            (error (e) (setf err (princ-to-string e))))
          (ok err "the content does not read, so it is refused")
          (ok (search "found \"]\"" err) "the scan's finding is described")
          (ng (search "Replace it with" err) "but not turned into an instruction")
          (ok (search "(reader: " err) "the reader's own complaint is what to act on"))))))

(deftest lisp-edit-form-refusal-keeps-the-instruction-for-a-stray-close
  (testing "a stray ) is a real delimiter problem: the instruction stays"
    (with-temp-file "tests/tmp/edit-form-refusal-stray-close.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (let ((err nil))
          (handler-case
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "target"
                              :operation "replace"
                              :content (format nil "(defun target (x)~%  (foo x))~%  (bar x))"))
            (error (e) (setf err (princ-to-string e))))
          (ok err)
          (ok (search "extra \")\"" err))
          (ok (search "Either remove that" err)
              "the edit tools' own errors do not make the finding a false positive"))))))

(deftest lisp-edit-form-leading-stray-close-is-a-delimiter-failure
  (testing "a ) at the very start of content is classified structurally, not by SBCL's wording"
    (with-temp-file "tests/tmp/edit-form-leading-stray-close.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (let ((err nil))
          (handler-case
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "target"
                              :operation "replace"
                              :content (format nil ")~%(defun target ()~%  (list a] 1)"))
            (error (e) (setf err (princ-to-string e))))
          (ok err)
          (ok (search "extra \")\" at line 1, column 1" err))
          (ok (search "Either remove that" err)
              "the reader's own words agree with the scan, so the instruction stays"))))))

(deftest lisp-edit-form-warns-about-a-bracket-that-still-reads
  (testing "a ] where ) was meant that still reads is written but flagged, as lisp-patch-form does"
    (with-temp-file "tests/tmp/edit-form-bracket-reads.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (multiple-value-bind (updated warning changed fixes validated bracket-warning)
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "replace"
                            :content "(defun target () (list a] 1))")
          (declare (ignore updated warning fixes validated))
          (ok changed)
          (ok (search "(list a] 1)" (fs-read-file path)))
          (ok (and bracket-warning (search "\"]\"" bracket-warning)))))))
  (testing "clean content carries no bracket warning"
    (with-temp-file "tests/tmp/edit-form-bracket-clean.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (multiple-value-bind (updated warning changed fixes validated bracket-warning)
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "replace"
                            :content "(defun target () (list a 1))")
          (declare (ignore updated warning fixes validated))
          (ok changed)
          (ng bracket-warning))))))

(deftest lisp-edit-form-refuses-a-repair-after-an-unfinished-token
  (testing "content ending in a lone reader prefix is refused with the reason, not written"
    (with-temp-file "tests/tmp/edit-form-unfinished-token.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (let ((before (fs-read-file path))
              (err nil))
          (handler-case
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "target"
                              :operation "replace"
                              :content "(defun target () (list '")
            (cl-mcp/src/lisp-edit-form::content-unrepairable-error (e)
              (setf err (princ-to-string e))))
          (ok err "the only repair would follow an unfinished token, so it is not written")
          (ok (search "unfinished token" err))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-edit-form-content-honours-in-readtable-in-file
  (testing "content is validated under the readtable the file switched to"
    ;; #?[...] reads raw text through ]; without the file's readtable the
    ;; content would fail on #? and the scan would then blame the ].
    (if (%try-load "named-readtables")
        (let ((rt (funcall (find-symbol "MAKE-READTABLE" "NAMED-READTABLES")
                           :cl-mcp-test-file-raw-bracket :merge '(:standard))))
          (set-dispatch-macro-character
           #\# #\?
           (lambda (s c n)
             (declare (ignore c n))
             (read-char s)
             (coerce (loop for ch = (read-char s nil nil)
                           until (or (null ch) (char= ch #\]))
                           collect ch)
                     'string))
           rt)
          (unwind-protect
               (with-temp-file "tests/tmp/edit-form-in-readtable-content.lisp"
                   (format nil "(named-readtables:in-readtable ~
                                :cl-mcp-test-file-raw-bracket)~%(defun b () 1)~%")
                 (lambda (path)
                   (lisp-edit-form :file-path path
                                   :form-type "defun"
                                   :form-name "b"
                                   :operation "replace"
                                   :content "(defun b () #?[(])")
                   (ok (search "(defun b () #?[(])" (fs-read-file path))
                       "the content was accepted as written under the file's readtable")))
            (funcall (find-symbol "UNREGISTER-READTABLE" "NAMED-READTABLES")
                     :cl-mcp-test-file-raw-bracket)))
        (skip "named-readtables not available"))))

(deftest lisp-edit-form-custom-readtable-skips-delimiter-verdicts
  (testing "under a readtable that changes the syntax, the scan neither refuses nor explains"
    ;; Under a custom readtable ] may be meaningful, so the ] refusal that
    ;; applies to plain content is not applied; the reader decides.
    (if (%try-load "named-readtables")
        (let ((rt (funcall (find-symbol "MAKE-READTABLE" "NAMED-READTABLES")
                           :cl-mcp-test-bracket-syntax :merge '(:standard))))
          (set-dispatch-macro-character
           #\# #\?
           (lambda (s c n) (declare (ignore c n)) (read-line s nil ""))
           rt)
          (unwind-protect
               (with-temp-file "tests/tmp/edit-form-custom-readtable-bracket.lisp"
                   (format nil "(defun target () :old)~%")
                 (lambda (path)
                   (multiple-value-bind (updated warning)
                       (lisp-edit-form :file-path path
                                       :form-type "defun"
                                       :form-name "target"
                                       :operation "replace"
                                       :readtable :cl-mcp-test-bracket-syntax
                                       :content (format nil "(defun target ()~%  foo]"))
                     (declare (ignore updated))
                     (ok (search "closing delimiter" warning)
                         "parinfer still closes the form under the custom readtable")
                     (ok (search "foo]" (fs-read-file path))
                         "foo] was accepted as the readtable's business"))))
            (funcall (find-symbol "UNREGISTER-READTABLE" "NAMED-READTABLES")
                     :cl-mcp-test-bracket-syntax)))
        (skip "named-readtables not available")))
  (testing "readtable :standard is not a loophole: foo] is still refused"
    (if (%try-load "named-readtables")
        (with-temp-file "tests/tmp/edit-form-standard-readtable-bracket.lisp"
            (format nil "(defun target () :old)~%")
          (lambda (path)
            (let ((before (fs-read-file path))
                  (err nil))
              (handler-case
                  (lisp-edit-form :file-path path
                                  :form-type "defun"
                                  :form-name "target"
                                  :operation "replace"
                                  :readtable :standard
                                  :content (format nil "(defun target ()~%  foo]"))
                (cl-mcp/src/lisp-edit-form::content-unrepairable-error (e)
                  (setf err (princ-to-string e))))
              (ok err "content-unrepairable-error under :standard")
              (ok (search "replace it with \")\"." err))
              (ok (string= before (fs-read-file path)) "file untouched"))))
        (skip "named-readtables not available"))))

(deftest lisp-edit-form-readtable-file-failure-gives-no-scan-verdict
  (testing "a file that fails under the caller's readtable gets no standard-syntax advice"
    ;; #?[...] reads raw text through ]; the ( inside is data. Line 3 is
    ;; genuinely missing a ), but the standard scanner would blame the ].
    (if (%try-load "named-readtables")
        (let ((rt (funcall (find-symbol "MAKE-READTABLE" "NAMED-READTABLES")
                           :cl-mcp-test-raw-bracket :merge '(:standard))))
          (set-dispatch-macro-character
           #\# #\?
           (lambda (s c n)
             (declare (ignore c n))
             (read-char s)
             (coerce (loop for ch = (read-char s nil nil)
                           until (or (null ch) (char= ch #\]))
                           collect ch)
                     'string))
           rt)
          (unwind-protect
               (with-temp-file "tests/tmp/edit-form-readtable-file-failure.lisp"
                   (format nil "(defun a () #?[(])~%(defun b ()~%  (list 1)~%")
                 (lambda (path)
                   (let ((err nil))
                     (handler-case
                         (lisp-edit-form :file-path path
                                         :form-type "defun"
                                         :form-name "b"
                                         :operation "replace"
                                         :readtable :cl-mcp-test-raw-bracket
                                         :content "(defun b () 2)")
                       (file-unparseable-error (e)
                         (setf err (princ-to-string e))))
                     (ok err "the missing ) on line 3 still makes the file unparseable")
                     (ok (null (search "Replace it with" err))
                         "no standard-syntax bracket advice under a custom readtable")
                     (ok (null (search "Likely fix" err)))
                     (ok (search "cl-mcp-test-raw-bracket" err)
                         "the message names the readtable that was tried")
                     (ok (search "unexpected end of input" err)
                         "the reader's end-of-file is worded, not a dangling clause"))))
            (funcall (find-symbol "UNREGISTER-READTABLE" "NAMED-READTABLES")
                     :cl-mcp-test-raw-bracket)))
        (skip "named-readtables not available"))))

(deftest lisp-edit-form-accepts-balanced-braces-with-missing-paren
  (testing "content using {...} reader-macro syntax is still auto-repaired"
    (with-temp-file "tests/tmp/edit-form-braces.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (multiple-value-bind (updated warning)
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "replace"
                            :content (format nil "(defun target (x)~%  (foo {a b}~%  (bar x))"))
          (declare (ignore updated))
          (ok (search "1 closing delimiter added by parinfer" warning))
          (ok (search "(foo {a b})" (fs-read-file path))
              "the paren was added after the braces, and the braces were kept"))))))

(deftest lisp-edit-form-dry-run-carries-repair-fixes
  (testing "dry-run hash exposes the repair line diff"
    (with-temp-file "tests/tmp/edit-form-dry-run-fixes.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (let ((res (lisp-edit-form :file-path path
                                   :form-type "defun"
                                   :form-name "target"
                                   :operation "replace"
                                   :dry-run t
                                   :content (format nil "(defun target (x)~%  (let ((y 1)~%    (+ x y)))"))))
          (ok (stringp (gethash "parinfer_warning" res)))
          (ok (= (length (gethash "repair_fixes" res)) 1)))))))

(deftest lisp-edit-form-summary-shows-repaired-form
  (testing "non-dry-run summary shows what parinfer actually wrote"
    (with-temp-file "tests/tmp/edit-form-summary-repaired.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (let* ((state (cl-mcp/src/state:make-state))
               (handler #'cl-mcp/src/lisp-edit-form::lisp-edit-form-handler)
               (args (cl-mcp/src/tools/helpers:make-ht
                      "file_path" path
                      "form_type" "defun"
                      "form_name" "target"
                      "operation" "replace"
                      "content" (format nil "(defun target (x)~%  (let ((y 1)~%    (+ x y)))")))
               (response (funcall handler state "repaired-1" args))
               (result-obj (gethash "result" response))
               (text (gethash "text" (aref (gethash "content" result-obj) 0))))
          (ok (search "Applied replace to defun target" text))
          (ok (search "WARNING: 1 closing delimiter added by parinfer" text))
          (ok (search "Changed lines:" text))
          (ok (search "line 2: \"  (let ((y 1)\"  ->  add 1 \")\"" text))
          (ok (search "--- repaired form ---" text))
          (ok (search "(let ((y 1))" text)))))))

(deftest lisp-edit-form-summary-names-forms-the-repair-moved
  (testing "issue #183: a repair that moves a form out of its parent says which, and how to undo it"
    (flet ((summary (content dry-run)
             (with-temp-file "tests/tmp/edit-form-reparent.lisp"
                 (format nil "(defun target () :old)~%")
               (lambda (path)
                 (let* ((state (cl-mcp/src/state:make-state))
                        (handler #'cl-mcp/src/lisp-edit-form::lisp-edit-form-handler)
                        (args (cl-mcp/src/tools/helpers:make-ht
                               "file_path" path
                               "form_type" "defun"
                               "form_name" "target"
                               "operation" "replace"
                               "dry_run" dry-run
                               "content" content))
                        (response (funcall handler state "reparent-1" args))
                        (result-obj (gethash "result" response)))
                   (gethash "text" (aref (gethash "content" result-obj) 0)))))))
      (let ((dedented-else
              (format nil "(defun target (count room)~%  (if (< room 0)~%      0~%  (min count room))")))
        (dolist (dry-run '(nil t))
          (let ((text (summary dedented-else dry-run)))
            (ok (search "line 4 \"(min count room))\": by your parens inside \"(if (< room 0)\" (line 2)"
                        text)
                (format nil "the moved else branch is named (dry_run ~A)" dry-run))
            (ok (search "resend the content with 1 \")\" added at its end" text))
            (ok (search "Then re-indent the form at line 4 to sit inside \"(if (< room 0)\" (line 2)"
                        text)
                "issue #185: following the alternative must fix the indentation too"))))
      (let ((text (summary (format nil "(defun target (x)~%  (list x x)") nil)))
        (ok (search "1 closing delimiter added by parinfer" text))
        (ng (search "NOTE:" text) "a repair that only appends moves nothing")))))

(deftest lisp-edit-form-no-reparent-note-under-a-custom-readtable
  (testing "PR #184 review: the parens reading is standard syntax, so a readtable that changes it gets no reparent entries"
    (handler-case
        (progn
          (unless (%try-load :cl-interpol) (error "not available"))
          (let ((content (format nil "(defun target (count room)~%  (if (< room 0)~%      0~%  (min count room))")))
            (ok (fifth (multiple-value-list
                        (cl-mcp/src/lisp-edit-form::%validate-and-repair-content content)))
                "standard syntax: the moved else branch is reported")
            (ok (null (fifth (multiple-value-list
                              (cl-mcp/src/lisp-edit-form::%validate-and-repair-content
                               content :interpol-syntax))))
                "interpol-syntax: nothing is reported")))
      (error (e)
        (skip (format nil "Test dependencies not available: ~A" e))))))

(deftest lisp-edit-form-dry-run-summary-shows-changed-lines
  (testing "dry-run summary lists the changed lines but not a second copy of the form"
    (with-temp-file "tests/tmp/edit-form-dry-run-changed-lines.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (let* ((state (cl-mcp/src/state:make-state))
               (handler #'cl-mcp/src/lisp-edit-form::lisp-edit-form-handler)
               (args (cl-mcp/src/tools/helpers:make-ht
                      "file_path" path
                      "form_type" "defun"
                      "form_name" "target"
                      "operation" "replace"
                      "dry_run" t
                      "content" (format nil "(defun target (x)~%  (let ((y 1)~%    (+ x y)))")))
               (response (funcall handler state "repaired-dry" args))
               (result-obj (gethash "result" response))
               (text (gethash "text" (aref (gethash "content" result-obj) 0))))
          (ok (search "Changed lines:" text))
          (ok (search "--- preview ---" text))
          (ng (search "--- repaired form ---" text)))))))

(deftest lisp-edit-form-handler-stray-bracket-is-tool-error
  (testing "unrepairable content is an isError result on the new protocol"
    (with-temp-file "tests/tmp/edit-form-handler-stray.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (let ((state (cl-mcp/src/state:make-state))
              (handler #'cl-mcp/src/lisp-edit-form::lisp-edit-form-handler)
              (args (cl-mcp/src/tools/helpers:make-ht
                     "file_path" path
                     "form_type" "defun"
                     "form_name" "target"
                     "operation" "replace"
                     "content" (format nil "(defun target (x)~%  (let ((y 1]~%    (+ x y)))"))))
          (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
          (let* ((response (funcall handler state "stray-1" args))
                 (result-obj (gethash "result" response))
                 (text (gethash "text" (aref (gethash "content" result-obj) 0))))
            (ng (gethash "error" response))
            (ok (gethash "isError" result-obj))
            (ok (search "found \"]\"" text))))))))

(defun %check-content-diagnostic (path content kind marker &key (operation "replace") readtable)
  "Check both wire shapes against the caller's exact CONTENT and leave PATH intact."
  (let* ((before (fs-read-file path))
         (offset (search marker content))
         (line (1+ (count #\Newline content :end offset)))
         (column (- offset (or (position #\Newline content :end offset :from-end t) -1)))
         (args (make-ht "file_path" path "form_type" "defun" "form_name" "target"
                        "operation" operation "content" content)))
    (when readtable (setf (gethash "readtable" args) readtable))
    (dolist (version '("2025-06-18" "2025-11-25"))
      (let ((state (cl-mcp/src/state:make-state)))
        (setf (cl-mcp/src/state:protocol-version state) version)
        (let* ((reply (cl-mcp/src/lisp-edit-form::lisp-edit-form-handler state 58 args))
               (err (gethash "error" reply))
               (result (gethash "result" reply))
               (data (if err (gethash "data" err) (gethash "remediation" result)))
               (message (if err (gethash "message" err)
                            (gethash "text" (aref (gethash "content" result) 0)))))
          (if (string= version "2025-11-25")
              (ok (and result (gethash "isError" result)))
              (ok (and err (eql -32602 (gethash "code" err)))))
          (ok (hash-table-p data))
          (when data
            (ok (equal "content_parse_error" (gethash "code" data)))
            (ok (equal kind (gethash "kind" data)))
            (ok (eql offset (gethash "offset" data)))
            (ok (eql line (gethash "line" data)))
            (ok (eql column (gethash "column" data)))
            (ok (search marker (gethash "snippet" data)))
            (ok (<= (length (gethash "snippet" data)) 160))
            (ng (find #\Return (gethash "snippet" data)))
            (ok (equal "lisp-check-parens" (gethash "next_tool" data)))
            (ok (equalp #("code") (gethash "required_args" data))))
          (ok (search "lisp-check-parens" message))
          (ok (search (format nil "line ~D, column ~D" line column) message))
          (ok (string= before (fs-read-file path))))))))

(deftest lisp-edit-form-reports-content-delimiters
  (with-temp-file "tests/tmp/edit-form-bad-delimiters.lisp"
      (format nil "(defun target () :old)~%")
    (lambda (path)
      (%check-content-diagnostic path (format nil "(defun target ()~%  (list '")
                                 "unclosed" "(list")
      (%check-content-diagnostic path (format nil "; 前~C~%  ) #<" #\Return)
                                 "extra-close" ")")
      (%check-content-diagnostic path (format nil "(defun target ()~%  (let ((y 1]~%   y))")
                                 "mismatch" "]")
      (%check-content-diagnostic path (format nil "(defun target ()~%  \"未完")
                                 "unclosed-string" "\"未完")
      (%check-content-diagnostic path "(defun target () #|unclosed"
                                 "unclosed-block-comment" "#|"))))

(deftest lisp-edit-form-reports-the-original-reader-position
  (with-temp-file "tests/tmp/edit-form-bad-reader.lisp"
      (format nil "(defun target () :old)~%")
    (lambda (path)
      (%check-content-diagnostic path (format nil "(defun target ()~%  (list \"日\" #?))")
                                 "reader-error" "#?")
      ;; A later delimiter error or a symbol named ] must not hide a
      ;; dispatch macro the reader rejected while reading the trailing forms.
      (%check-content-diagnostic path "(a) #? (" "reader-error" "#?")
      (%check-content-diagnostic path "(a) ] #?" "reader-error" "#?")
      (%check-content-diagnostic path "(a) ) #?" "extra-close" ") #?")
      (dolist (operation '("replace" "insert_before" "insert_after"))
        (%check-content-diagnostic
         path (format nil "(a)~%(b)~%  ; fails later~%    #<bad>")
         "reader-error" "#<" :operation operation))
      (%check-content-diagnostic
       path (format nil "(a) ~A #?~A" (make-string 300 :initial-element #\x)
                    (make-string 300 :initial-element #\x))
       "reader-error" "#?")
      (when (%try-load "named-readtables")
        (%check-content-diagnostic path (format nil "(a)~%  #<bad>")
                                   "reader-error" "#<" :readtable "standard")))))

(deftest lisp-edit-form-reports-content-with-a-feature-prefix
  (with-temp-file "tests/tmp/edit-form-bad-prefix.lisp"
      (format nil "(defun target () :old)~%")
    (lambda (path)
      (%check-content-diagnostic path "#-sbcl (defun target () #?)" "reader-error" "#?")
      (%check-content-diagnostic path (format nil "; lead~%#+sbcl ; prefix~%  (list '")
                                 "unclosed" "(list")
      (%check-content-diagnostic path "  #+(not x y) (defun target () t)"
                                 "feature-expression" "#+")
      (%check-content-diagnostic path (format nil "; lead~%  #+sbcl")
                                 "feature-expression" "#+"))))

(deftest lisp-edit-form-content-distinguishes-the-eof-keyword
  (with-temp-file "tests/tmp/edit-form-literal-eof.lisp"
      (format nil "(defun target () :old)~%")
    (lambda (path)
      (let ((literal (ignore-errors
                       (lisp-edit-form :file-path path :form-type "defun" :form-name "target"
                                       :operation "replace" :content ":eof" :dry-run t))))
        (ok (and literal (equal ":eof" (gethash "preview_form" literal)))))
      (ok (handler-case
              (progn
                (lisp-edit-form :file-path path :form-type "defun" :form-name "target"
                                :operation "replace" :content "(a) :eof" :dry-run t)
                nil)
            (cl-mcp/src/lisp-edit-form::multiple-top-level-forms-error () t)
            (error () nil)))
      (%check-content-diagnostic path ":eof #?" "reader-error" "#?")
      (%check-content-diagnostic path "(a) :eof #?" "reader-error" "#?")
      (%check-content-diagnostic path (format nil "(b) :eof~%; comment~%  #?")
                                 "reader-error" "#?"))))

(deftest lisp-edit-form-reports-early-custom-reader-positions
  (let ((name :cl-mcp-test-early-position)
        (table (copy-readtable nil)))
    (set-macro-character #\@ (lambda (s c) (declare (ignore s c)) :at) nil table)
    (named-readtables:register-readtable name table)
    (unwind-protect
         (with-temp-file "tests/tmp/edit-form-early-reader-position.lisp"
             (format nil "(defun target () :old)~%")
           (lambda (path)
             (let ((readtable (symbol-name name)))
               (%check-content-diagnostic path (format nil "; first~%  ) #<")
                                          "reader-error" ")" :readtable readtable)
               (%check-content-diagnostic path (format nil "#|ok|#~%  #|open~%  #|nested|#")
                                          "reader-error" "#|open" :readtable readtable))))
      (named-readtables:unregister-readtable name))))

(deftest lisp-edit-form-points-to-the-dispatch-not-a-previous-comment
  (with-temp-file "tests/tmp/edit-form-dispatch-position.lisp"
      (format nil "(defun target () :old)~%")
    (lambda (path)
      (dolist (table '(nil "standard"))
        (%check-content-diagnostic path "(a) #|x|#) #?" "extra-close" ") #?" :readtable table)
        (%check-content-diagnostic path "(a) #|x|#," "reader-error" "," :readtable table)
        (%check-content-diagnostic path "(a) #5?" "reader-error" "#5?" :readtable table)))))

(deftest lisp-edit-form-reports-skipped-trailing-content
  ;; The reader returns no object for the last expression. A package restart
  ;; during the first read must not provide the offset for the second one.
  (with-temp-file "tests/tmp/edit-form-suppressed-tail.lisp"
      (format nil "(defun target () :old)~%")
    (lambda (path)
      (%check-content-diagnostic path "(a) #+(or) (b)" "reader-error" "#+")
      (%check-content-diagnostic path (format nil "(unknown-edit-pkg-58::foo)~%  #+(or) (b)")
                                 "reader-error" "#+"))))

(deftest lisp-edit-form-handler-broken-file-is-tool-error
  (testing "a file that does not parse yields guidance as an isError result"
    (with-temp-file "tests/tmp/edit-form-handler-broken.lisp"
        (format nil "(defun a ()~%  (list 1)~%~%(defun b ()~%  2)~%")
      (lambda (path)
        (let ((state (cl-mcp/src/state:make-state))
              (handler #'cl-mcp/src/lisp-edit-form::lisp-edit-form-handler)
              (args (cl-mcp/src/tools/helpers:make-ht
                     "file_path" path
                     "form_type" "defun"
                     "form_name" "b"
                     "operation" "replace"
                     "content" "(defun b () 3)")))
          (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
          (let* ((response (funcall handler state "broken-1" args))
                 (result-obj (gethash "result" response))
                 (text (gethash "text" (aref (gethash "content" result-obj) 0))))
            (ng (gethash "error" response))
            (ok (gethash "isError" result-obj))
            (ok (search "Run lisp-check-parens with path=" text))
            (ok (search "Next top-level form probably begins at line 4" text))))))))

(deftest check-edit-guard-verifies-checks-in-order
  (testing "a guard built from the current file passes every check"
    (with-temp-file "tests/tmp/check-guard-match.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let* ((snapshot (read-source-snapshot path))
               (nodes (parse-top-level-forms (getf snapshot :text)))
               (node (locate-form-in-nodes nodes "defun" "target"))
               (guard (%edit-guard-for path "defun" "target")))
          (multiple-value-bind (ok-p conflict)
              (check-edit-guard guard (getf snapshot :abs-path) snapshot node)
            (ok ok-p)
            (ok (null conflict)))))))
  (testing "an unknown guard version is rejected before any other check"
    (with-temp-file "tests/tmp/check-guard-version.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let* ((snapshot (read-source-snapshot path))
               (nodes (parse-top-level-forms (getf snapshot :text)))
               (node (locate-form-in-nodes nodes "defun" "target"))
               (guard (%edit-guard-for path "defun" "target" :version 2)))
          (multiple-value-bind (ok-p conflict)
              (check-edit-guard guard (getf snapshot :abs-path) snapshot node)
            (ok (not ok-p))
            (ok (search "version" (getf conflict :reason))))))))
  (testing "a guard claiming a different file is rejected"
    (with-temp-file "tests/tmp/check-guard-abspath.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let* ((snapshot (read-source-snapshot path))
               (nodes (parse-top-level-forms (getf snapshot :text)))
               (node (locate-form-in-nodes nodes "defun" "target"))
               (guard (%edit-guard-for path "defun" "target")))
          (setf (gethash "abs_path" guard) "/nonexistent/other-file.lisp")
          (multiple-value-bind (ok-p conflict)
              (check-edit-guard guard (getf snapshot :abs-path) snapshot node)
            (ok (not ok-p))
            (ok (search "abs_path" (getf conflict :reason))))))))
  (testing "a stale file_digest is rejected even when everything else matches"
    (with-temp-file "tests/tmp/check-guard-file-digest.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let* ((snapshot (read-source-snapshot path))
               (nodes (parse-top-level-forms (getf snapshot :text)))
               (node (locate-form-in-nodes nodes "defun" "target"))
               (guard (%edit-guard-for path "defun" "target")))
          (setf (gethash "file_digest" guard) "md5:00000000000000000000000000000000")
          (multiple-value-bind (ok-p conflict)
              (check-edit-guard guard (getf snapshot :abs-path) snapshot node)
            (ok (not ok-p))
            (ok (search "file_digest" (getf conflict :reason))))))))
  (testing "form_start/form_end outside the file text is rejected"
    (with-temp-file "tests/tmp/check-guard-bounds.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let* ((snapshot (read-source-snapshot path))
               (nodes (parse-top-level-forms (getf snapshot :text)))
               (node (locate-form-in-nodes nodes "defun" "target"))
               (guard (%edit-guard-for path "defun" "target")))
          (setf (gethash "form_end" guard) (+ 10000 (gethash "form_start" guard)))
          (multiple-value-bind (ok-p conflict)
              (check-edit-guard guard (getf snapshot :abs-path) snapshot node)
            (ok (not ok-p))
            (ok (search "valid range" (getf conflict :reason))))))))
  (testing "a guard whose range no longer matches the located node is rejected"
    (with-temp-file "tests/tmp/check-guard-range.lisp"
        "(defun target () :old)\n\n(defun other () :ok)\n"
      (lambda (path)
        (let* ((snapshot (read-source-snapshot path))
               (nodes (parse-top-level-forms (getf snapshot :text)))
               (node (locate-form-in-nodes nodes "defun" "target"))
               (other (locate-form-in-nodes nodes "defun" "other"))
               (guard (%edit-guard-for path "defun" "target")))
          (setf (gethash "form_start" guard) (cst-node-start other)
                (gethash "form_end" guard) (cst-node-end other)
                (gethash "form_digest" guard)
                (snapshot-range-digest snapshot (cst-node-start other) (cst-node-end other)))
          (multiple-value-bind (ok-p conflict)
              (check-edit-guard guard (getf snapshot :abs-path) snapshot node)
            (ok (not ok-p))
            (ok (search "moved" (getf conflict :reason))))))))
  (testing "a stale form_digest is rejected even with a matching range"
    (with-temp-file "tests/tmp/check-guard-form-digest.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let* ((snapshot (read-source-snapshot path))
               (nodes (parse-top-level-forms (getf snapshot :text)))
               (node (locate-form-in-nodes nodes "defun" "target"))
               (guard (%edit-guard-for path "defun" "target")))
          (setf (gethash "form_digest" guard) "md5:11111111111111111111111111111111")
          (multiple-value-bind (ok-p conflict)
              (check-edit-guard guard (getf snapshot :abs-path) snapshot node)
            (ok (not ok-p))
            (ok (search "form_digest" (getf conflict :reason))))))))
  (testing "a guard with no form_digest field still passes the other checks"
    (with-temp-file "tests/tmp/check-guard-no-form-digest.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let* ((snapshot (read-source-snapshot path))
               (nodes (parse-top-level-forms (getf snapshot :text)))
               (node (locate-form-in-nodes nodes "defun" "target"))
               (guard (%edit-guard-for path "defun" "target" :omit-form-digest t)))
          (ok (null (gethash "form_digest" guard)))
          (multiple-value-bind (ok-p conflict)
              (check-edit-guard guard (getf snapshot :abs-path) snapshot node)
            (ok ok-p)
            (ok (null conflict)))))))
  (testing "a guard missing form_start entirely is rejected, not treated as unset"
    (with-temp-file "tests/tmp/check-guard-missing-form-start.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let* ((snapshot (read-source-snapshot path))
               (nodes (parse-top-level-forms (getf snapshot :text)))
               (node (locate-form-in-nodes nodes "defun" "target"))
               (guard (%edit-guard-for path "defun" "target")))
          (remhash "form_start" guard)
          (multiple-value-bind (ok-p conflict)
              (check-edit-guard guard (getf snapshot :abs-path) snapshot node)
            (ok (not ok-p))
            (ok (search "valid range" (getf conflict :reason))))))))
  (testing "a negative form_start is rejected"
    (with-temp-file "tests/tmp/check-guard-negative-form-start.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let* ((snapshot (read-source-snapshot path))
               (nodes (parse-top-level-forms (getf snapshot :text)))
               (node (locate-form-in-nodes nodes "defun" "target"))
               (guard (%edit-guard-for path "defun" "target")))
          (setf (gethash "form_start" guard) -1)
          (multiple-value-bind (ok-p conflict)
              (check-edit-guard guard (getf snapshot :abs-path) snapshot node)
            (ok (not ok-p))
            (ok (search "valid range" (getf conflict :reason)))))))))

(deftest lisp-edit-form-guard-allows-and-rejects-replace
  (testing "a fresh guard lets a matching replace go through"
    (with-temp-file "tests/tmp/edit-form-guard-replace-ok.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target")))
          (lisp-edit-form :file-path path
                          :form-type "defun"
                          :form-name "target"
                          :operation "replace"
                          :content "(defun target () :new)"
                          :guard guard)
          (ok (search ":new" (fs-read-file path)))))))
  (testing "a guard is refused once the target form itself changed"
    (with-temp-file "tests/tmp/edit-form-guard-target-changed.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target")))
          (with-open-file (out path :direction :output :if-exists :supersede)
            (write-string "(defun target () :changed-externally)\n" out))
          (let ((before (fs-read-file path))
                (raised nil))
            (handler-case
                (lisp-edit-form :file-path path
                                :form-type "defun"
                                :form-name "target"
                                :operation "replace"
                                :content "(defun target () :new)"
                                :guard guard)
              (edit-guard-conflict-error () (setf raised t)))
            (ok raised)
            (ok (string= before (fs-read-file path))))))))
  (testing "a change elsewhere in the file is caught as a whole-file digest change"
    (with-temp-file "tests/tmp/edit-form-guard-unrelated-change.lisp"
        "(defun target () :old)\n\n(defun other () :ok)\n"
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target")))
          (with-open-file (out path :direction :output :if-exists :supersede)
            (write-string
             "(defun target () :old)\n\n(defun other () :changed)\n" out))
          (let ((before (fs-read-file path))
                (raised nil))
            (handler-case
                (lisp-edit-form :file-path path
                                :form-type "defun"
                                :form-name "target"
                                :operation "replace"
                                :content "(defun target () :new)"
                                :guard guard)
              (edit-guard-conflict-error () (setf raised t)))
            (ok raised)
            (ok (string= before (fs-read-file path))))))))
  (testing "a same-length content change elsewhere is still caught by the digest"
    (with-temp-file "tests/tmp/edit-form-guard-same-length.lisp"
        "(defun target () :old)\n\n(defun other () 1)\n"
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target")))
          (with-open-file (out path :direction :output :if-exists :supersede)
            (write-string
             "(defun target () :old)\n\n(defun other () 2)\n" out))
          (let ((before (fs-read-file path))
                (raised nil))
            (handler-case
                (lisp-edit-form :file-path path
                                :form-type "defun"
                                :form-name "target"
                                :operation "replace"
                                :content "(defun target () :new)"
                                :guard guard)
              (edit-guard-conflict-error () (setf raised t)))
            (ok raised)
            (ok (string= before (fs-read-file path))))))))
  (testing "the same guard cannot be reused for a second edit after the first succeeded"
    (with-temp-file "tests/tmp/edit-form-guard-reuse.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target")))
          (lisp-edit-form :file-path path
                          :form-type "defun"
                          :form-name "target"
                          :operation "replace"
                          :content "(defun target () :first)"
                          :guard guard)
          (let ((after-first (fs-read-file path))
                (raised nil))
            (handler-case
                (lisp-edit-form :file-path path
                                :form-type "defun"
                                :form-name "target"
                                :operation "replace"
                                :content "(defun target () :second)"
                                :guard guard)
              (edit-guard-conflict-error () (setf raised t)))
            (ok raised)
            (ok (string= after-first (fs-read-file path)))))))))

(defun %conflict-field (payload key)
  "Return KEY's value in PAYLOAD when PAYLOAD is an EDIT-GUARD-CONFLICT plist,
or PAYLOAD's own text when it is the message of some other error.  Lets a test
assert on a conflict field and report a non-conflict outcome as a mismatched
value instead of a GETF type error on a string."
  (if (listp payload) (getf payload key) (princ-to-string payload)))

(deftest an-unresolvable-declared-readtable-is-classified-apart
  ;; No skip: cl-mcp/src/cst depends on named-readtables, so the registry is
  ;; always there to ask and every case below is the production behaviour.
  (labels ((verdict (source)
             (with-temp-file
              "tests/tmp/declared-rt-verdict.lisp" source
              (lambda (path)
                (multiple-value-list
                 (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p
                  path))))))
    (testing "a real top-level declaration this process cannot resolve opens the path"
      (let ((v (verdict (format nil "(in-readtable :no-such-readtable-here)~%~
                                     (defun f () #?\"x\")~%"))))
        (ok (first v) "the overwrite path is open")
        (ok (eq :readtable-unavailable (second v))
            "and for this reason, not as a delimiter failure")))
    ;; The evidence is the parser's: it had read the declaration as a real
    ;; top-level form.  A scan of the raw text cannot tell that from a mention,
    ;; and every case below would have opened the guard on a file that never
    ;; declared anything -- an overwrite of working source.
    (testing "a mention the parser never reads as a declaration does not"
      (dolist (case (list
                     (cons "a comment"
                           (format nil ";; (in-readtable :no-such-readtable-here)~%~
                                        (defun f () #?\"x\")~%"))
                     (cons "a string"
                           (format nil "(defparameter *s* ~
                                        \"(in-readtable :no-such-readtable-here)\")~%~
                                        (defun f () #?\"x\")~%"))
                     (cons "a quoted form"
                           (format nil "(defun g () '(in-readtable :no-such-readtable-here))~%~
                                        (defun f () #?\"x\")~%"))
                     (cons "a declaration past the failure"
                           (format nil "(defun f () #?\"x\")~%~
                                        (in-readtable :no-such-readtable-here)~%"))))
        (let ((v (verdict (cdr case))))
          (ok (not (first v)) (format nil "~A keeps the guard" (car case)))
          (ok (eq :reader-level (second v))
              (format nil "~A is a plain reader-level failure" (car case))))))
    (testing "the same syntax with no declaration at all keeps the guard"
      (let ((v (verdict (format nil "(defun f () #?\"x\")~%"))))
        (ok (not (first v)))
        (ok (eq :reader-level (second v)))))
    (testing "a declaration this process CAN resolve keeps the guard too"
      ;; :standard resolves here, so the readtable argument is a real option and
      ;; rewriting the file wholesale is the worse tool.
      (let ((v (verdict (format nil "(in-readtable :standard)~%(defun f () #?\"x\")~%"))))
        (ok (not (first v)))))
    (testing "a package-qualified declaration of a resolvable readtable, on a
valid file, leaves it parseable"
      ;; The lenient reader answers an unknown package with a temporary stub, so
      ;; a qualified named-readtables:in-readtable used to make FIND-PACKAGE
      ;; succeed on a registry that was never loaded -- and this file, which
      ;; parses perfectly well, was classified as naming a missing readtable and
      ;; became overwritable.  Depending on named-readtables is what settles it.
      (let ((v (verdict (format nil "(named-readtables:in-readtable :standard)~%~
                                     (defun f () 1)~%"))))
        (ok (not (first v)) "a parseable file is never wholesale-overwritable")
        (ok (eq :parsed (second v)) "and it is reported as what it is")))))

(deftest an-unresolvable-readtable-message-does-not-send-the-caller-in-a-circle
  (testing "the guidance names where a readtable lives and a path that works"
    (with-temp-file
     "tests/tmp/declared-missing-rt-message.lisp"
     (format nil "(in-readtable :no-such-readtable-here)~%(defun f () #?\"x\")~%")
     (lambda (path)
       (let ((text (handler-case
                       (progn (lisp-edit-form :file-path path
                                              :form-type "defun"
                                              :form-name "f"
                                              :operation "replace"
                                              :content "(defun f () :new)")
                              nil)
                     (file-unparseable-error (e) (file-unparseable-message e)))))
         (ok text "the edit is still refused")
         (ok (search "no-such-readtable-here" (string-downcase text))
             "the readtable the file asked for is named")
         (ok (search "server process" text)
             "and the message says where a readtable has to be registered")
         (ok (search "allow_unparseable_overwrite=true" text)
             "the escape it names is the one that is actually open")
         (ok (not (search "pass the readtable parameter" text))
             "and it no longer recommends the argument that just cannot work"))))))

(deftest inspecting-a-file-interns-nothing-it-only-mentions
  (testing "a name written in a comment or a string does not reach a package"
    (with-temp-file
     "tests/tmp/declared-rt-intern-canary.lisp"
     (format nil ";; (in-readtable cl-user:rt-canary-in-comment)~%~
                  (defparameter *s* \"(in-readtable :rt-canary-in-string)\")~%~
                  (defun f () #?\"x\")~%")
     (lambda (path)
       (let ((comment-before (nth-value 1 (find-symbol "RT-CANARY-IN-COMMENT" :cl-user)))
             (string-before (nth-value 1 (find-symbol "RT-CANARY-IN-STRING" :keyword))))
         (cl-mcp/src/lisp-edit-form-core::%file-unparseable-by-edit-tools-p path)
         (ok (eq comment-before
                 (nth-value 1 (find-symbol "RT-CANARY-IN-COMMENT" :cl-user)))
             "nothing was interned into an existing package")
         (ok (eq string-before
                 (nth-value 1 (find-symbol "RT-CANARY-IN-STRING" :keyword)))
             "and nothing from inside a string literal"))))))

(deftest an-unresolved-declaration-stops-the-parse-instead-of-guessing
  (testing "forms after it are not edited under the standard reader"
    ;; An unknown readtable may have changed what quote, case or a macro
    ;; character mean, so a file that happens to read without it has not been
    ;; shown to read correctly.
    (with-temp-file
     "tests/tmp/declared-rt-fail-closed.lisp"
     (format nil "(defun before () 1)~%~
                  (in-readtable :no-such-readtable-here)~%~
                  (defun after () 2)~%")
     (lambda (path)
       (ok (handler-case
               (progn (lisp-edit-form :file-path path :form-type "defun"
                                      :form-name "after" :operation "replace"
                                      :content "(defun after () 99)" :dry-run t)
                      nil)
             (file-unparseable-error () t))
           "a form past the unresolved declaration is not editable")
       (ok (handler-case
               (progn (lisp-edit-form :file-path path :form-type "defun"
                                      :form-name "before" :operation "replace"
                                      :content "(defun before () 99)" :dry-run t)
                      t)
             (file-unparseable-error () nil))
           "while the forms read before it still are")))))

(deftest a-missing-caller-readtable-is-not-sent-to-fs-write-file
  (testing "the argument branch names a step that can actually settle it"
    ;; fs-write-file re-reads the file with no readtable argument, so whether
    ;; its guard is open depends on the file, not on this call: a file that
    ;; parses perfectly well would be refused, which is the loop this change
    ;; exists to end.
    (with-temp-file
     "tests/tmp/caller-rt-on-parseable.lisp"
     (format nil "(defun f () 1)~%")
     (lambda (path)
       (let ((text (handler-case
                       (progn (lisp-edit-form :file-path path :form-type "defun"
                                              :form-name "f" :operation "replace"
                                              :content "(defun f () 2)"
                                              :readtable :no-such-readtable-here
                                              :dry-run t)
                              nil)
                     (file-unparseable-error (e) (file-unparseable-message e)))))
         (ok text "the call is refused")
         (ok (search "server process" text)
             "and says where a readtable has to be registered")
         (ok (not (search "fs-write-file" text))
             "without naming a tool that would refuse this very file")
         (ok (search "without the readtable argument" text)
             "pointing instead at the step that settles it"))))))

(deftest a-guard-round-trips-through-a-directory-named-with-brackets
  (testing "the snapshot's abs_path and the resolved path agree on such a file"
    ;; [ and ] are wild in this implementation's pathname syntax, so NAMESTRING
    ;; escaped them and the guard carried an abs_path naming nothing on disk --
    ;; while the path the edit resolved spelled it the other way, so check 2
    ;; could never match.
    ;; Built natively on purpose: MERGE-PATHNAMES on a string with brackets
    ;; parses them as wild, which is the same confusion under test.
    (let* ((dir (uiop:parse-native-namestring
                 (format nil "~Atests/tmp/guard[br]/"
                         (native-path-namestring
                          cl-mcp/src/project-root:*project-root*))
                 :ensure-directory t))
           (file (merge-pathnames (uiop:parse-native-namestring "target.lisp") dir)))
      (ensure-directories-exist dir)
      (unwind-protect
           (progn
             (with-open-file (out file :direction :output :if-exists :supersede)
               (format out "(defun target () :old)~%"))
             (let* ((path (native-path-namestring (truename file)))
                    (guard (%edit-guard-for path "defun" "target")))
               (ok (search "guard[br]" path)
                   "the path cl-mcp works with is the one on disk")
               (ok (search "guard[br]" (gethash "abs_path" guard))
                   "and so is the one the guard records")
               (multiple-value-bind (kind payload)
                   (%guarded-edit-outcome path "target" guard)
                 (declare (ignore payload))
                 (ok (eq :ok kind)
                     "so a guarded edit of a file under such a directory goes through"))))
        (ignore-errors (delete-file file))
        (ignore-errors (uiop:delete-empty-directory dir))))))

(defun %guarded-edit-outcome (path form-name guard)
  "Call LISP-EDIT-FORM on PATH for the `defun' named FORM-NAME with GUARD and
classify how the call ended.  Returns (VALUES KIND PAYLOAD): :CONFLICT with the
EDIT-GUARD-CONFLICT plist, :UNPARSEABLE or :PLAIN with the error's text, or :OK
with the tool's own result.  Lets a test say which contract a failed lookup
under a guard fell under, instead of only that some error was signalled."
  (handler-case
      (values :ok (lisp-edit-form :file-path path
                                  :form-type "defun"
                                  :form-name form-name
                                  :operation "replace"
                                  :content (format nil "(defun ~A () :new)" form-name)
                                  :guard guard))
    (edit-guard-conflict-error (e) (values :conflict (edit-guard-conflict e)))
    (file-unparseable-error (e) (values :unparseable (princ-to-string e)))
    (error (e) (values :plain (princ-to-string e)))))

(deftest edit-guard-token-round-trips-through-format-and-parse
  (testing "the printed token carries exactly the six fields the checks read"
    (with-temp-file
     "tests/tmp/guard-token-round-trip.lisp"
     (format nil "(defun target () :old)~%")
     (lambda (path)
       (let* ((guard (%edit-guard-for path "defun" "target"))
              (token (format-edit-guard-token guard))
              (parsed (parse-edit-guard-token token)))
         (ok (stringp token) "a complete guard prints a token")
         (dolist (field '("version" "file_digest" "form_start" "form_end"
                          "form_digest" "abs_path"))
           (ok (equal (gethash field guard) (gethash field parsed))
               (format nil "~A survives the round trip" field)))))))
  (testing "an awkward abs_path stays on one line and comes back whole"
    ;; The token is offered as something to copy off a single printed line, so
    ;; a path holding the separator, a newline or a percent sign must not put
    ;; any of those into the token itself: a client copying the line it can
    ;; see would otherwise get half a guard, with nothing to say so.
    (dolist (path (list "/tmp/od|d/name.lisp"
                        (format nil "/tmp/two~%lines.lisp")
                        "/tmp/100%/name.lisp"
                        "/tmp/demo[old]/name.lisp"
                        (format nil "/tmp/tab~Cand%7Cliteral.lisp" #\Tab)))
      (let* ((guard (make-ht "version" 1
                             "file_digest" "md5:aa"
                             "form_start" 1
                             "form_end" 2
                             "form_digest" "md5:bb"
                             "abs_path" path))
             (token (format-edit-guard-token guard))
             (parsed (parse-edit-guard-token token)))
        (ok (= 5 (count #\| token))
            (format nil "~S encodes the separator away, leaving the five real ones"
                    path))
        (ok (not (find #\Newline token)) "the token is one line")
        (ok (not (find #\] token))
            "and holds no ], which would end the printed [guard: ...] early")
        (ok (equal path (gethash "abs_path" parsed))
            (format nil "~S survives the round trip" path)))))
  (testing "a token whose escape is damaged is refused"
    (ok (handler-case
            (progn (parse-edit-guard-token "1|md5:aa|1|2|md5:bb|/tmp/a%2") nil)
          (edit-guard-conflict-error () t))
        "a truncated %XX must not decode into some other real path")
    (ok (handler-case
            (progn (parse-edit-guard-token "1|md5:aa|1|2|md5:bb|/tmp/a%ZZb") nil)
          (edit-guard-conflict-error () t))))
  (testing "offsets are written in decimal whatever the printer is set to"
    ;; PRINC would honour *print-base*; the parser reads decimal either way.
    (let ((guard (make-ht "version" 1
                          "file_digest" "md5:aa"
                          "form_start" 26
                          "form_end" 255
                          "form_digest" "md5:bb"
                          "abs_path" "/tmp/a.lisp")))
      (let ((token (let ((*print-base* 16) (*print-radix* t))
                     (format-edit-guard-token guard))))
        (ok (search "|26|255|" token) "26 and 255, not 1A and FF")
        (let ((parsed (parse-edit-guard-token token)))
          (ok (eql 26 (gethash "form_start" parsed)))
          (ok (eql 255 (gethash "form_end" parsed)))))))
  (testing "a guard missing a field prints no token at all"
    (ok (null (format-edit-guard-token
               (make-ht "version" 1 "form_start" 1 "form_end" 2
                        "abs_path" "/tmp/x.lisp")))
        "a partial token would be refused over a field its holder never saw")
    (ok (null (format-edit-guard-token nil)))))

(deftest edit-guard-token-is-accepted-where-the-guard-object-is
  (testing "a token stands in for the object, and a stale one is refused"
    (with-temp-file
     "tests/tmp/guard-token-accepted.lisp"
     (format nil "(defun target () :old)~%")
     (lambda (path)
       (let ((token (format-edit-guard-token (%edit-guard-for path "defun" "target"))))
         (ok (eq :ok (%guarded-edit-outcome path "target" token))
             "the token is accepted exactly as the guard object is")
         (ok (search ":new" (uiop:read-file-string path))
             "and the edit really happened")
         (let ((after-edit (uiop:read-file-string path)))
           (multiple-value-bind (kind payload)
               (%guarded-edit-outcome path "target" token)
             (ok (eq :conflict kind) "reusing the now-stale token is refused")
             (ok (search "file_digest" (or (%conflict-field payload :reason) ""))
                 "on the same check the stale object fails"))
           (ok (string= after-edit (uiop:read-file-string path))
               "and the refused edit left the file byte-identical")))))))

(deftest edit-guard-token-that-cannot-be-read-refuses-the-edit
  (testing "a malformed token conflicts instead of quietly editing unguarded"
    ;; Returning NIL for a token that cannot be read would turn a guarded call
    ;; into an unguarded one -- the single outcome a caller that passed a guard
    ;; must never get.
    (with-temp-file
     "tests/tmp/guard-token-malformed.lisp"
     (format nil "(defun target () :old)~%")
     (lambda (path)
       (let ((before (uiop:read-file-string path)))
         (dolist (token '(""
                          "1|md5:aa|2|3|md5:bb"
                          "x|md5:aa|1|2|md5:bb|/tmp/a.lisp"
                          "1|md5:aa|1|2z|md5:bb|/tmp/a.lisp"
                          "1||1|2|md5:bb|/tmp/a.lisp"
                          "1|md5:aa|1|2|md5:bb|"))
           (multiple-value-bind (kind payload)
               (%guarded-edit-outcome path "target" token)
             (ok (eq :conflict kind)
                 (format nil "~S is refused as a guard conflict" token))
             (ok (search "malformed" (or (%conflict-field payload :reason) ""))
                 "and the reason says the token could not be read")))
         (ok (string= before (uiop:read-file-string path))
             "no malformed token wrote anything"))))))

(deftest lisp-edit-form-guard-reports-a-conflict-when-the-lookup-fails
  (testing "the target renamed after the guard was issued is a conflict, not \"not found\""
    (with-temp-file "tests/tmp/edit-form-guard-renamed.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target"))
              (before nil))
          (with-open-file (out path :direction :output :if-exists :supersede)
            (write-string "(defun renamed () :old)\n" out))
          (setf before (fs-read-file path))
          (multiple-value-bind (kind payload) (%guarded-edit-outcome path "target" guard)
            (ok (eq kind :conflict) (format nil "~A: ~A" kind payload))
            (ok (search "file_digest" (%conflict-field payload :reason)))
            (ok (equal (gethash "file_digest" guard) (%conflict-field payload :expected)))
            (ok (not (equal (%conflict-field payload :expected) (%conflict-field payload :actual))))
            (ok (string= before (fs-read-file path))))))))
  (testing "the target deleted after the guard was issued is a conflict"
    (with-temp-file "tests/tmp/edit-form-guard-deleted.lisp"
        "(defun keep () :ok)\n\n(defun target () :old)\n"
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target"))
              (before nil))
          (with-open-file (out path :direction :output :if-exists :supersede)
            (write-string "(defun keep () :ok)\n" out))
          (setf before (fs-read-file path))
          (multiple-value-bind (kind payload) (%guarded-edit-outcome path "target" guard)
            (ok (eq kind :conflict) (format nil "~A: ~A" kind payload))
            (ok (search "file_digest" (%conflict-field payload :reason)))
            (ok (equal (gethash "file_digest" guard) (%conflict-field payload :expected)))
            (ok (not (equal (%conflict-field payload :expected) (%conflict-field payload :actual))))
            (ok (string= before (fs-read-file path))))))))
  (testing "a second definition of the same name added afterwards is a conflict, not ambiguity"
    (with-temp-file "tests/tmp/edit-form-guard-became-ambiguous.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target"))
              (before nil))
          (with-open-file (out path :direction :output :if-exists :supersede)
            (write-string "(defun target () :a)\n\n(defun target () :b)\n" out))
          (setf before (fs-read-file path))
          (multiple-value-bind (kind payload) (%guarded-edit-outcome path "target" guard)
            (ok (eq kind :conflict) (format nil "~A: ~A" kind payload))
            (ok (search "file_digest" (%conflict-field payload :reason)))
            (ok (equal (gethash "file_digest" guard) (%conflict-field payload :expected)))
            (ok (not (equal (%conflict-field payload :expected) (%conflict-field payload :actual))))
            (ok (string= before (fs-read-file path))))))))
  (testing "a file made unparseable after the guard is a conflict, and nothing is written"
    (with-temp-file "tests/tmp/edit-form-guard-became-unparseable.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target"))
              (before nil))
          (with-open-file (out path :direction :output :if-exists :supersede)
            (write-string "(defun target () :old)\n\n(defun broken (\n" out))
          (setf before (fs-read-file path))
          (multiple-value-bind (kind payload) (%guarded-edit-outcome path "target" guard)
            (ok (eq kind :conflict) (format nil "~A: ~A" kind payload))
            (ok (search "file_digest" (%conflict-field payload :reason)))
            (ok (equal (gethash "file_digest" guard) (%conflict-field payload :expected)))
            (ok (not (equal (%conflict-field payload :expected) (%conflict-field payload :actual))))
            (ok (string= before (fs-read-file path))))))))
  (testing "an unchanged file still gives the plain \"not found\" error, never a conflict"
    (with-temp-file "tests/tmp/edit-form-guard-unchanged-not-found.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target"))
              (before (fs-read-file path)))
          (multiple-value-bind (kind payload)
              (%guarded-edit-outcome path "no-such-function" guard)
            (ok (eq kind :plain) (format nil "~A: ~A" kind payload))
            (ok (search "not found" payload))
            (ok (string= before (fs-read-file path))))))))
  (testing "an unchanged file still gives the plain \"Multiple matches\" error"
    (with-temp-file "tests/tmp/edit-form-guard-unchanged-ambiguous.lisp"
        "(defun keep () :ok)\n\n(defun target () :a)\n\n(defun target () :b)\n"
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "keep"))
              (before (fs-read-file path)))
          (multiple-value-bind (kind payload) (%guarded-edit-outcome path "target" guard)
            (ok (eq kind :plain) (format nil "~A: ~A" kind payload))
            (ok (search "Multiple matches" payload))
            (ok (string= before (fs-read-file path)))))))))

(deftest lisp-edit-form-guard-applies-to-delete-and-inserts
  (testing "delete honors a fresh guard and rejects a stale one"
    (with-temp-file "tests/tmp/edit-form-guard-delete.lisp"
        "(defun keep () :ok)\n\n(defun target () :old)\n"
      (lambda (path)
        (let ((stale-guard (%edit-guard-for path "defun" "target")))
          (with-open-file (out path :direction :output :if-exists :supersede)
            (write-string "(defun keep () :ok)\n\n(defun target () :changed)\n" out))
          (let ((before (fs-read-file path))
                (raised nil))
            (handler-case
                (lisp-edit-form :file-path path
                                :form-type "defun"
                                :form-name "target"
                                :operation "delete"
                                :guard stale-guard)
              (edit-guard-conflict-error () (setf raised t)))
            (ok raised)
            (ok (string= before (fs-read-file path))))
          (let ((fresh-guard (%edit-guard-for path "defun" "target")))
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "delete"
                            :guard fresh-guard)
            (ok (null (search "(defun target" (fs-read-file path))))
            (ok (search "(defun keep" (fs-read-file path))))))))
  (testing "insert_before honors a fresh guard and rejects a stale one"
    (with-temp-file "tests/tmp/edit-form-guard-insert-before.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let ((stale-guard (%edit-guard-for path "defun" "target")))
          (with-open-file (out path :direction :output :if-exists :supersede)
            (write-string "(defun target () :changed)\n" out))
          (let ((before (fs-read-file path))
                (raised nil))
            (handler-case
                (lisp-edit-form :file-path path
                                :form-type "defun"
                                :form-name "target"
                                :operation "insert_before"
                                :content "(defun helper () :h)"
                                :guard stale-guard)
              (edit-guard-conflict-error () (setf raised t)))
            (ok raised)
            (ok (string= before (fs-read-file path))))
          (let ((fresh-guard (%edit-guard-for path "defun" "target")))
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "insert_before"
                            :content "(defun helper () :h)"
                            :guard fresh-guard)
            (ok (search "defun helper" (fs-read-file path))))))))
  (testing "insert_after honors a fresh guard and rejects a stale one"
    (with-temp-file "tests/tmp/edit-form-guard-insert-after.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let ((stale-guard (%edit-guard-for path "defun" "target")))
          (with-open-file (out path :direction :output :if-exists :supersede)
            (write-string "(defun target () :changed)\n" out))
          (let ((before (fs-read-file path))
                (raised nil))
            (handler-case
                (lisp-edit-form :file-path path
                                :form-type "defun"
                                :form-name "target"
                                :operation "insert_after"
                                :content "(defun helper () :h)"
                                :guard stale-guard)
              (edit-guard-conflict-error () (setf raised t)))
            (ok raised)
            (ok (string= before (fs-read-file path))))
          (let ((fresh-guard (%edit-guard-for path "defun" "target")))
            (lisp-edit-form :file-path path
                            :form-type "defun"
                            :form-name "target"
                            :operation "insert_after"
                            :content "(defun helper () :h)"
                            :guard fresh-guard)
            (ok (search "defun helper" (fs-read-file path)))))))))

(deftest conditional-source-document-guard-and-crlf
  (let* ((crlf (format nil "~C~%" #\Return))
         (prefix (format nil ";; 日本語~A#+(and) " crlf))
         (suffix (format nil "~A#+(or) (defun target () 0)~A" crlf crlf))
         (before (octets prefix "(defun target () 1)" suffix))
         (after (octets prefix "(defun target () 2)" suffix)))
    (with-octet-file "tests/tmp/doc-guard.lisp" before
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target")))
          (flet ((replace-target (dry-run)
                   (lisp-edit-form :file-path path :operation "replace"
                                   :form-type "defun" :form-name "target"
                                   :content "(defun target () 2)"
                                   :guard guard :dry-run dry-run)))
            (ok (gethash "would_change" (replace-target t)))
            (ok (equalp before (file-octets path)))
            (replace-target nil)
            (ok (equalp after (file-octets path)))
            (dolist (dry-run '(t nil))
              (ok (handler-case (progn (replace-target dry-run) nil)
                    (edit-guard-conflict-error () t)))
              (ok (equalp after (file-octets path))))))))))

(deftest lisp-edit-form-guard-applies-to-dry-run-and-guardless-calls
  (testing "dry_run runs the same guard validation as a real write"
    (with-temp-file "tests/tmp/edit-form-guard-dry-run.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (let ((stale-guard (%edit-guard-for path "defun" "target")))
          (with-open-file (out path :direction :output :if-exists :supersede)
            (write-string "(defun target () :changed)\n" out))
          (let ((before (fs-read-file path))
                (raised nil))
            (handler-case
                (lisp-edit-form :file-path path
                                :form-type "defun"
                                :form-name "target"
                                :operation "replace"
                                :content "(defun target () :new)"
                                :dry-run t
                                :guard stale-guard)
              (edit-guard-conflict-error () (setf raised t)))
            (ok raised)
            (ok (string= before (fs-read-file path))))
          (let* ((fresh-guard (%edit-guard-for path "defun" "target"))
                 (result (lisp-edit-form :file-path path
                                         :form-type "defun"
                                         :form-name "target"
                                         :operation "replace"
                                         :content "(defun target () :new)"
                                         :dry-run t
                                         :guard fresh-guard))
                 (before-dry-run (fs-read-file path)))
            (ok (hash-table-p result))
            (ok (gethash "would_change" result))
            (ok (string= before-dry-run (fs-read-file path))))))))
  (testing "omitting guard keeps the pre-guard behavior"
    (with-temp-file "tests/tmp/edit-form-no-guard.lisp"
        "(defun target () :old)\n"
      (lambda (path)
        (lisp-edit-form :file-path path
                        :form-type "defun"
                        :form-name "target"
                        :operation "replace"
                        :content "(defun target () :new)"
                        :guard nil)
        (ok (search ":new" (fs-read-file path)))))))

(deftest lisp-edit-form-guard-respects-the-read-limit
  (testing "a guarded edit over the read limit is refused with the read-limit message"
    (with-temp-file "tests/tmp/edit-form-guard-over-limit.lisp"
        (%sized-lisp-source (+ *fs-read-max-bytes* 100))
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target"))
              (before (fs-read-file path))
              (kind nil)
              (message nil))
          (handler-case
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "target"
                              :operation "replace"
                              :content "(defun target () :new)"
                              :guard guard)
            (edit-guard-conflict-error () (setf kind :conflict))
            (error (e) (setf kind :plain message (princ-to-string e))))
          (ok (eq kind :plain))
          (ok (and message (search "exceeds the read limit" message)))
          (ok (string= before (fs-read-file path)))))))
  (testing "a guarded edit just under the read limit still works"
    (with-temp-file "tests/tmp/edit-form-guard-under-limit.lisp"
        (%sized-lisp-source (1- *fs-read-max-bytes*))
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target")))
          (lisp-edit-form :file-path path
                          :form-type "defun"
                          :form-name "target"
                          :operation "replace"
                          :content "(defun target () :new)"
                          :guard guard)
          (ok (search ":new" (fs-read-file path))))))))

(deftest lisp-edit-form-guard-refuses-a-file-that-is-not-valid-utf-8
  (testing "an invalid byte outside the edited form is refused, never rewritten"
    (with-octet-file "tests/tmp/edit-form-guard-invalid-utf8.lisp"
        (octets (format nil "(defun target () :old)~%~%;; caf") #(233) (format nil "~%"))
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target"))
              (before (file-octets path))
              (kind nil)
              (message nil))
          (handler-case
              (lisp-edit-form :file-path path
                              :form-type "defun"
                              :form-name "target"
                              :operation "replace"
                              :content "(defun target () :new)"
                              :guard guard)
            (edit-guard-conflict-error () (setf kind :conflict))
            (error (e) (setf kind :plain message (princ-to-string e))))
          (ok (eq kind :plain) "a plain refusal: an undecodable file is not a guard conflict")
          (ok (and message (search "UTF-8" message)) message)
          (ok (equalp before (file-octets path))
              "every byte is intact, the invalid one included")))))
  (testing "a valid UTF-8 file with multibyte characters still edits"
    (with-octet-file "tests/tmp/edit-form-guard-valid-utf8.lisp"
        (octets (format nil "(defun target () :old)~%~%;; caf~C~%" (code-char 233)))
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "target")))
          (lisp-edit-form :file-path path
                          :form-type "defun"
                          :form-name "target"
                          :operation "replace"
                          :content "(defun target () :new)"
                          :guard guard)
          (let ((after (fs-read-file path)))
            (ok (search ":new" after))
            (ok (search (format nil "caf~C" (code-char 233)) after)
                "the multibyte comment came through unharmed")))))))

(defparameter *parallel-wait-seconds* 30
  "Seconds RUN-IN-PARALLEL waits at the barrier and for each thread to finish.
Long enough that a loaded machine never trips it, short enough that a deadlock
regression fails the suite instead of hanging it.")

(defun run-in-parallel (thunk-a thunk-b)
  "Run THUNK-A and THUNK-B in two threads released together and return their
two primary values as a list.

The release is a two-party semaphore barrier -- each thread signals its own
semaphore and then waits for the other's -- so neither thunk starts until both
threads are running. No SLEEP and no timing assumption: the barrier is the
synchronisation.

A thunk that fails contributes the SERIOUS-CONDITION it signalled, not only an
ERROR, so a non-ERROR failure in one thread cannot leave the other unjoined.
Each thread signals a shared completion semaphore from an UNWIND-PROTECT and
this function waits on that instead of blocking in JOIN-THREAD, so a thread
still running after *PARALLEL-WAIT-SECONDS* leaves :DID-NOT-FINISH in its slot
and is then destroyed and joined, so a deadlock regression fails the calling
test rather than hanging the suite, and no thread outlives this call. Callers
must treat :DID-NOT-FINISH as a failure."
  (let ((a-ready (make-semaphore))
        (b-ready (make-semaphore))
        (finished (make-semaphore))
        (results (make-array 2 :initial-element :did-not-finish))
        ;; A new thread sees only global values, and the root the test set
        ;; may be a binding: run-tests runs a suite on a deadline thread that
        ;; binds *PROJECT-ROOT*, so a SETF of it stays there.
        (root cl-mcp/src/project-root:*project-root*)
        (defaults *default-pathname-defaults*))
    (flet ((runner (index mine theirs thunk)
             (lambda ()
               (let ((cl-mcp/src/project-root:*project-root* root)
                     (*default-pathname-defaults* defaults))
                 (unwind-protect
                      (progn
                        (signal-semaphore mine)
                        (wait-on-semaphore theirs :timeout *parallel-wait-seconds*)
                        (setf (aref results index)
                              (handler-case (funcall thunk)
                                (serious-condition (c) c))))
                   (signal-semaphore finished))))))
      (let ((threads (list (make-thread (runner 0 a-ready b-ready thunk-a)
                                        :name "cl-mcp-edit-lock-test-a")
                           (make-thread (runner 1 b-ready a-ready thunk-b)
                                        :name "cl-mcp-edit-lock-test-b"))))
        (let ((finished-p
                (and (wait-on-semaphore finished :timeout *parallel-wait-seconds*)
                     (wait-on-semaphore finished :timeout *parallel-wait-seconds*))))
          ;; Reap every thread before returning, whichever way the wait ended:
          ;; a thread still running would keep writing files into the rest of
          ;; the suite.  One that timed out is destroyed first, which unwinds
          ;; it and releases any lock it holds, and JOIN-THREAD on a destroyed
          ;; thread signals, so the join is guarded.
          (dolist (thread threads)
            (unless finished-p
              (when (thread-alive-p thread)
                (ignore-errors (destroy-thread thread))))
            (ignore-errors (join-thread thread))))))
    (coerce results 'list)))

(defun %concurrent-guarded-edit-verdict (rounds)
  "Run ROUNDS rounds of two threads editing one form of one file with the SAME
edit_guard and different replacement text, and return NIL when every round
behaved. A non-NIL return describes the first round that did not, and the loop
stops there, so a round that deadlocks costs one RUN-IN-PARALLEL timeout
rather than ROUNDS of them.

Expected in every round: exactly one call returns, the other signals
EDIT-GUARD-CONFLICT-ERROR because the first already rewrote the file out from
under its guard, and the file holds the winner's text alone and still parses.

Without the per-file lock held across read -> guard -> write, both calls can
read the same original, both find the guard valid, and both write -- the
loser's text disappearing with no conflict reported anywhere."
  (let ((verdict nil))
    (dotimes (round rounds verdict)
      (when verdict (return verdict))
      (with-temp-file "tests/tmp/edit-form-lock-concurrent.lisp"
          (format nil "(defun target () :old)~%")
        (lambda (path)
          (let* ((guard (%edit-guard-for path "defun" "target"))
                 (results (run-in-parallel
                           (lambda ()
                             (lisp-edit-form :file-path path :form-type "defun"
                                             :form-name "target" :operation "replace"
                                             :content "(defun target () :from-a)"
                                             :guard guard))
                           (lambda ()
                             (lisp-edit-form :file-path path :form-type "defun"
                                             :form-name "target" :operation "replace"
                                             :content "(defun target () :from-b)"
                                             :guard guard))))
                 (conflicts (count-if (lambda (r)
                                        (typep r 'edit-guard-conflict-error))
                                      results))
                 (others (remove-if-not
                          (lambda (r)
                            (and (typep r 'serious-condition)
                                 (not (typep r 'edit-guard-conflict-error))))
                          results))
                 (after (fs-read-file path))
                 (has-a (search ":from-a" after))
                 (has-b (search ":from-b" after)))
            (cond ((member :did-not-finish results)
                   (setf verdict (list round :did-not-finish)))
                  (others
                   (setf verdict (list round :unexpected-error
                                       (princ-to-string (first others)))))
                  ((/= conflicts 1)
                   (setf verdict (list round :conflicts conflicts after)))
                  ((not (or has-a has-b))
                   (setf verdict (list round :no-winner after)))
                  ((and has-a has-b)
                   (setf verdict (list round :both-written after)))
                  ((not (eql 1 (ignore-errors
                                (length (parse-top-level-forms after)))))
                   (setf verdict (list round :does-not-parse after))))))))))

(deftest lisp-edit-form-concurrent-guarded-edits-let-exactly-one-win
  (testing "two edits sharing one guard: one writes, the other gets the conflict"
    (let ((verdict (%concurrent-guarded-edit-verdict 15)))
      (ok (null verdict)
          (if verdict
              (format nil "round ~S: ~A" (first verdict) (rest verdict))
              "every round: one winner, one edit_guard conflict, a file that parses")))))

(deftest recovery-instruction-names-a-path-fs-write-file-resolves
  (testing "a broken file under a bracketed directory is given a usable path"
    ;; The instruction is fs-write-file's path argument, and fs-write-file
    ;; resolves its argument natively.  NAMESTRING escaped [ and ] for the
    ;; pathname reader, so the sentence named a path that tool would resolve to
    ;; a differently-named directory -- the one round trip this text exists to
    ;; start.
    (let* ((root (system-source-directory :cl-mcp))
           (dir (uiop:parse-native-namestring
                 (format nil "~Atests/tmp/recovedit[br]/" (uiop:native-namestring root))
                 :ensure-directory t))
           (file (merge-pathnames (uiop:parse-native-namestring "broken.lisp") dir))
           (text (format nil "(defun a ()~%  (list 1)~%")))
      (ensure-directories-exist dir)
      (unwind-protect
           (progn
             (with-open-file (out file :direction :output :if-exists :supersede)
               (write-string text out))
             (let* ((cl-mcp/src/project-root:*project-root* root)
                    (cause (handler-case
                               (progn (cl-mcp/src/cst:parse-top-level-forms text) nil)
                             (error (e) e)))
                    (message (file-unparseable-message
                              (make-file-unparseable-condition (truename file) text cause))))
               (ok (search "fs-write-file (path=\"tests/tmp/recovedit[br]/broken.lisp\""
                           message)
                   (format nil "the path must be the one on disk; message was ~S" message))))
        (ignore-errors (delete-file file))
        (ignore-errors (uiop:delete-empty-directory dir))))))

;;; Issue #189: insert_before and insert_after take several top-level forms.

(defparameter +block-anchor-file+ (format nil "(defun a () 1)~%~%(defun z () 26)~%")
  "A two-form file the multi-form insert tests put their blocks between.")

(defun %insert-block (path operation anchor content &rest options)
  "Call lisp-edit-form's OPERATION with CONTENT at the defun ANCHOR in PATH.
Return the condition it signals, or NIL when it succeeds."
  (handler-case
      ;; Normalizing unless OPTIONS say otherwise: these tests are about how a
      ;; block's gaps are normalized (issue #326 made it opt-in).
      (progn (apply #'lisp-edit-form :file-path path :form-type "defun"
                    :form-name anchor :operation operation :content content
                    (append options '(:normalize-blank-lines t)))
             nil)
    (error (e) e)))

(deftest lisp-edit-form-inserts-several-forms-in-order
  (testing "insert_after puts the block after the anchor, in the order given"
    (with-temp-file "tests/tmp/multi-insert-after.lisp" +block-anchor-file+
      (lambda (path)
        (ok (null (%insert-block path "insert_after" "a"
                                 (format nil "(defun b () 2)~%(defun c () 3)"))))
        (ok (string= (format nil "(defun a () 1)~%~%(defun b () 2)~%~%(defun c () 3)~%~%~
                                  (defun z () 26)~%")
                     (fs-read-file path))))))
  (testing "insert_before puts the block before the anchor, in the order given"
    (with-temp-file "tests/tmp/multi-insert-before.lisp" +block-anchor-file+
      (lambda (path)
        (ok (null (%insert-block path "insert_before" "z"
                                 (format nil "(defun b () 2)~%~%(defun c () 3)"))))
        (ok (string= (format nil "(defun a () 1)~%~%(defun b () 2)~%~%(defun c () 3)~%~%~
                                  (defun z () 26)~%")
                     (fs-read-file path)))))))

(deftest lisp-edit-form-block-keeps-comments-where-they-are
  (testing "an end-of-line comment, a comment between forms and one after the last stay put"
    (with-temp-file "tests/tmp/multi-insert-comments.lisp" (format nil "(defun a () 1)~%")
      (lambda (path)
        (ok (null (%insert-block path "insert_after" "a"
                                 (format nil "(defun b () 2) ; about b~%;; about c~%~
                                              (defun c () 3)~%;; the end"))))
        (ok (string= (format nil "(defun a () 1)~%~%(defun b () 2) ; about b~%~%;; about c~%~
                                  (defun c () 3)~%;; the end~%")
                     (fs-read-file path)))))))

(deftest lisp-edit-form-block-keeps-end-of-line-block-comments
  (testing "a #| |# comment on a form's line stays on that line (PR #190 review)"
    (with-temp-file "tests/tmp/multi-insert-eol-block.lisp" (format nil "(defun a () 1)~%")
      (lambda (path)
        (ok (null (%insert-block path "insert_after" "a"
                                 (format nil "(defun b () 2) #| about b |#~%(defun c () 3)"))))
        (ok (string= (format nil "(defun a () 1)~%~%(defun b () 2) #| about b |#~%~%~
                                  (defun c () 3)~%")
                     (fs-read-file path))))))
  (testing "a comment's own trailing spaces are comment text, not gap whitespace"
    ;; PR #190 review: only whitespace outside comments is normalised.
    (dolist (operation '("insert_after" "insert_before"))
      (with-temp-file "tests/tmp/multi-insert-comment-spaces.lisp" +block-anchor-file+
        (lambda (path)
          (ok (null (%insert-block path operation (if (string= operation "insert_after") "a" "z")
                                   (format nil "(defun b () 2) ; eol  ~%;; about c  ~%~
                                                (defun c () 3)"))))
          (ok (search (format nil "(defun b () 2) ; eol  ~%~%;; about c  ~%(defun c () 3)")
                      (fs-read-file path))
              operation)))))
  (testing "a block comment that starts on the form's line stays there whole"
    (with-temp-file "tests/tmp/multi-insert-eol-block-multiline.lisp"
        (format nil "(defun a () 1)~%")
      (lambda (path)
        (ok (null (%insert-block path "insert_after" "a"
                                 (format nil "(defun b () 2) #| one~%  two |#~%~%~%~
                                              (defun c () 3)"))))
        (ok (string= (format nil "(defun a () 1)~%~%(defun b () 2) #| one~%  two |#~%~%~
                                  (defun c () 3)~%")
                     (fs-read-file path)))))))

(deftest lisp-edit-form-block-normalizes-only-the-gaps-between-forms
  (testing "normalize_blank_lines true: gaps between forms, never inside a string"
    (with-temp-file "tests/tmp/multi-insert-normalize.lisp" (format nil "(defun a () 1)~%")
      (lambda (path)
        (ok (null (%insert-block path "insert_after" "a"
                                 (format nil "(defun b () \"x~%~%~% y\")~%~%~%~%(defun c () 3)"))))
        (ok (string= (format nil "(defun a () 1)~%~%(defun b () \"x~%~%~% y\")~%~%~
                                  (defun c () 3)~%")
                     (fs-read-file path))))))
  (testing "normalize_blank_lines false: the block is kept, the outer separation is today's"
    ;; No final newline in the file: a single-form insert adds the blank line
    ;; and the trailing newline even without normalization, and a block does
    ;; the same around itself.
    (with-temp-file "tests/tmp/multi-insert-preserve.lisp" "(defun a () 1)"
      (lambda (path)
        (ok (null (%insert-block path "insert_after" "a"
                                 (format nil "(defun b () 2)~%~%~%~%(defun c () 3)")
                                 :normalize-blank-lines nil)))
        (ok (string= (format nil "(defun a () 1)~%~%(defun b () 2)~%~%~%~%(defun c () 3)~%")
                     (fs-read-file path)))))))

(deftest lisp-edit-form-readable-block-is-not-repaired
  (testing "a block that reads is inserted as given, even where indentation disagrees"
    ;; Parinfer would move the dedented 2 out of the IF; the parens are
    ;; complete, so the block must go in exactly as written.
    (let ((block (format nil "(defun b (x)~%  (if x~%      1~%  2))~%~%(defun c () 3)")))
      (with-temp-file "tests/tmp/multi-insert-readable.lisp" (format nil "(defun a () 1)~%")
        (lambda (path)
          (multiple-value-bind (updated warning)
              (lisp-edit-form :file-path path :form-type "defun" :form-name "a"
                              :operation "insert_after" :content block)
            (declare (ignore updated))
            (ok (null warning) "no parinfer warning")
            (ok (search block (fs-read-file path)))))))))

(deftest lisp-edit-form-repairs-a-block-before-splitting-it
  (testing "a missing ) in the middle form is repaired as a block, then inserted"
    (with-temp-file "tests/tmp/multi-insert-repair.lisp" (format nil "(defun a () 1)~%")
      (lambda (path)
        (multiple-value-bind (updated warning)
            (lisp-edit-form :file-path path :form-type "defun" :form-name "a"
                            :operation "insert_after"
                            :content (format nil "(defun b () 2)~%~%(defun c ()~%  3~%~%~
                                                  (defun d () 4)"))
          (declare (ignore updated))
          (ok (stringp warning) "the repair is reported")
          (let ((text (fs-read-file path)))
            (ok (search (format nil "(defun c ()~%  3)") text))
            (ok (search "(defun d () 4)" text)))))))
  (testing "a block the repair cannot turn into complete forms is refused, file unchanged"
    (with-temp-file "tests/tmp/multi-insert-unrepairable.lisp" +block-anchor-file+
      (lambda (path)
        (ok (%insert-block path "insert_after" "a"
                           (format nil "(defun b () 2)~%(defun c () #<)")))
        (ok (string= +block-anchor-file+ (fs-read-file path)))))))

(deftest lisp-edit-form-block-fails-as-a-whole
  (testing "a block whose last form does not read writes nothing"
    (with-temp-file "tests/tmp/multi-insert-late-failure.lisp" +block-anchor-file+
      (lambda (path)
        (ok (%insert-block path "insert_after" "a"
                           (format nil "(defun b () 2)~%(defun c () 3)~%~
                                        (defun d () #?x)")))
        (ok (string= +block-anchor-file+ (fs-read-file path))))))
  (testing "a stale guard refuses a block, file unchanged"
    (with-temp-file "tests/tmp/multi-insert-guard.lisp" +block-anchor-file+
      (lambda (path)
        (let ((guard (%edit-guard-for path "defun" "a")))
          (fs-write-file "tests/tmp/multi-insert-guard.lisp"
                         (format nil "(defun a () 100)~%~%(defun z () 26)~%"))
          (ok (typep (%insert-block path "insert_after" "a"
                                    (format nil "(defun b () 2)~%(defun c () 3)")
                                    :guard guard)
                     'edit-guard-conflict-error))
          (ok (string= (format nil "(defun a () 100)~%~%(defun z () 26)~%")
                       (fs-read-file path))))))))

(deftest lisp-edit-form-block-under-a-custom-readtable
  (handler-case
      (progn
        (unless (%try-load :cl-interpol) (error "not available"))
        (testing "a later half the repair can fix is repaired and inserted"
          (with-temp-file "tests/tmp/multi-insert-interpol.lisp" (format nil "(defun a () 1)~%")
            (lambda (path)
              (ok (null (%insert-block path "insert_after" "a"
                                       (format nil "(defun b (x) #?\"hi ${x}\")~%~%~
                                                    (defun c ()~%  3~%~%(defun d () 4)")
                                       :readtable :interpol-syntax)))
              (let ((text (fs-read-file path)))
                (ok (search "#?\"hi ${x}\"" text))
                (ok (search (format nil "(defun c ()~%  3)") text))
                (ok (search "(defun d () 4)" text))))))
        (testing "a readtable that keeps whitespace plain still gets its gaps normalised"
          (with-temp-file "tests/tmp/multi-insert-interpol-gaps.lisp"
              (format nil "(defun a () 1)~%")
            (lambda (path)
              (ok (null (%insert-block path "insert_after" "a"
                                       (format nil "(defun b (x) #?\"hi ${x}\")~%~%~%~%~
                                                    (defun c () 3)")
                                       :readtable :interpol-syntax)))
              (ok (search (format nil "#?\"hi ${x}\")~%~%(defun c () 3)")
                          (fs-read-file path))))))
        (testing "a later half still malformed is refused; the first half is not inserted"
          (with-temp-file "tests/tmp/multi-insert-interpol-bad.lisp" +block-anchor-file+
            (lambda (path)
              (ok (%insert-block path "insert_after" "a"
                                 (format nil "(defun b (x) #?\"hi ${x}\")~%(defun c () #<)")
                                 :readtable :interpol-syntax))
              (ok (string= +block-anchor-file+ (fs-read-file path)))))))
    (error ()
      (skip "cl-interpol not available"))))

(deftest lisp-edit-form-block-gaps-kept-where-whitespace-is-not-plain
  (handler-case
      (progn
        (unless (%try-load :named-readtables) (error "not available"))
        ;; Tab is a single escape here: not a macro character, yet not
        ;; whitespace either.  <Tab>1 reads as the symbol |1|, and dropping
        ;; the Tab would turn it into the number 1 (PR #190 review).
        (let* ((name :cl-mcp-test-tab-escape)
               (make (find-symbol "MAKE-READTABLE" :named-readtables))
               (find (find-symbol "FIND-READTABLE" :named-readtables))
               (readtable (or (funcall find name)
                              (funcall make name :merge '(:standard)))))
          (set-syntax-from-char #\Tab #\\ readtable)
          (with-temp-file "tests/tmp/multi-insert-tab-escape.lisp" (format nil "(defun a () 1)~%")
            (lambda (path)
              (ok (null (%insert-block path "insert_after" "a"
                                       (format nil "(defun b () 2)~%~C1~%(defun c () 3)" #\Tab)
                                       :readtable name)))
              (ok (search (format nil "~%~C1~%" #\Tab) (fs-read-file path))
                  "the Tab before 1 is kept, so it still reads as a symbol")))))
    (error (e)
      (skip (format nil "named-readtables not available: ~A" e)))))

(deftest lisp-edit-form-dry-run-previews-the-whole-block
  (testing "dry_run shows every form of the block and writes nothing"
    (with-temp-file "tests/tmp/multi-insert-dry-run.lisp" +block-anchor-file+
      (lambda (path)
        (let ((result (lisp-edit-form :file-path path :normalize-blank-lines t :form-type "defun" :form-name "a"
                                      :operation "insert_after" :dry-run t
                                      :content (format nil "(defun b () 2)~%(defun c () 3)"))))
          (ok (string= (format nil "(defun b () 2)~%~%(defun c () 3)")
                       (gethash "preview_form" result)))
          (ok (eql 2 (gethash "forms" result)))
          (ok (string= +block-anchor-file+ (fs-read-file path))))))))

(deftest lisp-edit-form-adds-helpers-before-a-rename
  (with-temp-file "tests/tmp/edit-helpers-before-rename.lisp"
      (format nil "(defun old () 0)~%")
    (lambda (path)
      (let* ((before (file-octets path))
             (new "(defun fresh () (helper))")
             (helpers (format nil "(defun helper () (other))~%(defun other () 1)"))
             (both (format nil "~A~%~%~A" new helpers))
             (state (cl-mcp/src/state:make-state))
             (guard (format-edit-guard-token (%edit-guard-for path "defun" "old"))))
        (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
        (flet ((edit (op content &key dry-run token)
                 (let ((args (make-ht "file_path" path "form_type" "defun" "form_name" "old"
                                      "operation" op "content" content)))
                   (when dry-run (setf (gethash "dry_run" args) t))
                   (when token (setf (gethash "guard_token" args) token))
                   (gethash "result"
                            (cl-mcp/src/lisp-edit-form::lisp-edit-form-handler state 1 args)))))
          (dolist (dry-run '(nil t))
            (let* ((reply (edit "replace" both :dry-run dry-run))
                   (data (gethash "remediation" reply))
                   (message (gethash "text" (aref (gethash "content" reply) 0))))
              (ok (gethash "isError" reply))
              (ok (equal "multiple_forms_not_supported" (gethash "code" data)))
              (ok (equalp #("insert_after" "replace") (gethash "rename_operation_sequence" data)))
              (ok (search "insert_before" message))
              (ok (search "insert_after" message))
              (ok (search "original" message))
              (ok (search "guard" message))
              (ok (equalp before (file-octets path)))))
          (let ((preview (edit "insert_after" helpers :dry-run t :token guard)))
            (ok (eql 2 (gethash "forms" preview)))
            (ok (equalp before (file-octets path))))
          (ok (eql 2 (gethash "forms" (edit "insert_after" helpers :token guard))))
          (let ((inserted (file-octets path)))
            (ok (gethash "conflict" (edit "replace" new :token guard)))
            (ok (equalp inserted (file-octets path))))
          (let ((token (format-edit-guard-token (%edit-guard-for path "defun" "old"))))
            (ok (gethash "would_change" (edit "replace" new :token token))))
          (ok (equal (format nil "~A~%" both) (fs-read-file path))))))))

(defun %replace-for-next-edit (path content &key dry-run)
  "Replace defun old in PATH through the tool and return its result and text."
  (let ((state (cl-mcp/src/state:make-state))
        (args (make-ht "file_path" path "form_type" "defun" "form_name" "old"
                       "operation" "replace" "content" content)))
    (when dry-run (setf (gethash "dry_run" args) t))
    (let* ((reply (cl-mcp/src/lisp-edit-form::lisp-edit-form-handler state 1 args))
           (result (gethash "result" reply)))
      (ok (and result (not (gethash "isError" result))))
      (values result (gethash "text" (aref (gethash "content" result) 0))))))

(deftest lisp-edit-form-replacement-identifies-the-next-target
  (with-temp-file "tests/tmp/edit-next-target.lisp"
      (format nil "(defun old () 0)~%~%(defun last-one () 3)~%")
    (lambda (path)
      (let ((before (file-octets path))
            (new "(defmacro fresh () 1)")
            (helper "(defun helper () 2)"))
        (let ((preview (%replace-for-next-edit path new :dry-run t)))
          (ng (gethash "next_target" preview))
          (ok (equal "old" (gethash "form_name" (gethash "target" preview))))
          (ok (equalp before (file-octets path))))
        (multiple-value-bind (result text) (%replace-for-next-edit path new)
          (let ((next (gethash "next_target" result)))
            (ok (equal "defun" (gethash "form_type" result)))
            (ok (equal "old" (gethash "form_name" result)))
            (ok (search "defmacro" text))
            (ok (search "fresh" text))
            (ok (hash-table-p next))
            (when next
              (ok (equal path (gethash "file_path" next)))
              (ok (equal "defmacro" (gethash "form_type" next)))
              (ok (equal "fresh" (gethash "form_name" next)))
              (setf (gethash "operation" next) "insert_after"
                    (gethash "content" next) helper)
              (let ((state (cl-mcp/src/state:make-state)))
                (ok (gethash "result"
                             (cl-mcp/src/lisp-edit-form::lisp-edit-form-handler state 2 next))))
              (ok (equal (format nil "~A~%~%~A~%~%(defun last-one () 3)~%" new helper)
                         (fs-read-file path))))))))))

(deftest lisp-edit-form-replacement-needs-a-unique-target
  (dolist (content '("(defun taken () 1)" ";; removed" "(progn (defun inner () 1))"))
    (with-temp-file "tests/tmp/edit-ambiguous-target.lisp"
        (format nil "(defun old () 0)~%(defun taken () 2)~%")
      (lambda (path)
        (multiple-value-bind (result text) (%replace-for-next-edit path content)
          (ok (gethash "would_change" result))
          (ng (gethash "next_target" result))
          (ok (search "lisp-read-file" text))
          (ok (equal (format nil "~A~%(defun taken () 2)~%" content)
                     (fs-read-file path))))))))

(deftest lisp-edit-form-replacement-rejects-an-ambiguous-index-hint
  ;; The spelling is both the new top-level name and an index into a wrapper.
  (with-temp-file "tests/tmp/edit-indexed-target.lisp"
      (format nil "(defun old () 0)~%(progn (defun fresh () 2))~%")
    (lambda (path)
      (multiple-value-bind (result text)
          (%replace-for-next-edit path "(defun fresh[0] () 1)")
        (ok (gethash "would_change" result))
        (ng (gethash "next_target" result))
        (ok (search "lisp-read-file" text))))))

(deftest lisp-edit-form-replacement-respects-method-specializers
  (with-temp-file "tests/tmp/edit-next-method.lisp"
      (format nil "(defun old () 0)~%(defmethod render ((x string)) x)~%")
    (lambda (path)
      (let* ((result (%replace-for-next-edit path "(defmethod render ((x integer)) x)"))
             (next (gethash "next_target" result)))
        (ok (and next (equal "defmethod" (gethash "form_type" next))))
        (ok (and next (equal "render ((x integer))" (gethash "form_name" next))))))))

(deftest lisp-edit-form-single-form-paths-are-unchanged
  (testing "a single-form dry run carries no forms count"
    (with-temp-file "tests/tmp/multi-insert-single.lisp" +block-anchor-file+
      (lambda (path)
        (let ((result (lisp-edit-form :file-path path :form-type "defun" :form-name "a"
                                      :operation "insert_after" :dry-run t
                                      :content "(defun b () 2)")))
          (ok (null (nth-value 1 (gethash "forms" result))))))))
  (testing "replace still refuses several forms, pointing at replace + insert_after"
    (with-temp-file "tests/tmp/multi-replace.lisp" +block-anchor-file+
      (lambda (path)
        (let ((condition (%insert-block path "replace" "a"
                                        (format nil "(defun a () 2)~%(defun b () 3)"))))
          (ok (typep condition 'cl-mcp/src/lisp-edit-form::multiple-top-level-forms-error))
          (ok (string= "replace_then_insert_after"
                       (gethash "action"
                                (cl-mcp/src/lisp-edit-form::%multiple-top-level-forms-error-data))))
          (ok (string= +block-anchor-file+ (fs-read-file path)))))))
  (testing "lisp-patch-form still refuses a patch that leaves two forms"
    (with-temp-file "tests/tmp/multi-patch.lisp" +block-anchor-file+
      (lambda (path)
        (ok (handler-case
                (progn (lisp-patch-form
                        :file-path path :form-type "defun" :form-name "a"
                        :old-text "1)" :new-text "1) (defun b () 2)")
                       nil)
              (error () t)))
        (ok (string= +block-anchor-file+ (fs-read-file path)))))))

(deftest lisp-edit-form-reader-pass-edits-like-standard-syntax
  ;; Issue #191: under the CL-reader pass a form's range ended past the
  ;; newline after it, so insert_after added a blank line and a replace
  ;; without normalisation joined the next form onto the same line.
  (let ((file (format nil "(defun a () 1)~%(defun b () 2)~%"))
        (readtables (if (%try-load :cl-interpol)
                        '(:standard :interpol-syntax)
                        '(:standard))))
    (flet ((edit (operation normalize readtable)
             (with-temp-file "tests/tmp/reader-pass-edit.lisp" file
               (lambda (path)
                 (apply #'lisp-edit-form :file-path path :form-type "defun" :form-name "a"
                        :operation operation :normalize-blank-lines normalize
                        :readtable readtable
                        (unless (string= operation "delete")
                          (list :content "(defun c () 3)")))
                 (fs-read-file path)))))
      (dolist (operation '("replace" "insert_before" "insert_after" "delete"))
        (dolist (normalize '(t nil))
          (let ((expected (edit operation normalize nil)))
            (dolist (readtable readtables)
              (ok (string= expected (edit operation normalize readtable))
                  (format nil "~A, normalize ~A, readtable ~S" operation normalize
                          readtable)))))))))

(deftest lisp-edit-form-guard-on-an-in-readtable-file
  ;; Both form_end and form_digest use the same extent. The guard must detect
  ;; a boundary that includes the following newline.
  (let ((file (format nil "(named-readtables:in-readtable :standard)~%~
                           (defun a () 1)~%(defun b () 2)~%")))
    (testing "a guard for the form's own range lets the edit through"
      (with-temp-file "tests/tmp/reader-pass-guard.lisp" file
        (lambda (path)
          (let ((guard (%edit-guard-for path "defun" "a")))
            (ok (null (%insert-block path "replace" "a" "(defun a () 10)" :guard guard)))
            (let ((text (fs-read-file path)))
              (ok (search "(defun a () 10)" text))
              (ok (search "(defun b () 2)" text)))))))
    (testing "a guard with the old boundary, one past the form, is refused"
      (with-temp-file "tests/tmp/reader-pass-guard-old.lisp" file
        (lambda (path)
          (let* ((guard (%edit-guard-for path "defun" "a"))
                 (snapshot (read-source-snapshot path))
                 (start (gethash "form_start" guard))
                 (old-end (1+ (gethash "form_end" guard))))
            (setf (gethash "form_end" guard) old-end
                  (gethash "form_digest" guard) (snapshot-range-digest snapshot start old-end))
            (ok (typep (%insert-block path "replace" "a" "(defun a () 10)" :guard guard)
                       'edit-guard-conflict-error))
            (ok (string= file (fs-read-file path)))))))))

(defun %edit-within (seconds &rest arguments)
  "Return what LISP-EDIT-FORM gives for ARGUMENTS -- its result, or the
condition it signalled -- or :TIMEOUT when it has not answered within SECONDS.
The edit runs on a thread of its own, destroyed on the way out whenever it is
still running, so a hang fails the test instead of the suite and leaves no
thread behind."
  (let* ((result nil)
         (thread (bordeaux-threads:make-thread
                  (lambda ()
                    (setf result (handler-case (apply #'lisp-edit-form arguments)
                                   (serious-condition (c) c))))
                  :name "lisp-edit-form-test-edit-within")))
    (unwind-protect
         (progn
           (loop repeat (round (* seconds 100))
                 while (bordeaux-threads:thread-alive-p thread)
                 do (sleep 0.01d0))
           (if (bordeaux-threads:thread-alive-p thread) :timeout result))
      (when (bordeaux-threads:thread-alive-p thread)
        (ignore-errors (bordeaux-threads:destroy-thread thread))))))

(deftest lisp-edit-form-answers-beside-circular-literals
  ;; Issue #285: names and method signatures were printed without
  ;; *PRINT-CIRCLE*, and a circular method spine was walked for qualifiers.
  (with-temp-file "tests/tmp/edit-form-circular.lisp"
      (format nil "(defthing #1=(a . #1#))~%~%~
                   (defmethod m #2=(x . #2#) 1)~%~%~
                   (defmethod spun . #3=(:before . #3#))~%~%~
                   (defmethod other ((x integer)) 2)~%~%~
                   (defun target () :old)~%")
    (lambda (path)
      (let ((missing (%edit-within 2 :file-path path :form-type "defun"
                                     :form-name "nope" :operation "delete"
                                     :dry-run t)))
        (ok (typep missing 'error) (format nil "not found is an error: ~A" missing))
        (when (typep missing 'error)
          (ok (search "target" (princ-to-string missing))
              "the listing still names the forms")))
      (let ((method (%edit-within 2 :file-path path :form-type "defmethod"
                                    :form-name "other ((x integer))"
                                    :operation "delete" :dry-run t)))
        (ok (hash-table-p method)
            (format nil "a method beside circular ones is found: ~A" method)))
      (let ((function (%edit-within 2 :file-path path :form-type "defun"
                                      :form-name "target" :operation "replace"
                                      :content "(defun target () :new)" :dry-run t)))
        (ok (hash-table-p function)
            (format nil "a function beside them is found: ~A" function))))))

(deftest lisp-edit-form-answers-beside-a-form-with-a-list-head
  ;; A top-level form whose head is not a symbol -- a lambda form, or a circular
  ;; list -- was taken apart with SYMBOL-NAME, and the TYPE-ERROR printed its
  ;; circular datum forever.
  (with-temp-file "tests/tmp/edit-form-list-head.lisp"
      (format nil "((lambda (x) x) 1)~%~%(#1=(a . #1#) foo)~%~%(defun . 5)~%~%~
                   (defun target () :old)~%")
    (lambda (path)
      (let ((function (%edit-within 2 :file-path path :form-type "defun"
                                      :form-name "target" :operation "replace"
                                      :content "(defun target () :new)" :dry-run t)))
        (ok (hash-table-p function)
            (format nil "the function after them is found: ~A" function)))
      (let ((missing (%edit-within 2 :file-path path :form-type "defun"
                                     :form-name "nope" :operation "delete"
                                     :dry-run t)))
        (ok (and (typep missing 'error)
                 (search "Form defun nope not found" (princ-to-string missing)))
            (format nil "not found is reported as such: ~A" missing))))))

(deftest lisp-edit-form-refuses-a-circular-feature-expression
  (testing "a #+ with a circular feature expression in content is refused promptly"
    (with-temp-file "tests/tmp/edit-form-circular-feature.lisp"
        (format nil "(defun target () :old)~%")
      (lambda (path)
        (let ((answer (%edit-within 2 :file-path path :form-type "defun"
                                      :form-name "target" :operation "replace"
                                      :content (format nil "#+#1=(and . #1#)~%~
                                                            (defun target () :new)")
                                      :dry-run t)))
          (ok (typep answer 'error) (format nil "refused: ~A" answer)))))))
