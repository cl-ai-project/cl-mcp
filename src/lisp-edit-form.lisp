;;;; src/lisp-edit-form.lisp

(defpackage #:cl-mcp/src/lisp-edit-form
  (:use #:cl)
  (:shadowing-import-from #:cl-mcp/src/cst
                          #:cst-node
                          #:cst-node-kind
                          #:cst-node-value
                          #:cst-node-start
                          #:cst-node-end)
  (:import-from #:cl-mcp/src/cst
                #:cst-node-children
                #:cst-node-start-line
                #:source-form-body
                #:parse-top-level-forms
                #:%in-readtable-form-p
                #:%feature-expression-problem
                #:%skip-whitespace-and-comments
                #:stray-right-parenthesis
                #:*standard-readtable*)
  (:import-from #:cl-mcp/src/fs
                #:fs-write-file
                #:with-file-lock)
  (:import-from #:cl-mcp/src/log
                #:log-event)
  (:import-from #:cl-mcp/src/parinfer
                #:apply-indent-mode)
  (:import-from #:cl-mcp/src/paren-diagnostics
                #:format-source-line-endings
                #:diagnose-delimiters
                #:format-delimiter-diagnosis
                #:repair-line-differences
                #:format-repair-lines
                #:format-bracket-warning
                #:opener-ambiguous-p
                #:format-opener-caveat
                #:format-relocation-note
                #:reparented-forms
                #:format-reparent-note
                #:scan-delimiters)
  (:import-from #:cl-mcp/src/state
                #:protocol-version)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result #:rpc-error #:text-content
                #:arg-validation-error #:json-bool #:tool-error)
  (:import-from #:cl-mcp/src/tools/define-tool
                #:define-tool)
  (:import-from #:cl-mcp/src/utils/sanitize
                #:sanitize-error-message
                #:sanitize-condition-text
                #:sanitize-for-json)
  (:import-from #:cl-mcp/src/utils/bounded-stream
                #:make-bounded-output-stream
                #:bounded-output-string
                #:prin1-string-prefix)
  (:import-from #:cl-mcp/src/utils/printing
                #:bounded-princ-to-string)
  (:import-from #:cl-mcp/src/utils/nesting
                #:check-lisp-nesting)
  (:import-from #:cl-mcp/src/package-context
                #:call-with-package-context)
  (:import-from #:cl-mcp/src/source-lexer #:script-header-end)
  (:import-from #:cl-mcp/src/source-reader
                #:*read-with-cl-reader*
                #:read-time-evaluation-p
                #:source-read
                #:source-read-from-string)
  ;; These helpers used to be local. A running worker may still have them.
  (:shadowing-import-from #:cl-mcp/src/lisp-edit-form-core
                          #:%form-start
                          #:%target-wrapper-body
                          #:%conditional-expressions)
  (:import-from #:cl-mcp/src/lisp-edit-form-core
                #:source-newline
                #:%conditional-argument-problem
                #:%skip-blank-and-comments
                #:%feature-prefix-end
                #:%skipped-feature-node-p
                #:skipped-prefix-forms
                #:feature-key
                #:%definition-candidates
                #:%resolve-named-readtable
                #:%nonstandard-readtable-p
                #:%parse-readtable-designator
                #:%whitespace-char-p
                #:%normalize-paths
                #:%locate-target-form
                #:%find-target
                #:form-location-path
                #:form-location-text
                #:form-location-nodes
                #:form-location-node
                #:form-location-type
                #:form-location-package-name
                #:form-location-inactive-p
                #:form-location-snippet
                #:%reader-level-failure-p
                #:%detect-readtable-before-node
                #:file-unparseable-error
                #:edit-guard-conflict-error
                #:edit-guard-conflict)
  (:documentation "Structure-aware editing of top-level Lisp forms.")
  (:export #:lisp-edit-form))

(in-package #:cl-mcp/src/lisp-edit-form)

(defun %multiple-top-level-forms-error-message ()
  "Explain how to keep the original definition available while adding helpers."
  (concatenate 'string
               "replace takes exactly one top-level form. No changes were written. "
               "Before a rename, insert all helpers together with insert_before or "
               "insert_after on the original definition, then replace it. "
               "If you replace first, use the new form_type and form_name for the next edit. "
               "If using a guard, refresh it after each change."))

(define-condition multiple-top-level-forms-error (error)
  ()
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (write-string (%multiple-top-level-forms-error-message) stream))))

(defun %multiple-top-level-forms-error-data ()
  "Return machine-readable remediation guidance for multiple-form content errors."
  (make-ht "code" "multiple_forms_not_supported"
           "next_tool" "lisp-edit-form"
           "action" "replace_then_insert_after"
           "example_operation_sequence" (vector "replace" "insert_after")
           "rename_operation_sequence" (vector "insert_after" "replace")
           "required_args"
           (vector "file_path" "form_type" "form_name" "operation" "content")))

(define-condition content-unrepairable-error (error)
  ((message :initarg :message :reader content-unrepairable-message
            :documentation "The diagnostic, including the outcome of any attempted repair.")
   (kind :initarg :kind :initform "reader-error" :reader content-error-kind
         :documentation "Delimiter, reader or feature expression failure.")
   (offset :initarg :offset :initform nil :reader content-error-offset
           :documentation "Character index in the caller's content, when known."))
  (:report (lambda (c s) (write-string (content-unrepairable-message c) s)))
  (:documentation "The proposed content still fails validation after any permitted repair."))

(defun %reader-offset (condition input text start)
  "Locate the reader failure in TEXT while INPUT, opened at START, is live.
Eclector gives a range relative to its stream position. For a named readtable
the CL reader typically just consumed the character it could not read."
  (let* ((position (or (ignore-errors (eclector.base:stream-position condition))
                       (file-position input)))
         (offset (or (ignore-errors (eclector.base:position-offset condition))
                     (if (typep condition 'end-of-file) 0 -1)))
         (index (min (length text) (+ start (max 0 (+ position offset))))))
    ;; Point at the start of a rejected dispatch such as #5?. Backing up
    ;; at every # would point into a preceding block comment in #|...|#).
    ;; SBCL reports the rejected character as the reader error's argument.
    (when (and (< index (length text))
               (or (typep condition 'eclector.readtable:unknown-macro-sub-character)
                   (typep condition 'eclector.reader:sharpsign-invalid)
                   (and (typep condition 'simple-condition)
                        (eql (char text index)
                             (first (simple-condition-format-arguments condition))))))
      (let ((pos index))
        (loop while (and (> pos start) (digit-char-p (char text (1- pos))))
              do (decf pos))
        (when (and (> pos start) (char= #\# (char text (1- pos))))
          (setf index (1- pos)))))
    index))

(defun %content-error-data (condition content)
  "Report a bounded portion of the submitted line around the original error."
  (let ((data (make-ht "code" "content_parse_error" "kind" (content-error-kind condition)
                       "next_tool" "lisp-check-parens" "required_args" (vector "code")))
        (offset (content-error-offset condition)))
    (when offset
      (let* ((start (1+ (or (position #\Newline content :end offset :from-end t) -1)))
             (end (or (position #\Newline content :start offset) (length content)))
             (left (max start (- offset 80))))
        (setf (gethash "offset" data) offset
              (gethash "line" data) (1+ (count #\Newline content :end offset))
              (gethash "column" data) (1+ (- offset start))
              (gethash "snippet" data)
              (sanitize-for-json
               (string-right-trim '(#\Return) (subseq content left (min end (+ left 160))))))))
    data))

(defun %edit-remediation (id version message data)
  "Send the same input guidance on both sides of the MCP tool-error change."
  (if (and version (string>= version "2025-11-25"))
      (result id (make-ht "content" (text-content message) "isError" t "remediation" data))
      (rpc-error id -32602 message data)))

(defun %repair-warning (fixes &optional repaired nonstandard-rt)
  "Describe FIXES (from REPAIR-LINE-DIFFERENCES) as a parinfer warning string,
or NIL when there are none. Added and dropped closing delimiters are summed
from each fix's gross :added and :removed counts (not the net :delta, which
hides a relocation such as \")(defun f () 1\" -> \"(defun f () 1)\") and
reported separately; the count is never negative. When REPAIRED (the
repaired content) still opens a [ or { that never closes, the warning ends
with FORMAT-OPENER-CAVEAT -- the same sentence lisp-check-parens prints --
naming the bracket's position and saying the ) fixes are wrong if it was
meant as (. That is a standard-syntax verdict, so it is not given under a
readtable that changes the syntax (NONSTANDARD-RT)."
  (when fixes
    (let* ((added (loop for fix in fixes sum (getf fix :added 0)))
           (dropped (loop for fix in fixes sum (getf fix :removed 0)))
           (scan (and repaired (not nonstandard-rt) (scan-delimiters repaired)))
           (caveat (and scan (opener-ambiguous-p scan)
                        (format-opener-caveat scan :action "edit"))))
      (format nil "~{~A~^; ~}~@[. ~A~]"
              (remove nil
                      (list (when (plusp added)
                              (format nil "~D closing delimiter~:P added by parinfer"
                                      added))
                            (when (plusp dropped)
                              (format nil "~D extra closing delimiter~:P dropped by ~
                                           parinfer"
                                      dropped))))
              caveat))))

(defun %bracket-warning (text nonstandard-rt)
  "Return the shared bracket warning (FORMAT-BRACKET-WARNING) for TEXT, or
NIL under a readtable that changes the syntax (NONSTANDARD-RT), where the
scan is not evidence."
  (unless nonstandard-rt
    (format-bracket-warning text :target "the content")))

(defun %ensure-blank-separation (prefix between)
  "Return BETWEEN extended so PREFIX+BETWEEN ends with at least two newlines.
Keeps existing whitespace intact and adds the minimal number of newlines
necessary to leave one blank line between top-level forms."
  (flet ((trailing-newlines (str)
           (loop for i downfrom (1- (length str)) to 0
                 while (char= (char str i) #\Newline)
                 count 1)))
    (let* ((combined (concatenate 'string prefix between))
           (missing (max 0 (- 2 (trailing-newlines combined)))))
      (if (zerop missing)
          between
          (concatenate 'string between
                       (make-string missing :initial-element #\Newline))))))

(defun %split-leading-whitespace (text whitespace)
  "Split TEXT into two values: leading whitespace and the remaining text."
  (let ((ws-end (or (position-if-not (lambda (ch) (member ch whitespace)) text)
                    (length text))))
    (values (subseq text 0 ws-end)
            (subseq text ws-end))))

(defun %split-edit-prefix (text end whitespace)
  "Return the core and trailing whitespace before END, plus any script line ending.
The interpreter line owns its trailing spaces and its original LF or CRLF.
Its terminator also starts the gap that an insertion can copy."
  (let* ((lf (script-header-end text))
         (last (position-if-not (lambda (ch) (member ch whitespace))
                                text :from-end t :end end))
         (split (1+ (or last -1))))
    (if (and lf (<= split lf) (< lf end))
        (let ((eol (if (char= #\Return (char text (1- lf))) (1- lf) lf)))
          (values (subseq text 0 eol) (subseq text eol end) (subseq text eol (1+ lf))))
        (values (subseq text 0 split) (subseq text split end) nil))))

(defun %normalized-separator (left-text right-text newline &optional header-ending)
  "Separate forms by a blank line, keeping the interpreter line ending intact."
  (cond
    ((zerop (length left-text)) "")
    ((zerop (length right-text)) (or header-ending newline))
    (t (concatenate 'string (or header-ending newline) newline))))

(defun %trim-outer-whitespace (text)
  "Trim leading/trailing horizontal and vertical whitespace from TEXT."
  (string-trim '(#\Space #\Tab #\Newline #\Return) text))

(defun %standard-line-comment-p (readtable)
  "Return true when a semicolon starts an ordinary line comment in READTABLE."
  (eq (get-macro-character #\; readtable)
      (get-macro-character #\; *standard-readtable*)))

(defun %readtable-whitespace-p (char readtable)
  "Return true when CHAR is whitespace in READTABLE."
  (and (null (get-macro-character char readtable))
       (let ((*readtable* readtable)
             (*read-suppress* t)
             (*read-eval* nil))
         ;; A token stops at whitespace, so X ends at index 1.
         (eql 1 (ignore-errors
                  (nth-value 1 (read-from-string (format nil "x~Cy" char) nil nil
                                                 :preserve-whitespace t)))))))

(defun %splice-whitespace (readtable candidates)
  "Return the CANDIDATES that can be trimmed as whitespace in READTABLE."
  (if (eq readtable *standard-readtable*)
      candidates
      (remove-if-not (lambda (char) (%readtable-whitespace-p char readtable))
                     candidates)))

(defun %line-comment-at-end-p (text form-end)
  "Return true if the end of TEXT needs a line break before adjoining source."
  (let* ((tail (string-right-trim '(#\Space #\Tab #\Newline #\Return)
                                  (subseq text form-end)))
         (last-line-start (1+ (or (position #\Newline tail :from-end t) -1))))
    (when (find #\; tail :start last-line-start)
      (let ((last-segment (and (%gap-syntax-standard-p *readtable*)
                               (car (last (%gap-segments tail))))))
        (if last-segment
            (and (eq (first last-segment) :comment)
                 (char= (char tail (second last-segment)) #\;))
            ;; Validation found no readable form in this tail. If adjoining a
            ;; probe produces no form or cannot be read, keep the line break:
            ;; the active reader may have discarded it inside a comment.
            (let ((eof (list nil)))
              (handler-case
                  (eq eof (source-read-from-string (concatenate 'string tail " ()")
                                                   :eof-error-p nil :eof-value eof))
                (error () t))))))))

(defun %validate-and-repair-content (content &optional readtable-designator
                                             package-name source-path (submitted content))
  "Ensure CONTENT is a single valid form. If parsing fails, attempt to repair
using parinfer:apply-indent-mode. Returns the validated
(possibly repaired) content, a parinfer warning string or NIL, the repair
line diff or NIL, a bracket warning (FORMAT-BRACKET-WARNING) or NIL, the
forms the repair moved out of the form CONTENT's own parens put them in
(REPARENTED-FORMS; always NIL under a readtable that changes the syntax), and
whether adjoining source needs a line break after the trimmed content.
When READTABLE-DESIGNATOR is provided, use that named-readtable for parsing.
Unknown package prefixes are handled leniently via stub packages.
SUBMITTED includes any feature prefix stripped before this check.

As a convenience, CONTENT consisting entirely of comments (and whitespace)
is accepted verbatim. This allows `replace' to delete a form by replacing
it with a `;; removed' comment marker, and `insert_*' to place bare
comments near a target form."
  (let* ((*read-eval* nil)
         (custom-rt (%resolve-named-readtable readtable-designator))
         (*readtable* (if custom-rt custom-rt (copy-readtable nil)))
         ;; The file is read with CL:READ under any named readtable, so the
         ;; content is too (SOURCE-READ-FROM-STRING).
         (*read-with-cl-reader* (and custom-rt t))
         ;; Standard-syntax verdicts are withheld only for a readtable that
         ;; really changes the syntax; :standard (or a plain copy of it) must
         ;; not become a loophole around the ] refusal.
         (nonstandard-rt (%nonstandard-readtable-p readtable-designator))
         (shift (- (length submitted) (length content)))
         ;; :EOF is valid input, including between two other forms.
         (eof (list :eof))
         (read-offset nil)
         (trailing-error nil))
    (labels ((read-at (text start)
               ;; READ-FROM-STRING closes its stream before a handler can
               ;; inspect it. Retain the position of a failed trailing read
               ;; even when REST-PARSES-AS-COMPLETE-FORMS-P returns NIL.
               (with-input-from-string (in text :start start)
                 ;; Observe errors without unwinding the reader's package restarts.
                 (handler-bind ((error (lambda (e)
                                         (setf read-offset
                                               (ignore-errors (%reader-offset e in text start))))))
                   (let ((form (source-read in nil eof)))
                     ;; A package restart may have recovered a previous error.
                     (setf read-offset nil)
                     (values form (+ start (file-position in)))))))
             (whitespace-char-p (ch)
               (member ch '(#\Space #\Tab #\Newline #\Return)))
             (comment-only-p (text)
               ;; Return T when TEXT contains at least one `;' line comment
               ;; or `#|...|#' block comment and NO readable forms.
               (and (stringp text)
                    (some (lambda (ch) (not (whitespace-char-p ch))) text)
                    (handler-case
                        (multiple-value-bind (form pos)
                            (source-read-from-string text :eof-error-p nil :eof-value eof)
                          (declare (ignore pos))
                          (eq form eof))
                      (error () nil))
                    ;; Require that a `;' or `#|' token is actually present
                    ;; so that mis-balanced junk doesn't accidentally pass.
                    (or (find #\; text)
                        (search "#|" text))))
             (rest-parses-as-complete-forms-p (text start)
               (let ((len (length text)))
                 (handler-case
                     (loop with cursor = start
                           with saw-form = nil
                           do (setf cursor
                                    (or (position-if-not #'whitespace-char-p
                                                         text :start cursor)
                                        len))
                              (when (>= cursor len)
                                (return saw-form))
                              (multiple-value-bind (next-form next-pos)
                                  (read-at text cursor)
                                (when (eq next-form eof)
                                  (return saw-form))
                                (setf saw-form t
                                      cursor next-pos)))
                   (error (e)
                     (setf trailing-error e)
                     nil))))
             (stray-close-check (text)
               ;; The same structural evidence cst uses: after whitespace and
               ;; comments, a ) where a form should start is a stray ) -- a
               ;; delimiter failure by condition type, not by the reader's
               ;; wording (SBCL's own unmatched-close error is a plain
               ;; reader-error that %DELIMITER-FAILURE-P cannot recognise).
               ;; An open #| comment reported by the skip is a delimiter
               ;; failure too. Skipped when the readtable changes what )
               ;; means.
               (when (eq (get-macro-character #\) *readtable*)
                         (get-macro-character #\) *standard-readtable*))
                 (with-input-from-string (s text)
                   (multiple-value-bind (open-comment opener)
                       (%skip-whitespace-and-comments s *readtable*)
                     (when open-comment
                       (setf read-offset opener)
                       (error open-comment))
                     (when (eql (peek-char nil s nil eof) #\))
                       (setf read-offset (file-position s))
                       (error 'stray-right-parenthesis
                              :stream s
                              :message "Unmatched closing parenthesis character )."))))))
             (try-parse (text)
               (setf read-offset nil trailing-error nil)
               (handler-case
                   (call-with-package-context
                    package-name
                    (lambda ()
                      (stray-close-check text)
                      (multiple-value-bind (form pos) (read-at text 0)
                        (when (eq form eof)
                          (if (comment-only-p text)
                              (return-from try-parse
                                (values text nil (%line-comment-at-end-p text 0)))
                              (progn
                                (setf read-offset 0)
                                (error "content is empty"))))
                        (let* ((len (length text))
                               (rest-start
                                 (or (position-if-not #'whitespace-char-p
                                                      text :start pos)
                                     len)))
                          (when (< rest-start len)
                            (cond
                              ;; A trailing comment after the form is part
                              ;; of the content, not malformed text.
                              ((comment-only-p (subseq text rest-start)) nil)
                              ((rest-parses-as-complete-forms-p text rest-start)
                               (error 'multiple-top-level-forms-error))
                              (trailing-error
                               (error "content has trailing malformed characters ~
                                       after the first form: ~A"
                                      (sanitize-condition-text trailing-error)))
                              (t
                               ;; A conditional false in this image can reach
                               ;; EOF without signaling any reader error.
                               (setf read-offset rest-start)
                               (error "the reader skipped the remaining content ~
                                       after the first form"))))
                          (values text nil (%line-comment-at-end-p text pos)))))
                    :source-path source-path)
                 (error (e)
                   (values nil e nil read-offset (or trailing-error e))))))
      (when (comment-only-p content)
        (return-from %validate-and-repair-content
          (values content nil nil nil nil
                  (call-with-package-context
                   package-name (lambda () (%line-comment-at-end-p content 0))
                   :source-path source-path))))
      (multiple-value-bind (result err line-comment-p original-offset cause)
          (try-parse content)
        (if result
            (values result nil nil (%bracket-warning result nonstandard-rt) nil
                    line-comment-p)
            (let* ((diagnosis (diagnose-delimiters content))
                   ;; The next read can reject #? before a later delimiter,
                   ;; or a ) at exactly the position the scan identified.
                   (reader-p (and (%reader-level-failure-p cause)
                                  (not (eql original-offset (getf diagnosis :offset)))))
                   (delimiter-p (and (not nonstandard-rt) (not (getf diagnosis :ok))
                                     (not reader-p)))
                   (kind (if delimiter-p (getf diagnosis :kind) "reader-error"))
                   (at (if delimiter-p (getf diagnosis :offset) original-offset))
                   (offset (and at (+ shift at))))
              ;; Stripping a feature prefix preserves its line breaks. A
              ;; diagnostic on that same line also needs its original column.
              (when (and (plusp shift) (getf diagnosis :offset))
                (let ((point (+ shift (getf diagnosis :offset))))
                  (setf (getf diagnosis :column)
                        (- point (or (position #\Newline submitted :end point :from-end t) -1)))))
              ;; Under a custom readtable the standard delimiter scan is not
              ;; trustworthy (a reader macro may consume raw parentheses as
              ;; data), so its verdicts are not used to refuse or explain;
              ;; only the reader's own outcome counts then.
              ;; An unmatched [ or { may be a symbol character. Let the reader
              ;; decide whether to accept parinfer's output.
              ;; A repair rejected because it would change text inside a
              ;; string or comment (:outside-code) is refused even for an
              ;; ambiguous opener: what the tool would not suggest, it does
              ;; not write.
              (when (and (not nonstandard-rt)
                         (not (getf diagnosis :ok))
                         (getf diagnosis :repair-failed)
                         (or (eq (getf diagnosis :repair-failed) :outside-code)
                             (not (opener-ambiguous-p diagnosis))))
                ;; Keep the reader's own error too: for an ambiguous [ or ]
                ;; the scan may be a false positive, and the reader error
                ;; (an unknown #? macro, say) is then the actionable part.
                ;; Sanitized: the string stream it was read from is ours.
                ;; When the reader stopped on something other than a
                ;; delimiter (an unknown #?), the bracket may
                ;; well be a symbol character: describe it, but do not
                ;; instruct; the reader's own complaint is the actionable part.
                (error 'content-unrepairable-error :kind kind :offset offset
                       :message (format nil "~A (reader: ~A)"
                                        (format-delimiter-diagnosis
                                         diagnosis :target "content"
                                                   :false-positive reader-p)
                                        (sanitize-condition-text err))))
              ;; Parinfer already ran inside DIAGNOSE-DELIMITERS when the
              ;; scan found a delimiter problem; reuse its output. Only a
              ;; balanced text that still fails to read runs it here.
              (let ((repaired (or (getf diagnosis :repaired)
                                  (apply-indent-mode content))))
                (multiple-value-bind (repaired-result repaired-err repaired-line-comment-p)
                    (try-parse repaired)
                  (cond
                    (repaired-result
                     (log-event :info "lisp.edit.form" "auto-repair" "success"
                                "original-error" (princ-to-string err))
                     (let ((fixes (repair-line-differences content repaired)))
                       (values repaired-result
                               (%repair-warning fixes repaired-result nonstandard-rt)
                               fixes
                               (%bracket-warning repaired-result nonstandard-rt)
                               ;; The parens reading is a standard-syntax one:
                               ;; under a readtable that changes what ( and )
                               ;; mean it would name "moves" that are not.
                               (and (not nonstandard-rt)
                                    (reparented-forms content repaired-result))
                               repaired-line-comment-p)))
                    ((and (typep err 'multiple-top-level-forms-error)
                          (typep repaired-err 'multiple-top-level-forms-error))
                     (error err))
                    ((and (not nonstandard-rt) (not (getf diagnosis :ok)))
                     ;; Keep the reader error too: a paren problem often hides
                     ;; a second, unrelated read error that the user still
                     ;; needs -- unless the finding is an open string or
                     ;; comment, which the reader's "end of input" would only
                     ;; restate. A reader stopped elsewhere makes the
                     ;; bracket verdict a finding, not an instruction.
                     (error 'content-unrepairable-error :kind kind :offset offset
                            :message
                            (format nil "~A~@[ (repair also failed: ~A)~]"
                                    (format-delimiter-diagnosis
                                     diagnosis :target "content"
                                               :false-positive
                                               (or reader-p
                                                   (%reader-level-failure-p repaired-err)))
                                    (and (not (member (getf diagnosis :kind)
                                                      '("unclosed-string"
                                                        "unclosed-block-comment")
                                                      :test #'string=))
                                         (sanitize-condition-text repaired-err)))))
                    (t
                     (error 'content-unrepairable-error :kind kind :offset offset
                            :message
                            (format nil "content parse error: ~A (repair also failed: ~A)"
                                    (sanitize-condition-text err)
                                    (sanitize-condition-text repaired-err)))))))))))))

(defun %block-spans (text package-name source-path)
  "Read TEXT as a sequence of complete top-level forms under the current
*READTABLE*, and return a list of (START . END), one per form, in order.
Whitespace and comments between the forms are not forms.  When any part of
TEXT does not read -- an unterminated form, a stray ), an unknown #?, an
unterminated block comment -- return NIL and the condition as a second value:
a block that reads only in part is not a block of forms.

Each form is read by READ from the end of the previous one, so what counts as
whitespace or a comment is the readtable's own call.  START is where the form
itself begins only under standard gap syntax (%GAP-SYNTAX-STANDARD-P); under
any other readtable it is the previous form's END, the gaps are empty, and
nothing between the forms is ever rewritten."
  (let ((eof (list :eof))
        (scan-gaps (%gap-syntax-standard-p *readtable*)))
    (handler-case
        (call-with-package-context
         package-name
         (lambda ()
           (let ((spans '())
                 (pos 0))
             (loop
               (let ((start pos))
                 (when scan-gaps
                   (let ((stream (make-string-input-stream text pos)))
                     (let ((open-comment (%skip-whitespace-and-comments stream *readtable*)))
                       (when open-comment
                         (error open-comment)))
                     (incf start (file-position stream))))
                 (multiple-value-bind (form end)
                     (source-read-from-string text :eof-error-p nil :eof-value eof
                                                   :start pos :preserve-whitespace t)
                   ;; Only whitespace and comments were left (or a trailing
                   ;; #+nil form, which reads as end of input).
                   (when (eq form eof)
                     (return (nreverse spans)))
                   (push (cons start end) spans)
                   (setf pos end))))))
         :source-path source-path)
      (error (e)
        (values nil e)))))

(defun %gap-segments (gap)
  "Split GAP, the text between two top-level forms read under standard gap
syntax, into (KIND START END) runs of :WHITESPACE or :COMMENT, the comments
being ; line comments and nested #| |# block comments.  Return NIL when GAP
holds anything else, so the caller keeps it as it is."
  (let ((len (length gap))
        (i 0)
        (segments '()))
    (flet ((pair-at-p (index first second)
             (and (< (1+ index) len)
                  (char= (char gap index) first)
                  (char= (char gap (1+ index)) second))))
      (loop while (< i len)
            do (let ((start i)
                     (ch (char gap i)))
                 (cond
                   ((%whitespace-char-p ch)
                    (loop while (and (< i len) (%whitespace-char-p (char gap i)))
                          do (incf i))
                    (push (list :whitespace start i) segments))
                   ((char= ch #\;)
                    (let ((lf (position #\Newline gap :start i)))
                      (setf i (cond ((null lf) len)
                                    ((char= (char gap (1- lf)) #\Return) (1- lf))
                                    (t lf))))
                    (push (list :comment start i) segments))
                   ((pair-at-p i #\# #\|)
                    (let ((depth 0))
                      (loop while (< i len)
                            do (cond ((pair-at-p i #\# #\|)
                                      (incf depth)
                                      (incf i 2))
                                     ((pair-at-p i #\| #\#)
                                      (decf depth)
                                      (incf i 2)
                                      (when (zerop depth)
                                        (return)))
                                     (t (incf i))))
                      (unless (zerop depth)
                        (return-from %gap-segments nil)))
                    (push (list :comment start i) segments))
                   (t
                    (return-from %gap-segments nil))))))
    (nreverse segments)))

(defun %normalized-gap (gap newline)
  "Return GAP, the text between two top-level forms of an inserted block, with
its whitespace normalised and its comments kept in place.  Every comment that
starts on the previous form's line -- a ; comment, or a #| |# comment even when
it runs on over several lines -- stays right after that form.  The forms are
then separated by one blank line, and any other comments stay between them,
directly above the next form.  Only whitespace outside the comments changes;
a comment's own text, trailing spaces included, is copied as it is.  A gap %GAP-SEGMENTS cannot split is
returned unchanged."
  (let ((segments (%gap-segments gap)))
    (if (and (null segments) (plusp (length gap)))
        gap
        (let* ((first-newline
                 ;; A newline inside a block comment does not end the line the
                 ;; comment started on; only one in whitespace does.
                 (loop for (kind start end) in segments
                       for newline = (and (eq kind :whitespace)
                                          (position #\Newline gap :start start :end end))
                       when newline return newline))
               (same-line-end
                 ;; MAXIMIZE over no values is unspecified: start from 0.
                 (reduce #'max
                         (loop for (kind start end) in segments
                               when (and (eq kind :comment)
                                         (or (null first-newline) (< start first-newline)))
                                 collect end)
                         :initial-value 0))
               (same-line (if (plusp same-line-end) (subseq gap 0 same-line-end) ""))
               ;; The comments after that line, from the first one's start to
               ;; the last one's end: a comment keeps its own trailing spaces,
               ;; only the whitespace segments around them are dropped.
               (body-comments (loop for segment in segments
                                    when (and (eq (first segment) :comment)
                                              (>= (second segment) same-line-end))
                                      collect segment))
               (body (if body-comments
                         (subseq gap (second (first body-comments))
                                 (third (car (last body-comments))))
                         "")))
          (concatenate 'string same-line newline newline
                       (if (plusp (length body))
                           (concatenate 'string body newline)
                           ""))))))

(defun %normalize-block-gaps (text spans newline)
  "Return TEXT with each gap between the top-level forms SPANS gives
normalised by %NORMALIZED-GAP.  The forms themselves, and the text before the
first and after the last, are copied unchanged, so nothing inside a form, a
string or a comment is touched."
  (with-output-to-string (out)
    (write-string text out :end (car (first spans)))
    (loop for (span . rest) on spans
          do (write-string text out :start (car span) :end (cdr span))
             (when rest
               (write-string (%normalized-gap (subseq text (cdr span) (car (first rest))) newline)
                             out)))
    (write-string text out :start (cdr (car (last spans))))))

(defun %gap-syntax-standard-p (readtable)
  "True when READTABLE treats the usual whitespace, ; and #| as standard.
Only then may a gap between forms be tokenized without the active reader."
  (or (eq readtable *standard-readtable*)
      (and (every (lambda (char) (%readtable-whitespace-p char readtable))
                  '(#\Space #\Tab #\Newline #\Return #\Page))
           (%standard-line-comment-p readtable)
           (eq (ignore-errors (get-dispatch-macro-character #\# #\| readtable))
               (get-dispatch-macro-character #\# #\| *standard-readtable*)))))

(defun %repair-block (content nonstandard-rt package-name source-path)
  "Repair CONTENT as one block with the repair %VALIDATE-AND-REPAIR-CONTENT
uses, and read the result again.  Return the repaired text and its form spans
when it reads as complete forms, or NIL.  The same refusal applies as for one
form: under standard syntax, a delimiter problem the repair cannot fix (and
that is not an ambiguous [ or {) is not repaired at all."
  (let ((diagnosis (diagnose-delimiters content)))
    (unless (and (not nonstandard-rt)
                 (not (getf diagnosis :ok))
                 (getf diagnosis :repair-failed)
                 (or (eq (getf diagnosis :repair-failed) :outside-code)
                     (not (opener-ambiguous-p diagnosis))))
      (let ((repaired (or (getf diagnosis :repaired) (apply-indent-mode content))))
        (multiple-value-bind (spans read-error)
            (%block-spans repaired package-name source-path)
          (unless read-error
            (values repaired spans)))))))

(defun %validate-and-repair-block (content &optional readtable-designator
                                             package-name source-path)
  "Validate CONTENT for insert_before/insert_after, which take one or more
top-level forms.  Returns the first five values of
%VALIDATE-AND-REPAIR-CONTENT, then the number of forms, for a block of several
their spans in the validated text, and whether adjoining source needs a line
break after the trimmed content (a ; comment at its end).

A block that reads as complete forms is taken as given: parinfer never runs on
it, since it would change content that is accepted unchanged today.  One form,
comment-only content, and content that does not read but is one form once
repaired go through %VALIDATE-AND-REPAIR-CONTENT exactly as before.  Anything
else that does not read is repaired as a whole block and read again; it is
accepted only when every part of the result reads.  Under a readtable, a read
that stops partway is a failed read like any other, so the forms before the
error are never taken on their own."
  (let* ((*read-eval* nil)
         (custom-rt (%resolve-named-readtable readtable-designator))
         (*readtable* (if custom-rt custom-rt (copy-readtable nil)))
         ;; The file is read with CL:READ under any named readtable, so the
         ;; content is too (SOURCE-READ-FROM-STRING).
         (*read-with-cl-reader* (and custom-rt t))
         (nonstandard-rt (%nonstandard-readtable-p readtable-designator)))
    (flet ((one-form (&optional (count 1))
             (multiple-value-bind (validated warning fixes bracket reparented
                                   line-comment-p)
                 (%validate-and-repair-content content readtable-designator
                                               package-name source-path)
               (values validated warning fixes bracket reparented count nil line-comment-p))))
      (multiple-value-bind (spans read-error)
          (%block-spans content package-name source-path)
        (cond
          ((and (null read-error) (rest spans))
           (values content nil nil (%bracket-warning content nonstandard-rt) nil
                   (length spans) spans
                   (%line-comment-at-end-p content (cdr (car (last spans))))))
          ((null read-error)
           ;; No span means only comments were inserted.
           (one-form (length spans)))
          (t
           (handler-case (one-form)
             (error (one-form-error)
               (multiple-value-bind (repaired repaired-spans)
                   (%repair-block content nonstandard-rt package-name source-path)
                 (unless (rest repaired-spans)
                   (error one-form-error))
                 (log-event :info "lisp.edit.form" "auto-repair" "success"
                            "forms" (length repaired-spans)
                            "original-error" (princ-to-string read-error))
                 (let ((fixes (repair-line-differences content repaired)))
                   (values repaired
                           (%repair-warning fixes repaired nonstandard-rt)
                           fixes
                           (%bracket-warning repaired nonstandard-rt)
                           (and (not nonstandard-rt)
                                (reparented-forms content repaired))
                           (length repaired-spans)
                           repaired-spans
                           (%line-comment-at-end-p
                            repaired (cdr (car (last repaired-spans)))))))))))))))

(defun %target-feature-prefix (text node)
  "Return the #+/#- feature expressions written in front of NODE's form in TEXT,
with the whitespace and comments after them, as they appear; NIL when there are
none.  NODE's span starts at its first #, so a replace of the whole span by the
bare form would drop them, making a definition meant for one implementation or
configuration unconditional."
  (let* ((start (cst-node-start node))
         (end (%feature-prefix-end text start)))
    (and (/= start end) (subseq text start end))))

(defun %split-feature-prefix (content)
  "Return (values STRIPPED PREFIX START) for CONTENT: PREFIX the #+/#- feature
expressions in front of its form, as written, and STRIPPED CONTENT without them
at START, each replaced by the line breaks it held, so the lines a repair reports keep
their numbers.  Content is validated by its form, which the reader skips when
the new condition is false in this process: #-sbcl (defun ...) on SBCL read as
no form at all.  CONTENT and NIL when it starts with none."
  (let* ((lead-end (%skip-blank-and-comments content 0))
         (prefix-end (%feature-prefix-end content lead-end)))
    (if (= lead-end prefix-end)
        (values content nil)
        (let ((prefix (subseq content lead-end prefix-end)))
          (values (concatenate 'string
                               (subseq content 0 lead-end)
                               (remove #\Newline prefix :test-not #'char=)
                               (subseq content prefix-end))
                  prefix lead-end)))))

(defun %check-feature-prefix (prefix start)
  "Signal an error naming the first malformed feature expression in PREFIX, the
#+/#- expressions %SPLIT-FEATURE-PREFIX set aside from a replace's content.
Setting them aside is what lets a condition false here through, so they are not
read with the form and have to be checked on their own: a malformed one would
be written and break the file's next read.  Each is read in a package of its
own, deleted afterwards, so its feature names are interned nowhere.

Returns the expressions as a list of (SIGN . EXPRESSION), SIGN the + or -
character, for %FEATURE-PREFIX-HOLDS-P.  A feature name written without a
package is left homeless by the deletion; one written with a package keeps it."
  (let ((pos 0)
        (expressions '()))
    (loop while (and (< (1+ pos) (length prefix))
                     (char= (char prefix pos) #\#)
                     (member (char prefix (1+ pos)) '(#\+ #\-)))
          do (let ((package (make-package (symbol-name (gensym "CL-MCP-FEATURE-CHECK-"))
                                          :use '())))
               (multiple-value-bind (expression end)
                   (unwind-protect
                        (handler-case
                            (let ((*package* package)
                                  (*readtable* *standard-readtable*)
                                  (*read-eval* nil)
                                  (*read-suppress* nil))
                              ;; As the file's parser reads it: a #. in the
                              ;; expression is read, never evaluated (#319).
                              (source-read-from-string prefix :start (+ pos 2)
                                                              :preserve-whitespace t))
                          (error (e)
                            (error 'content-unrepairable-error
                                   :kind "feature-expression" :offset (+ start pos)
                                   :message (format nil "content's feature expression ~A ~
                                                         cannot be read: ~A"
                                                    (subseq prefix pos)
                                                    (sanitize-condition-text e)))))
                     (delete-package package))
                 (let ((problem (%feature-expression-problem expression)))
                   (when problem
                     (error 'content-unrepairable-error
                            :kind "feature-expression" :offset (+ start pos)
                            :message (format nil "content's feature expression ~A is malformed: ~A"
                                             (subseq prefix pos end) problem))))
                 (push (cons (char prefix (1+ pos)) expression) expressions)
                 (setf pos (%skip-blank-and-comments prefix end)))))
    (nreverse expressions)))

(defun %put-feature-prefix (content prefix &optional (held-breaks 0))
  "Return CONTENT, validated replacement text, with PREFIX -- feature
expressions and the whitespace after them -- right before its form.  When
%SPLIT-FEATURE-PREFIX took PREFIX out of CONTENT, HELD-BREAKS is the number of
line breaks it left in PREFIX's place, which PREFIX now takes back.  CONTENT
itself when it holds no form: expressions with nothing after them would apply
to whatever follows in the file, or break its read at the end."
  (let ((form-start (%form-start content)))
    (if (null form-start)
        content
        (let ((start (if (and (>= form-start held-breaks)
                              (every (lambda (ch) (char= ch #\Newline))
                                     (subseq content (- form-start held-breaks) form-start)))
                         (- form-start held-breaks)
                         form-start)))
          (concatenate 'string (subseq content 0 start) prefix (subseq content form-start))))))

(defun %feature-expressions-text (prefix)
  "Return PREFIX, the text %TARGET-FEATURE-PREFIX returns, as its feature
expressions alone: the comments between them and the form left out, the rest on
one line."
  (format nil "~{~A~^ ~}"
          (loop for line in (uiop:split-string prefix :separator '(#\Newline))
                for code = (string-trim '(#\Space #\Tab #\Return)
                                        (subseq line 0 (or (position #\; line)
                                                           (length line))))
                when (plusp (length code))
                  collect code)))

(defun %kept-feature-note (kept)
  "Return the summary line saying a replace kept KEPT, the target's feature
expressions (%FEATURE-EXPRESSIONS-TEXT) put back, or NIL when it kept none."
  (when kept
    (format nil "~%Kept ~A in front of the form, with anything written between it and ~
                 the form: the content did not carry it. To change the condition, start ~
                 the content with the feature expression it should have; to drop it, ~
                 delete the form and insert the bare definition with insert_before or ~
                 insert_after on a neighbouring form."
            kept)))

(defun %feature-holds-p (expression)
  "True when EXPRESSION, a well-formed feature expression as %CHECK-FEATURE-PREFIX
read it, holds against this process's *FEATURES* -- the ones the reader judged
the file's own expressions by.  A name written without a package stands for the
keyword of that name, as the reader reads feature expressions in KEYWORD; it is
looked up, never interned, and a keyword that does not exist is no feature.  A
#. (READ-TIME-EVALUATION) holds, as SOURCE-FEATUREP decides it for the parser."
  (cond
    ((read-time-evaluation-p expression) t)
    ((symbolp expression)
     (let ((feature (if (symbol-package expression)
                        expression
                        (find-symbol (symbol-name expression) "KEYWORD"))))
       (and feature (member feature *features*) t)))
    (t
     (let ((operator (symbol-name (first expression)))
           (arguments (rest expression)))
       (cond ((string= operator "AND") (every #'%feature-holds-p arguments))
             ((string= operator "OR") (some #'%feature-holds-p arguments))
             (t (not (%feature-holds-p (first arguments)))))))))

(defun %feature-prefix-holds-p (expressions)
  "True when every feature expression in EXPRESSIONS, the (SIGN . EXPRESSION)
list %CHECK-FEATURE-PREFIX returns, lets its form be read in this process."
  (every (lambda (entry)
           (let ((holds (%feature-holds-p (cdr entry))))
             (if (char= (car entry) #\+) holds (not holds))))
         expressions))

(defun %definition-identity (value)
  "Return VALUE, a top-level form as read, as (HEAD . SIGNATURE): its head's
lower-cased name and the full signature %DEFINITION-CANDIDATES writes last for
it, which a method's specializers are part of.  NIL when VALUE has no head
symbol and name to identify it by."
  (when (and (consp value) (symbolp (car value)) (consp (cdr value)))
    (let* ((head (string-downcase (symbol-name (car value))))
           (candidates (ignore-errors (%definition-candidates value head))))
      (and candidates (cons head (car (last candidates)))))))

(defun %head-and-name-text (text)
  "Return the head and name of the definition TEXT starts with, as written: the
first two tokens after its opening parenthesis, lower-cased and without package
prefixes, as a list of two strings; NIL when TEXT does not open with a list of
two tokens.  A rough reading for a form that cannot be read: a name that is
itself a list is cut at its first space."
  (let ((start (%skip-blank-and-comments text 0))
        (length (length text))
        (tokens '()))
    (when (and (< start length) (char= (char text start) #\())
      (let ((pos (1+ start)))
        (loop repeat 2
              do (setf pos (or (position-if-not #'%whitespace-char-p text :start pos) length))
                 (when (>= pos length)
                   (return))
                 (let* ((end (or (position-if (lambda (ch)
                                                (or (%whitespace-char-p ch) (char= ch #\))))
                                              text :start (1+ pos))
                                 length))
                        (token (subseq text pos end)))
                   (push (string-downcase
                          (subseq token (1+ (or (position #\: token :from-end t) -1))))
                         tokens)
                   (setf pos end))))
      (and (= (length tokens) 2) (nreverse tokens)))))

(defun %feature-twin (original nodes target own-expressions content readtable package-name)
  "Return the node of a form the reader skipped -- its feature expression false in
this server -- that replacing TARGET by CONTENT would destroy the server's
definition for, and why, as (values NODE WHY); NIL when there is none.

A form under a false expression is never read, so a plain FORM-NAME reaches its
active twin, and content written for the skipped one lands on the active one
(issue #316).  Only a replace of a form the server reads is checked: one of a
skipped form, named with its expressions (issue #321), takes nothing away.
That is only a loss when the content's own
expressions, OWN-EXPRESSIONS (as %CHECK-FEATURE-PREFIX returns them), are false
here too: the server then keeps no definition where it had one.  A skipped form
counts when it is the same definition (%DEFINITION-IDENTITY: head and whole
signature) as TARGET -- WHY :TARGET -- or as CONTENT -- WHY :CONTENT -- however
its expression is spelled.  Its text is read under READTABLE in PACKAGE-NAME,
as the file's forms are; one that cannot be read counts when its head and name
as written (%HEAD-AND-NAME-TEXT) are TARGET's or CONTENT's -- WHY :UNREADABLE --
since it cannot be shown not to be the twin."
  (when (and own-expressions (not (%feature-prefix-holds-p own-expressions)))
    (flet ((read-form (text)
             (let ((nodes (ignore-errors
                           (if package-name
                               (parse-top-level-forms text :readtable readtable
                                                           :initial-package package-name)
                               (parse-top-level-forms text :readtable readtable)))))
               (find :expr nodes :key #'cst-node-kind)))
           (form-text (node)
             (subseq original (%feature-prefix-end original (cst-node-start node))
                     (cst-node-end node))))
      (let* ((target-identity (%definition-identity (cst-node-value target)))
             (content-form (read-form content))
             (content-identity (and content-form
                                    (%definition-identity (cst-node-value content-form))))
             (target-words (%head-and-name-text (form-text target)))
             (content-words (%head-and-name-text content))
             (wrapper (%target-wrapper-body nodes target))
             ;; A skipped sibling can appear directly or in the next form's prefix.
             (siblings (when wrapper
                         (loop for child in (cst-node-children wrapper)
                               if (%skipped-feature-node-p child) collect child
                               else append (skipped-prefix-forms child))))
             (candidates (append siblings nodes)))
        (dolist (node candidates)
          (when (%skipped-feature-node-p node)
            (let* ((text (form-text node))
                   (twin (read-form text)))
              (if twin
                  (let ((identity (%definition-identity (cst-node-value twin))))
                    (cond ((null identity))
                          ((equal identity target-identity)
                           (return (values node :target)))
                          ((equal identity content-identity)
                           (return (values node :content)))))
                  (let ((words (%head-and-name-text text)))
                    (when (and words (or (equal words target-words)
                                         (equal words content-words)))
                      (return (values node :unreadable))))))))))))

(defun %one-line-start (text &optional (max-chars 60))
  "Return TEXT on one line, its whitespace runs made single spaces, cut to
MAX-CHARS with \" ...\" when longer."
  (let ((line (string-trim " "
                           (with-output-to-string (out)
                             (let ((space nil))
                               (loop for ch across text
                                     do (if (%whitespace-char-p ch)
                                            (setf space t)
                                            (progn (when space (write-char #\Space out))
                                                   (setf space nil)
                                                   (write-char ch out)))))))))
    (if (> (length line) max-chars)
        (concatenate 'string (subseq line 0 (- max-chars 4)) " ...")
        line)))

(defun %refuse-feature-twin (original target twin why form-type form-name own-prefix nested-p)
  "Signal the error refusing a replace of TARGET by content opening with
OWN-PREFIX, because TWIN, a form the reader skips here, is WHY the replace
would cost this server its definition (%FEATURE-TWIN).  The form_name it gives
for the twin is the twin's own: its expressions and its name as written, with
FORM-NAME (stripped of any expressions of its own) only when the twin's name
cannot be read off its text."
  (let* ((target-prefix (%target-feature-prefix original target))
         (twin-start (cst-node-start twin))
         (twin-form-start (%feature-prefix-end original twin-start))
         (twin-text (subseq original twin-form-start (cst-node-end twin)))
         (twin-name (or (second (%head-and-name-text twin-text))
                        (subseq form-name (%feature-prefix-end form-name 0)))))
    (error "Refusing to replace ~A ~A at line ~D, ~:[which is unconditional~;~:*under ~A~]: ~
            the content opens with ~A, which is false in this server, and line ~D holds ~
            ~A under ~A -- ~A. The reader skips that form here, and this replace would ~
            take away the definition this server uses and leave the file with two ~A ~
            forms where it had one for each condition. Nothing was written. ~
            ~:[To edit the skipped form itself, name it with its expressions in front: ~
            form_name ~S.~;The skipped form is inside a wrapper.~]"
           form-type form-name (cst-node-start-line target)
           (and target-prefix (%feature-expressions-text target-prefix))
           (%feature-expressions-text own-prefix)
           (cst-node-start-line twin)
           (%one-line-start twin-text)
           (%feature-expressions-text (subseq original twin-start twin-form-start))
           (ecase why
             (:target "the same definition as the one being replaced")
             (:content "the same definition as the content")
             (:unreadable "a form that could not be read to compare but starts like one of them"))
           (%feature-expressions-text own-prefix)
           nested-p
           (format nil "~A ~A" (feature-key original twin-start) twin-name))))

(defun %inactive-form-note (expressions)
  "Return the summary line saying the edited form is under EXPRESSIONS, a
feature expression false in this server (issue #321), or NIL when it is a form
the server reads.  The server never loads such a form, so load-system and the
code-* tools will show no change -- which the caller should not mistake for an
edit that did not land."
  (when expressions
    (format nil "~%The form is under ~A, which is false in this server, so the server ~
                 does not read it: load-system and repl-eval will not see the change."
            expressions)))

(defun %blank-lines-note (normalized)
  "Return the summary line saying a replace also moved the blank lines around the
form, when NORMALIZED says it did, or NIL.  Forms written with no blank line
between them are set apart by normalize_blank_lines, a change to more than the
form itself that the summary would otherwise leave unmentioned."
  (when normalized
    (format nil "~%The blank lines around the form were normalized too; pass ~
                 normalize_blank_lines=false to leave them as they were.")))

(defun %check-inserted-conditionals (text readtable package-name source-path)
  "Refuse a stacked prefix on any top-level form of the inserted TEXT.
The block spans used for formatting cover readable forms only. A skipped form
can share a span with the next form or lie beyond the last span, so use the
same source nodes as for the file, including skipped forms. When we need
this parse, return its source form count, otherwise NIL."
  (when (or (search "#+" text) (search "#-" text))
    (multiple-value-bind (nodes read-error)
        (parse-top-level-forms text :readtable readtable :initial-package package-name
                                   :source-path source-path)
      ;; A named readtable can return only the nodes before a read error.
      (when read-error (error read-error))
      (let ((count 0))
        (dolist (node nodes count)
          (when (or (eq (cst-node-kind node) :expr) (%skipped-feature-node-p node))
            (incf count)
            (let ((expressions (%conditional-expressions text (cst-node-start node))))
              (when (rest expressions)
                (error "Cannot insert the stacked reader conditional ~{~A~^ ~} on content ~
                        line ~D: it could take a following form as its argument or reach ~
                        the end of input. Use a single feature expression."
                       expressions (cst-node-start-line node))))))))))

(defun %comment-floor (nodes target)
  "Return where the last node before TARGET among NODES ends, line comments left
out, or 0 for the first: the comment block %ATTACHED-COMMENT-START may take for
TARGET's lies after it.  A TARGET inside a wrapper (issue #322) is not one of
NODES: its floor is the end of the sibling before it, or just inside the
wrapper's ( for its first child."
  (let ((body (%target-wrapper-body nodes target)))
    (when body
      (return-from %comment-floor
        (let ((floor (1+ (cst-node-start body))))
          (dolist (child (cst-node-children body) floor)
            ;; A comment above TARGET may belong to it. Stop at the previous form.
            (when (and (typep child 'cst-node)
                       (eq (cst-node-kind child) :expr)
                       (<= (cst-node-end child) (cst-node-start target)))
              (setf floor (max floor (cst-node-end child)))))))))
  (let ((floor 0))
    (dolist (node nodes floor)
      (when (eq node target)
        (return floor))
      (unless (and (eq (cst-node-kind node) :skipped)
                   (consp (cst-node-value node))
                   (eq (car (cst-node-value node)) :line-comment))
        (setf floor (cst-node-end node))))))

(defun %source-line-comment-end (text semicolon readtable)
  "Return the end of the line comment at SEMICOLON in TEXT, or NIL if unproven."
  (let* ((line-break (position #\Newline text :start semicolon))
         (line-end (or line-break (length text)))
         (comment-end (if (char= (char text (1- line-end)) #\Return)
                          (1- line-end) line-end))
         (reader (get-macro-character #\; readtable)))
    (when (or (%standard-line-comment-p readtable)
              (and reader
                   (let ((*readtable* readtable)
                         (*read-eval* nil))
                     (flet ((discards-through-p (source start end)
                              (handler-case
                                  (with-input-from-string (stream source :start start)
                                    (and (null (multiple-value-list
                                                (funcall reader stream #\;)))
                                         (= (file-position stream) (- end start))))
                                (error () nil))))
                       ;; The callback must discard the actual line and keep
                       ;; discarding after extra text is placed on that line.
                       ;; Add text beyond the line to distinguish reading EOF.
                       (let ((probe (format nil "~A 0 1~%"
                                            (subseq text (1+ semicolon) comment-end))))
                         (and (discards-through-p (concatenate 'string probe "2")
                                                  0 (length probe))
                              (discards-through-p text (1+ semicolon)
                                                  (if line-break (1+ line-break) line-end))))))))
      comment-end)))

(defun %attached-comment-start (text start floor readtable)
  "Return where the comment block written directly above the form at START in TEXT
begins: the first of the ; lines that run, with no blank line between them, down
to the line the form starts on.  START when there is none, or when the form does
not start a line of its own.  Such a comment describes the form below it, so the
edits keep the two together.  FLOOR is where the node before the form ends
(%COMMENT-FLOOR): a line before it is that node's -- the last line of a string or
of a #| |# comment can start with ; too -- and is never taken."
  (let ((line-start (let ((newline (position #\Newline text :end start :from-end t)))
                      (if newline (1+ newline) 0)))
        (horizontal (%splice-whitespace readtable '(#\Space #\Tab))))
    (if (find-if-not (lambda (ch) (member ch horizontal)) text
                     :start line-start :end start)
        start
        (let ((block-start nil))
          (loop while (> line-start floor)
                do (let* ((previous-end (1- line-start))
                          (previous-start
                            (let ((newline (position #\Newline text
                                                     :end previous-end :from-end t)))
                              (if newline (1+ newline) 0)))
                          (comment (position-if-not (lambda (ch) (member ch horizontal))
                                                    text :start previous-start :end previous-end)))
                     (if (and (>= previous-start floor)
                              comment
                              (char= (char text comment) #\;)
                              (%source-line-comment-end text comment readtable))
                         (setf block-start previous-start
                               line-start previous-start)
                         (return))))
          (or block-start start)))))

(defun %trailing-line-comment-end (text start readtable)
  "After the ; comment that follows START on its line, or START if absent.
The line break itself is outside the comment."
  (let* ((horizontal (%splice-whitespace readtable '(#\Space #\Tab)))
         (comment (position-if-not (lambda (ch) (member ch horizontal)) text :start start)))
    (or (and comment
             (char= (char text comment) #\;)
             (%source-line-comment-end text comment readtable))
        start)))

(defun %ends-in-line-comment-p (text from)
  "True when TEXT, whose part from FROM holds no form, ends inside a ; line
comment, so that source joined on after TEXT needs a line break first.  That
part is read with standard gap syntax: a wrapper's definitions, the only place
this is asked, are found only under it.  When the part does not split into
whitespace and comments -- it holds a form the reader skipped, such as
#+(or) (...) -- any ; on TEXT's last line counts, since a line break too many
before the wrapper's ) is harmless and one too few comments it out."
  (let* ((gap (subseq text (min from (length text))))
         (segments (%gap-segments gap)))
    (cond (segments
           (let ((last (car (last segments))))
             (and (eq (first last) :comment)
                  (char= (char gap (second last)) #\;))))
          ((zerop (length gap)) nil)
          (t (and (find #\; text
                        :start (1+ (or (position #\Newline text :from-end t) -1)))
                  t)))))

(defun %apply-operation-preserve-spacing (text node end operation content
                                          readtable comment-floor replacement-line-comment-p)
  "Apply OPERATION to NODE within TEXT changing nothing but the form's own text
(issue #326): a replace swaps the form's span for CONTENT, a delete removes the
form and the gap after it, and an insert puts CONTENT beside the target with
the same gap the file already has there -- the one after the target, or before
it when nothing follows -- so no blank line elsewhere in the file moves.  A
comment on the rest of the target's last line is the target's: an insert after
it and a delete of it take the line end as the form's end, so the comment
neither moves onto the next form nor is left behind.  New line breaks are the
file's own (CRLF in a CRLF file)."
  (let* ((start (cst-node-start node))
         (newline (source-newline text))
         (horizontal (%splice-whitespace readtable '(#\Space #\Tab)))
         (whitespace (%splice-whitespace readtable '(#\Space #\Tab #\Newline #\Return)))
         (snippet (%trim-outer-whitespace content))
         (suffix (subseq text end))
         (ws-end (or (position-if-not (lambda (ch) (member ch whitespace)) suffix)
                     (length suffix)))
         (gap-after (subseq suffix 0 ws-end))
         (following (subseq suffix ws-end))
         ;; The last definition inside a wrapper is followed by the wrapper's
         ;; closing parenthesis.
         (closing (and (plusp (length following)) (char= (char following 0) #\)))))
    (flet ((line-gap (gap)
             ;; A gap that does not end a line (forms on one line) cannot hold
             ;; a form of its own: give it a blank line.
             (if (find #\Newline gap) gap (concatenate 'string newline newline)))
           (gap-before (from)
             ;; The whitespace in front of FROM, back to the text before it.
             (%split-edit-prefix text from whitespace))
           (line-indent (at)
             ;; Blank space as wide as AT's line up to AT, tabs kept.
             (map 'string (lambda (ch) (if (char= ch #\Tab) #\Tab #\Space))
                  (subseq text (1+ (or (position #\Newline text :end at :from-end t) -1))
                          at))))
      (ecase operation
        ((:replace)
         (let ((rest (subseq text (cst-node-end node))))
           (concatenate 'string (subseq text 0 start) snippet
                        ;; Content whose last line holds a ; comment keeps the
                        ;; line break that ends it, when more text follows on
                        ;; the target's line: trimmed, the comment would swallow
                        ;; that text -- a form on the same line included.
                        (if (and replacement-line-comment-p
                                  (plusp (length rest))
                                 (not (member (char rest 0) '(#\Newline #\Return))))
                            newline
                            "")
                        rest)))
        ((:insert-before)
         ;; Above the comment written directly over the target, so the comment
         ;; still reads as the target's, with the gap the file has there on
         ;; both sides.
         (let* ((comment-start (%attached-comment-start text start comment-floor readtable))
                ;; A comment block starts at its line's start, indentation
                ;; included: the new form takes that indentation too.
                (indent (if (< comment-start start)
                            (subseq text comment-start
                                    (or (position-if-not (lambda (ch)
                                                           (member ch horizontal))
                                                           text :start comment-start)
                                        comment-start))
                            "")))
           (multiple-value-bind (before-core before-gap) (gap-before comment-start)
             (let ((gap (line-gap (if (plusp (length before-core))
                                      before-gap
                                      (if (plusp (length following)) gap-after "")))))
               (concatenate 'string
                            before-core
                            (if (plusp (length before-core)) gap before-gap)
                            indent
                            snippet
                            gap
                            (subseq text comment-start))))))
        ((:insert-after)
         (if closing
             ;; After the last child: on its own line at the child's
             ;; indentation, the wrapper's ) still closing right after.  A ;
             ;; comment on the child's line, or at the end of CONTENT, runs to
             ;; the line end: a line break keeps the new form, or the
             ;; wrapper's ), out of it.
             (multiple-value-bind (before-core before-gap) (gap-before start)
               (declare (ignore before-core))
               (let ((rest-of-line (position-if-not (lambda (ch) (member ch horizontal))
                                                    suffix)))
                 (concatenate 'string (subseq text 0 end)
                              (cond ((find #\Newline before-gap) before-gap)
                                    ((< (cst-node-end node) end)
                                     (concatenate 'string newline (line-indent start)))
                                    (t (string #\Space)))
                              snippet
                              (if (and replacement-line-comment-p
                                       rest-of-line
                                       (not (member (char suffix rest-of-line)
                                                    '(#\Newline #\Return))))
                                  newline
                                  "")
                              suffix)))
         (let ((gap (cond ((plusp (length following)) gap-after)
                          (t
                           ;; The last form: the gap in front of it (its comment
                           ;; block included) is the file's spacing.
                           (multiple-value-bind (before-core before-gap)
                               (gap-before (%attached-comment-start text start
                                                                     comment-floor readtable))
                             (if (plusp (length before-core)) before-gap ""))))))
           (concatenate 'string (subseq text 0 end)
                        (line-gap gap)
                        snippet
                        (if (plusp (length following))
                            (concatenate 'string (line-gap gap-after) following)
                            newline)))))
        ((:delete)
         (if (and (plusp (length following)) (not closing))
             (concatenate 'string (subseq text 0 start) following)
             ;; The last form: the gap before it goes too, and the file keeps
             ;; one final line break -- or, inside a wrapper, the wrapper's
             ;; ) follows the child before it.
             (multiple-value-bind (before-core gap header-ending) (gap-before start)
               (declare (ignore gap))
               (cond (closing (concatenate 'string before-core
                                           ;; The line break the ) had, if
                                           ;; any, so an insert undoes.
                                           (cond ((not (%ends-in-line-comment-p
                                                        before-core comment-floor))
                                                  "")
                                                 ((find #\Newline gap-after) gap-after)
                                                 (t newline))
                                           following))
                     ((plusp (length before-core))
                      (concatenate 'string before-core (or header-ending newline)))
                     (t "")))))))))

(defun %apply-operation-normalized (text node end operation content
                                    readtable comment-floor replacement-line-comment-p)
  (let ((start (cst-node-start node))
        (newline (source-newline text))
        (whitespace (%splice-whitespace readtable '(#\Space #\Tab #\Newline #\Return))))
    (ecase operation
      ;; The comment written directly above the form is the form's: the
      ;; blank lines are set around the two, and an inserted form goes above it.
      ((:replace)
       (let* ((snippet (%trim-outer-whitespace content))
              (comment-start (%attached-comment-start text start comment-floor readtable))
              (comment (string-right-trim (%splice-whitespace readtable '(#\Space #\Tab))
                                          (subseq text comment-start start)))
              (form-end (cst-node-end node))
              (trailing-comment (subseq text form-end end))
              (front (concatenate 'string comment snippet
                                  (if (and replacement-line-comment-p (< form-end end))
                                      newline "")
                                  trailing-comment)))
         (multiple-value-bind (prefix-core _ header-ending)
             (%split-edit-prefix text comment-start whitespace)
           (declare (ignore _))
           (multiple-value-bind (_ suffix-core)
               (%split-leading-whitespace (subseq text end) whitespace)
             (declare (ignore _))
             (concatenate 'string prefix-core
                          (%normalized-separator prefix-core front newline header-ending) front
                          (%normalized-separator front suffix-core newline)
                          suffix-core)))))
      ((:insert-before)
       (let ((snippet (%trim-outer-whitespace content))
             (comment-start (%attached-comment-start text start comment-floor readtable)))
         (multiple-value-bind (prefix-core _ header-ending)
             (%split-edit-prefix text comment-start whitespace)
           (declare (ignore _))
           (let ((target (subseq text comment-start end)) (suffix (subseq text end)))
             (concatenate 'string prefix-core
                          (%normalized-separator prefix-core snippet newline header-ending) snippet
                          (%normalized-separator snippet target newline) target
                          suffix)))))
      ((:insert-after)
       (let ((snippet (%trim-outer-whitespace content)))
         (multiple-value-bind (_ suffix-core)
             (%split-leading-whitespace (subseq text end) whitespace)
           (declare (ignore _))
           (let ((prefix (subseq text 0 end)))
             (concatenate 'string prefix (%normalized-separator prefix snippet newline)
                          snippet (%normalized-separator snippet suffix-core newline)
                          suffix-core)))))
      ((:delete)
       (multiple-value-bind (prefix-core _ header-ending)
           (%split-edit-prefix text start whitespace)
         (declare (ignore _))
         (multiple-value-bind (_ suffix-core)
             (%split-leading-whitespace (subseq text end) whitespace)
           (declare (ignore _))
           (cond
            ((and (zerop (length prefix-core))
                  (zerop (length suffix-core)))
             "")
            ((zerop (length prefix-core))
             suffix-core)
            ((zerop (length suffix-core))
             (concatenate 'string prefix-core (or header-ending newline)))
            (t
             (concatenate 'string prefix-core
                          (%normalized-separator prefix-core suffix-core newline header-ending)
                          suffix-core)))))))))

(defun %apply-operation (text node end operation content normalize-blank-lines readtable
                         &optional (comment-floor 0) replacement-line-comment-p)
  "Apply OPERATION to NODE within TEXT, optionally normalizing blank lines.
END includes the target's same-line comment. COMMENT-FLOOR bounds the comment
block above NODE: where the form before it ends. REPLACEMENT-LINE-COMMENT-P
says CONTENT ends in a ; comment, so a line break may be needed after it."
  (if normalize-blank-lines
      (%apply-operation-normalized text node end operation content readtable comment-floor
                                   replacement-line-comment-p)
      (%apply-operation-preserve-spacing text node end operation content readtable comment-floor
                                         replacement-line-comment-p)))

(defconstant +dry-run-snippet-limit+ 2048
  "Maximum characters of one form snippet inlined into a dry-run summary.")

(defun %truncate-snippet (text)
  "Return TEXT bounded to +DRY-RUN-SNIPPET-LIMIT+ characters for summary text.
Longer input is cut at the limit and annotated with the number of characters
dropped, so a dry-run summary never echoes an unbounded amount of source.
Non-string input (a missing key) is returned unchanged."
  (if (and (stringp text) (> (length text) +dry-run-snippet-limit+))
      (concatenate 'string
                   (subseq text 0 +dry-run-snippet-limit+)
                   (format nil "~%... [~D more characters truncated]"
                           (- (length text) +dry-run-snippet-limit+)))
      text))

(defun %preview-form-text (operation content)
  "Return the form text OPERATION splices into the file, for dry-run previews.
CONTENT is the validated (possibly parinfer-repaired) replacement text, so the
result is exactly what %APPLY-OPERATION writes at the edit site, which is the
content without its outer whitespace whether or not the blank lines around it
are normalized. This lets a dry-run summary show the edited form instead of the
whole updated file. :DELETE writes no form, so a short marker is returned
instead."
  (ecase operation
    ((:delete) "(form removed)")
    ((:replace :insert-before :insert-after) (%trim-outer-whitespace content))))

(defconstant +preview-signature-limit+ 448
  "Characters retained before the truncation note in a matched signature.")

(defconstant +preview-diff-side-limit+ 896
  "Space for each side of a diff, reserving 256 characters for the header and notes.")

(defun %signature-size (form type)
  "Count the head and name, plus known qualifiers and lambda lists."
  (cond
    ((and (string= type "defmethod") (ignore-errors (list-length form)))
     (let ((args (position-if #'listp form :start 2)))
       (if args (1+ args) 2)))
    ((and (member type '("defun" "defmacro" "defgeneric" "deftype" "define-compiler-macro")
                  :test #'string=)
          (consp (cdr form)) (consp (cddr form)))
     3)
    (t 2)))

(defun %signature-children (node size)
  "Return source ranges only when they correspond to the first SIZE items.
Eclector includes a consing dot among the children of a dotted list, while
the reader splices the tail into the form. Printing the parsed signature
then avoids showing the dot or the body in place of a lambda list."
  (let ((tail (cst-node-value node))
        (parts nil))
    (dolist (child (cst-node-children (source-form-body node)))
      (when (eq :expr (cst-node-kind child))
        (unless (and (consp tail) (eql (car tail) (cst-node-value child)))
          (return nil))
        (push child parts)
        (setf tail (cdr tail))
        (when (zerop (decf size))
          (return (nreverse parts)))))))

(defun %matched-signature (location)
  "Show the definition actually matched, including a method's specializers.
Use the source spelling of each component when the reader supplied its range.
Named readtables and inactive forms can supply only the already-read value."
  (let* ((node (form-location-node location))
         (text (form-location-text location))
         (form (cst-node-value node))
         (size (%signature-size form (form-location-type location)))
         (prefix (feature-key text (cst-node-start node)))
         (out (make-bounded-output-stream +preview-signature-limit+))
         (parts (%signature-children node size)))
    (when prefix (format out "~A " prefix))
    (write-char #\( out)
    (if parts
        (loop for part in parts for first = t then nil
              do (unless first (write-char #\Space out))
                 (write-string text out :start (cst-node-start part) :end (cst-node-end part)))
        (let* ((name (and (consp (cdr form)) (second form)))
               (*package* (or (and (symbolp name) (symbol-package name)) *package*))
               (*print-case* :downcase) (*print-pretty* nil)
               (*print-circle* t) (*print-gensym* nil) (*print-readably* nil))
          (loop for tail = form then (cdr tail) for i below size
                while (consp tail)
                do (unless (zerop i) (write-char #\Space out))
                   (write-string (if (and (>= i 2) (null (car tail)))
                                     "()"
                                     (prin1-string-prefix (car tail)
                                                          (1+ +preview-signature-limit+)))
                                 out))))
    (write-char #\) out)
    (let ((signature (bounded-output-string out)))
      ;; PRIN1-STRING-PREFIX can stop early. Its output size does not tell
      ;; us the full signature length, so only mark the cutoff.
      (if (> (length signature) +preview-signature-limit+)
          (concatenate 'string (subseq signature 0 +preview-signature-limit+) " ... [truncated]")
          signature))))

(defun %preview-line-count (text start end)
  "Count whole lines in [START, END), including an unterminated final line."
  (+ (count #\Newline text :start start :end end)
     (if (and (< start end) (char/= #\Newline (char text (1- end)))) 1 0)))

(defun %preview-diff-side (text start end sign first)
  "Prefix each changed line with SIGN. Budget each side separately so a long
removal never crowds out the insertion. Leave room for the header and both
truncation notes within the 2048 character limit."
  (let ((out (make-bounded-output-stream +preview-diff-side-limit+)))
    (loop with pos = start
          while (< pos end)
          for newline = (position #\Newline text :start pos :end end)
          do (write-char sign out)
             ;; Keep the first edit visible even after a very long shared
             ;; prefix on a single line.
             (when (and (= pos start) (<= first (or newline end))
                        (> (- first pos) (floor +preview-diff-side-limit+ 2))
                        (> (+ 2 (- (or newline end) pos)) +preview-diff-side-limit+))
               (write-string "... [truncated] " out)
               (setf pos (- first 128)))
             (write-line text out :start pos :end (or newline end))
             (unless newline
               (write-line "\\ No newline at end of file" out)
               (return))
             (setf pos (1+ newline)))
    (bounded-output-string out)))

(defun %preview-diff (before after node operation)
  "Return a bounded, zero-context unified hunk and the signed line delta.
An edit splices one region. Drop only complete lines shared at either end,
without splitting the two files into lists of strings."
  (let ((first (mismatch before after)))
    (unless first (return-from %preview-diff (values "" 0)))
    ;; Identical adjacent forms can share a prefix past the chosen copy.
    ;; Cap it at the deletion or insertion site so the hunk names that copy.
    (setf first
          (min first
               (cond ((string= operation "insert_after")
                      (let ((nl (position #\Newline before :start (cst-node-end node))))
                        (if nl (1+ nl) (length before))))
                     ((string= operation "replace") (cst-node-end node))
                     (t (cst-node-start node)))))
    (flet ((line-start-p (text index)
             (or (zerop index) (char= #\Newline (char text (1- index))))))
      (let* ((start (1+ (or (position #\Newline before :end first :from-end t) -1)))
             (prefix (count #\Newline before :end start))
             (left (mismatch before after :from-end t :start1 start :start2 start))
             (right (+ left (- (length after) (length before))))
             ;; If the shared suffix begins mid-line on either side, keep
             ;; that line in the hunk on both sides.
             (end (if (and (line-start-p before left) (line-start-p after right))
                      left
                      (let ((newline (position #\Newline before :start left)))
                        (if newline (1+ newline) (length before)))))
             (new-end (+ right (- end left)))
             (removed (%preview-line-count before start end))
             (added (%preview-line-count after start new-end)))
        (values (format nil "@@ -~D,~D +~D,~D @@~%~A~&~A~&"
                        (if (zerop removed) prefix (1+ prefix)) removed
                        (if (zerop added) prefix (1+ prefix)) added
                        (%preview-diff-side before start end #\- first)
                        (%preview-diff-side after start new-end #\+ first))
                (- added removed))))))

(defun %annotate-preview (preview location file-path form-type form-name inserted)
  "Attach the selected source span and the effect of the final splice to PREVIEW."
  (let ((node (form-location-node location))
        (changed (gethash "would_change" preview))
        (operation (gethash "operation" preview)))
    (multiple-value-bind (diff delta)
        (%preview-diff (form-location-text location) (gethash "preview" preview) node operation)
      (setf (gethash "target" preview)
            (make-ht "file_path" file-path "form_type" form-type "form_name" form-name
                     "operation" operation "line" (cst-node-start-line node)
                     "start" (cst-node-start node) "end" (cst-node-end node))
            (gethash "matched_signature" preview) (%matched-signature location)
            (gethash "summary" preview)
            (make-ht "would_change" changed
                     "inserted_forms" (or (and changed inserted) 0)
                     "replaced_forms" (if (and changed (string= operation "replace")) 1 0)
                     "deleted_forms" (if (and changed (string= operation "delete")) 1 0)
                     "line_delta" delta)
            (gethash "diff" preview) diff)))
  preview)

(defun %repair-summary (warning fixes repaired-form &key include-form moved)
  "Return the text appended to a success summary when parinfer repaired the
content, or NIL when WARNING is NIL. Lists the changed lines and, when
INCLUDE-FORM is true, the repaired form itself (bounded by %TRUNCATE-SNIPPET).
MOVED is %VALIDATE-AND-REPAIR-CONTENT's fifth value: the forms the repair moved
out of the form the content's own parens put them in. When there are any they
are named (FORMAT-REPARENT-NOTE, issue #183): the repair follows indentation,
and where that disagrees with the parens the caller has to say which was
meant. Otherwise the relocation note (FORMAT-RELOCATION-NOTE: a closer
inserted on a line whose next code line sits at the same indentation) is the
one lisp-check-parens prints, so the two tools describe the same repair in the
same words. The bracket-opener reminder is part of WARNING, built by
%REPAIR-WARNING where the readtable is known."
  (when warning
    (with-output-to-string (s)
      (format s "~%WARNING: ~A" warning)
      (when fixes
        (format s "~%Changed lines:~A" (format-repair-lines fixes)))
      (let ((note (if moved
                      (format-reparent-note moved :target :content)
                      (format-relocation-note fixes repaired-form))))
        (when note
          (format s "~%~A" note)))
      (when include-form
        (format s "~%~%--- repaired form ---~%~A" (%truncate-snippet repaired-form))))))

(defun %replacement-target (location spliced file-path readtable)
  "Give the next edit a selector only if it resolves to the replacement itself.
For an active top-level definition only its node changes. Keep the other
nodes at their original offsets so the selector can still check skipped forms.
Do not run custom readers again to produce a hint."
  (let ((nodes (form-location-nodes location))
        (target (form-location-node location))
        (package-name (form-location-package-name location)))
    (when (and (not (form-location-inactive-p location))
               (member target nodes :test #'eq)
               (member readtable '(nil :standard))
               (notany (lambda (node) (%in-readtable-form-p (cst-node-value node))) nodes))
      ;; Ambiguous selectors and unreadable replacement identities have no hint.
      (ignore-errors
        (multiple-value-bind (forms problem)
            (parse-top-level-forms spliced :initial-package package-name
                                           :source-path (form-location-path location))
          (let* ((node (find :expr forms :key #'cst-node-kind))
                 (identity (and node (%definition-identity (cst-node-value node))))
                 (type (car identity))
                 (name (cdr identity)))
            (when (and (not problem) identity (uiop:string-prefix-p "def" type)
                       (<= (+ (length type) (length name)) +preview-signature-limit+)
                       (not (feature-key name 0))
                       (eq node (%find-target (substitute node target nodes) type name
                                             :text (form-location-text location)
                                             :readtable readtable :package-name package-name)))
              (make-ht "file_path" file-path "form_type" type "form_name" name))))))))

(defun %next-edit-note (target)
  "Describe a replacement to callers who see only the tool's text."
  (if target
      (format nil "~%For the next edit use form_type ~S and form_name ~S."
              (gethash "form_type" target) (gethash "form_name" target))
      (format nil "~%Use lisp-read-file to choose a target before the next edit.")))

(defun lisp-edit-form
       (&key file-path form-type form-name operation content dry-run
        (normalize-blank-lines nil) readtable guard)
  "Structured edit of a top-level Lisp form.
FILE-PATH may be absolute or relative to the project root. FORM-TYPE,
FORM-NAME, and OPERATION are always required. CONTENT is required for
replace/insert_before/insert_after but ignored for delete.

OPERATION must be one of: \"replace\", \"insert_before\", \"insert_after\", \"delete\".
Missing closing parentheses are auto-repaired using parinfer (non-delete ops).
replace takes one top-level form; insert_before and insert_after take one or
more, inserted in order as one block (%VALIDATE-AND-REPAIR-BLOCK), with only
the gaps between them normalised when NORMALIZE-BLANK-LINES is true.

When DRY-RUN is true, no changes are written; a preview hash-table is returned.
The same GUARD validation runs whether DRY-RUN is true or not.

READTABLE, if provided, specifies a named-readtable designator (e.g., :interpol-syntax)
to use for parsing both the file and the new content.

GUARD, if provided, is an edit_guard JSON object (clos-describe's edit_guard,
design doc 2026-09-16-clos-describe-fail-closed section 4.1), or the compact
token clos-describe prints for it in its content text -- the form a client
that renders only content[].text can actually get hold of. Either way it must
still describe the current file and target form; CL-MCP/SRC/LISP-EDIT-FORM-CORE:
%LOCATE-TARGET-FORM signals EDIT-GUARD-CONFLICT-ERROR, before any value is
returned and before anything is written, when it does not. Without GUARD,
this call behaves as before -- there is no guarantee the located form still
matches what an earlier read observed.

The whole read -> locate -> guard -> build -> write span runs under
CL-MCP/SRC/FS:WITH-FILE-LOCK for the target file, so cl-mcp's own concurrent
edits of one file are serialised: a second edit reads what the first wrote
instead of overwriting it from a stale copy. A DRY-RUN call takes the same
lock -- it reads the file, and excluding it would let it report a preview of a
file another thread is halfway through replacing -- but of course writes
nothing. The lock lives in this image, so only ONE cl-mcp process's calls are
ordered: an external editor, and equally a second cl-mcp server over the same
checkout, is not coordinated. GUARD remains the only check against one, and it
is a precondition, not a lock.

A replace keeps the #+/#- feature expressions in front of the target form
(%TARGET-FEATURE-PREFIX) when CONTENT does not start with its own and holds a
form for them.  CONTENT's own expressions are set aside while its form is
validated (%SPLIT-FEATURE-PREFIX), so a condition false in this process is
accepted, and put back in front of it. Edits that could remove or redirect
the argument of a stacked reader conditional are refused in both preview
and apply, at top level and among siblings inside a wrapper. Replacements
and insertions cannot introduce a new stack of expressions, even at EOF.
Every top-level form of an insertion is checked, including skipped forms.
When another form follows, an existing stack must be kept. A skipped target
whose source range may contain a sibling cannot be replaced or deleted.

A replace by the form already there changes nothing, normalized spacing
included.

Without DRY-RUN, return twelve values. The updated file text comes first,
followed by the parinfer warning, whether the file changed, the repair line
diff, the validated content, the bracket warning, any forms moved by
parinfer, the form count for an insert of more than one form, the feature
expressions a replace kept, whether normalization moved surrounding blank
lines, the matched form's starting line, and the feature expressions of an
inactive target. On deletion, only the updated text, change flag, line, and
inactive feature expressions can be non-NIL.

A dry run reports moved forms as \"repair_reparented\", a multi-form insert's
count as \"forms\", kept expressions as \"kept_feature_expression\", and blank
line changes as \"blank_lines_normalized\". Its \"target\" and \"matched_signature\"
describe the original definition. The \"summary\" counts forms and the net
change in lines, and \"diff\" shows a bounded excerpt of the final splice."
  ;; Keep the twelve-value Lisp API independent of the tool's next-edit hint.
  (multiple-value-bind (updated warning changed fixes validated bracket moved forms
                        kept normalized line inactive)
      (%edit-form :file-path file-path :form-type form-type :form-name form-name
                  :operation operation :content content :dry-run dry-run
                  :normalize-blank-lines normalize-blank-lines :readtable readtable :guard guard)
    (if dry-run
        updated
        (values updated warning changed fixes validated bracket moved forms
                kept normalized line inactive))))

(defun %edit-form (&key file-path form-type form-name operation content dry-run
                        normalize-blank-lines readtable guard include-next-target)
  "Perform LISP-EDIT-FORM and optionally return the next tool target as a final value."
  (unless
      (and (stringp file-path) (stringp form-type) (stringp form-name)
           (stringp operation))
    (error "file_path, form_type, form_name, and operation must be strings"))
  (unless (member dry-run '(t nil)) (error "dry-run must be boolean"))
  (unless (member normalize-blank-lines '(t nil))
    (error "normalize-blank-lines must be boolean"))
  (let* ((op-normalized (string-downcase operation))
         (op-key
          (cond ((string= op-normalized "replace") :replace)
                ((string= op-normalized "insert_before") :insert-before)
                ((string= op-normalized "insert_after") :insert-after)
                ((string= op-normalized "delete") :delete)
                (t (error "Unsupported operation: ~A" operation)))))
    (unless (or (eq op-key :delete) (stringp content))
      (error "content is required for ~A operation" operation))
    ;; Content is read, and repaired, by recursive readers.
    (when (stringp content)
      (check-lisp-nesting content))
    (with-file-lock ((%normalize-paths file-path))
      (multiple-value-bind (location rel)
          (%locate-target-form file-path form-type form-name readtable guard)
        (let* ((abs (form-location-path location))
               (original (form-location-text location))
               (nodes (form-location-nodes location))
               (target (form-location-node location))
               (target-snippet (form-location-snippet location))
               (file-package-name (form-location-package-name location))
               (inactive-p (form-location-inactive-p location))
               ;; An inactive form is reported since loading the file in this
               ;; server will show no change to that definition.
               (inactive-feature
                 (and inactive-p (feature-key original (cst-node-start target))))
               ;; NODES contains only top-level forms. Preserve blank lines
               ;; inside wrappers.
               (normalize-blank-lines (and normalize-blank-lines
                                           (member target nodes :test #'eq)
                                           t))
               ;; The caller's readtable, or the one in effect at the target.
               (content-readtable
                 (or readtable (%detect-readtable-before-node nodes target)))
               (active-readtable
                 (or (%resolve-named-readtable content-readtable) *standard-readtable*))
               (end (%trailing-line-comment-end original (cst-node-end target) active-readtable)))
          (flet ((finish-edit (updated &key spliced (validated-content nil validated-content-p)
                                        parinfer-warning repair-fixes bracket-warning reparented
                                        inserted kept-feature blank-lines-normalized)
                   (let ((would-change (not (string= original updated)))
                         ;; The existing FORMS field counts only readable forms.
                         (several-forms (and inserted (> inserted 1) inserted))
                         (path (namestring abs))
                         (line (cst-node-start-line target)))
                     (when would-change
                       (let ((problem (%conditional-argument-problem location op-key spliced)))
                         (when problem (error "~A" problem)))
                       (when (member op-key '(:insert-before :insert-after))
                         (setf inserted
                               (or (%check-inserted-conditionals spliced content-readtable
                                                                 file-package-name abs)
                                   inserted))))
                     (log-event :debug "lisp.edit.form" "path" path
                                "operation" op-normalized "form_type" form-type
                                "form_name" form-name "normalize_blank_lines"
                                normalize-blank-lines "bytes" (length updated) "dry_run"
                                dry-run "would_change" would-change)
                     (if dry-run
                         (let ((preview
                                 (make-ht "would_change" would-change
                                          "original" target-snippet
                                          "preview" updated
                                          "preview_form" (%preview-form-text op-key spliced))))
                           ;; Repair line numbers refer to the untrimmed content.
                           (when validated-content-p
                             (setf (gethash "validated_content" preview) validated-content))
                           (setf (gethash "file_path" preview) path
                                 (gethash "operation" preview) op-normalized
                                 (gethash "line" preview) line)
                           (when parinfer-warning
                             (setf (gethash "parinfer_warning" preview) parinfer-warning
                                   (gethash "repair_fixes" preview) repair-fixes
                                   (gethash "repair_reparented" preview) reparented))
                           (when bracket-warning
                             (setf (gethash "bracket_warning" preview) bracket-warning))
                           (when several-forms
                             (setf (gethash "forms" preview) several-forms))
                           (when kept-feature
                             (setf (gethash "kept_feature_expression" preview) kept-feature))
                           (when blank-lines-normalized
                             (setf (gethash "blank_lines_normalized" preview) t))
                           (when inactive-feature
                             (setf (gethash "inactive_form" preview) inactive-feature))
                           (%annotate-preview preview location file-path form-type form-name
                                              inserted))
                         (let ((next (and include-next-target would-change (eq op-key :replace)
                                          (%replacement-target location spliced file-path
                                                               readtable))))
                           (when would-change
                             (fs-write-file rel updated))
                           (values updated parinfer-warning would-change repair-fixes
                                   validated-content bracket-warning reparented several-forms
                                   kept-feature (and would-change blank-lines-normalized)
                                   line inactive-feature next))))))
            (when (eq op-key :delete)
              (return-from %edit-form
                (finish-edit (%apply-operation original target end op-key nil
                                               normalize-blank-lines active-readtable
                                               (%comment-floor nodes target)))))
            ;; Non-delete path: validate and repair content
            ;; Content is validated under the readtable in effect at the target:
            ;; the caller's argument, or an (in-readtable ...) earlier in the
            ;; file, as lisp-patch-form does.
            (let* (;; A replace's own feature expressions are set aside so that
                   ;; its form is validated whether or not their condition
                   ;; holds in this process.
                   (split (if (eq op-key :replace)
                              (multiple-value-list (%split-feature-prefix content))
                              (list content nil)))
                   (form-content (first split))
                   (own-prefix (second split))
                   ;; Checked here, before anything else reads the content.
                   (own-expressions (and own-prefix
                                         (%check-feature-prefix own-prefix (third split)))))
              (when (and own-prefix (null (%form-start form-content)))
                (error 'content-unrepairable-error
                       :kind "feature-expression" :offset (third split)
                       :message (format nil "content has the feature expression ~A ~
                                             but no form after it"
                                        (string-right-trim '(#\Space #\Tab #\Newline #\Return)
                                                           own-prefix))))
              (multiple-value-bind (validated-content parinfer-warning repair-fixes
                                    bracket-warning reparented form-count spans
                                    replacement-line-comment-p)
                  (if (member op-key '(:insert-before :insert-after))
                      (%validate-and-repair-block content content-readtable
                                                  file-package-name abs)
                      (multiple-value-bind (validated warning fixes bracket reparented
                                            line-comment-p)
                          (%validate-and-repair-content form-content content-readtable
                                                        file-package-name abs content)
                        (values validated warning fixes bracket reparented
                                nil nil line-comment-p)))
                ;; Replacing an active form with an inactive feature twin
                ;; would remove the definition this server reads.
                (unless inactive-p
                  (multiple-value-bind (twin why)
                      (%feature-twin original nodes target own-expressions validated-content
                                     content-readtable file-package-name)
                    (when twin
                      (%refuse-feature-twin original target twin why form-type form-name
                                            own-prefix (not (member twin nodes :test #'eq))))))
                (let* ((block-spliced
                         ;; Normalise only the gaps between a block's forms, and
                         ;; only where the gaps read the standard way.
                         (if (and spans normalize-blank-lines
                                  (%gap-syntax-standard-p active-readtable))
                             (%normalize-block-gaps validated-content spans
                                                    (source-newline original))
                             validated-content))
                       ;; The target's expressions are kept only when the
                       ;; content brings none and holds a form for them.
                       (target-prefix (and (eq op-key :replace) (null own-prefix)
                                           (%target-feature-prefix original target)))
                       (submitted (if own-prefix
                                      (%put-feature-prefix block-spliced own-prefix
                                                           (count #\Newline own-prefix))
                                      block-spliced))
                       (verbatim (if target-prefix
                                     (%put-feature-prefix submitted target-prefix)
                                     submitted))
                       (keep-verbatim (and (eq op-key :replace)
                                           (string= (%trim-outer-whitespace verbatim)
                                                    (%trim-outer-whitespace target-snippet))))
                       (formatted (if (or keep-verbatim
                                          (not (member content-readtable '(nil :standard))))
                                      submitted
                                      (format-source-line-endings submitted
                                                                  (source-newline original))))
                       (spliced (cond ((eq formatted submitted) verbatim)
                                      (target-prefix (%put-feature-prefix formatted target-prefix))
                                      (t formatted)))
                       ;; The expressions alone: a comment between them and
                       ;; the form is kept in the file but is no part of them.
                       (kept-feature (and target-prefix (%form-start block-spliced)
                                          (%feature-expressions-text target-prefix)))
                       ;; A replace by the form already there changes nothing:
                       ;; normalising its surroundings would rewrite the file
                       ;; for an edit that did not happen.
                       (same-form (and (eq op-key :replace)
                                       (string= (%trim-outer-whitespace spliced)
                                                (%trim-outer-whitespace target-snippet))))
                       (updated
                         (if same-form
                             original
                             (%apply-operation original target end op-key spliced
                                               normalize-blank-lines active-readtable
                                               (%comment-floor nodes target)
                                               replacement-line-comment-p)))
                       ;; Whether normalising moved the blank lines around a
                       ;; replaced form, compared with leaving them as they were.
                       (blank-lines-normalized
                         (and (eq op-key :replace) normalize-blank-lines (not same-form)
                              (not (string= updated
                                            (%apply-operation-preserve-spacing
                                             original target end :replace spliced
                                             active-readtable 0 replacement-line-comment-p))))))
                  (finish-edit updated
                               :spliced spliced
                               :validated-content validated-content
                               :parinfer-warning parinfer-warning
                               :repair-fixes repair-fixes
                               :bracket-warning bracket-warning
                               :reparented reparented
                               :inserted form-count
                               :kept-feature kept-feature
                               :blank-lines-normalized blank-lines-normalized))))))))))

(defun %resolve-guard-argument (args guard guard-token)
  "Return the guard LISP-EDIT-FORM should run with, or NIL for an unguarded
call.  ARGS is the tool's raw JSON argument table; GUARD and GUARD-TOKEN are
what EXTRACT-ARG pulled out of it.

Decided on whether the KEYS are present, not on whether their values are
true.  EXTRACT-ARG sees only a value, and YASON decodes both `null` and
`false` to NIL, so `\"guard_token\": null` is indistinguishable there from a
key that was never sent: the type check is skipped and the call proceeds
unguarded.  That is the one outcome a caller who asked for a guard must never
get -- it is the same downgrade PARSE-EDIT-GUARD-TOKEN refuses to make for a
token it cannot read -- so a key that is present is checked here even when its
value is NIL, and only a call that sent neither key runs unguarded."
  (flet ((present-p (key) (and args (nth-value 1 (gethash key args)))))
    (let ((guard-present (present-p "guard"))
          (token-present (present-p "guard_token")))
      (cond
        ;; Two spellings of one guard: refuse both rather than pick a winner,
        ;; so a caller that sent a stale one alongside a fresh one is told.
        ((and guard-present token-present)
         (error 'arg-validation-error :arg-name "guard_token"
                :message "pass either guard or guard_token, not both"))
        (token-present
         (unless (and (stringp guard-token) (plusp (length guard-token)))
           (error 'arg-validation-error :arg-name "guard_token"
                  :message (concatenate
                            'string
                            "guard_token must be the [guard: ...] token clos-describe "
                            "printed, as a string; omit the argument entirely to edit "
                            "without a guard")))
         guard-token)
        (guard-present
         (unless (hash-table-p guard)
           (error 'arg-validation-error :arg-name "guard"
                  :message (concatenate
                            'string
                            "guard must be an edit_guard object; omit the argument "
                            "entirely to edit without a guard")))
         guard)
        (t nil)))))

(define-tool "lisp-edit-form"
  :description "Edit an existing Lisp definition while preserving surrounding comments and
formatting. Use replace for exactly one top-level form. Before a rename, add all helpers
together with insert_before or insert_after on the original definition, then replace it.
If you replace first, use the new form_type and form_name from next_target when
available, or re-read the file with lisp-read-file.
Use delete to remove a definition. Non-delete operations can repair missing closing
parentheses using parinfer. Use dry_run to preview the edit."
  :args ((file_path :type :string :required t
                    :description "Target file path: relative to the project root, or absolute inside
it (absolute recommended). Files outside the project root, registered ASDF sources included, are
refused")
         (form_type :type :string :required t
                    :description "Form type to search, e.g., \"defun\", \"defmacro\", \"defmethod\".
A package prefix is ignored: \"asdf:defsystem\" and \"defsystem\" both match
(asdf:defsystem ...). A colon inside the name itself still matches as written
(\"def:thing\" or \"|def:thing|\" for (|DEF:THING| ...)); when the two readings
name different forms, the call is refused as ambiguous.")
         (form_name :type :string :required t
                    :description "Copy the name from lisp-read-file. Preserve vertical
bars and case in escaped symbols, e.g., |Foo| differs from foo. For defmethod include specializers,
e.g., \"print-object ((obj my-class) stream)\" (a method whose name is unique matches
by name alone). A name[N] suffix, 0-based, picks the Nth of several matches. For defstruct with
options \"(defstruct (name opts...) ...)\", use just the bare struct name.
Reader macro prefixes #: and : are stripped automatically, so
\"#:my-pkg\" and \"my-pkg\" both match \"(defpackage #:my-pkg ...).\"
A form under a #+/#- expression false in this server (another implementation's
branch) is named by its expressions in front of the name, as the file writes them:
\"#+ecl impl\". A plain name means the form this server reads, and reaches a
skipped one only when no read form has that name.")
         (operation :type :string :required t
                    :enum ("replace" "insert_before" "insert_after" "delete")
                    :description "Operation to perform")
         (content :type :string
                  :description "Lisp source for the operation. Required for replace/insert_before/insert_after.
Ignored for delete. replace takes exactly ONE top-level form. insert_before and
insert_after take one or more, inserted in the order given as one block, so
several new definitions go in with one call; comments between them stay where
they are. Comment-only content is accepted too.
replace keeps the #+/#- feature expressions written in front of the target form
when content starts with none of its own, and says so (kept_feature_expression);
start content with the expression it should have to change or drop the condition
(its form is checked whether or not that condition holds here). Comment-only
content keeps none. A form under an expression false here is not read: a plain
form_name targets its active twin, \"#+ecl name\" the skipped form; content
opening with expressions false here is refused, for a target this server reads,
when such a skipped form is the same definition as the target or the content,
since it would take away the definition this server uses.
Under the standard readtable, formatting line breaks use the file's dominant line ending.
Newlines in literal data are kept as supplied. Missing closing parentheses are
automatically repaired using parinfer; a block
is repaired as a whole and must then read as complete forms, or nothing is
written. A content_parse_error gives a line and column within content when
available. Pass the same content as code to lisp-check-parens for details.")
         (dry_run :type :boolean
                  :description "Preview without writing. Includes target, matched_signature,
summary with form counts and line_delta, and a bounded diff alongside the full preview.")
         (normalize_blank_lines :type :boolean
                                :default nil
                                :description "When false (default), an edit changes the form's own text and
nothing else: a replace swaps the form, a delete removes it and the gap after it, and
an insert takes the gap the file already has beside the target. When true, the blank
lines around the edited form are normalized too (one blank line between top-level
forms). In both modes, replace keeps an existing ; comment on the form's last line,
insert_after goes below it, and delete removes it with the form.")
         (readtable :type :string
                    :description "Named-readtable designator for files using custom reader macros.
Supports both keyword style ('interpol-syntax') and package-qualified style
('pokepay-syntax:pokepay-syntax'). NOTE: When specified, the standard CL reader
is used to locate forms instead of Eclector. Only needed when the file does not
declare its own (in-readtable ...): one earlier in the file is honoured automatically.
The edit is spliced into the file by position, so text outside the edited form,
comments included, is kept.")
         (guard :type :object
                :description "Edit guard from clos-describe's edit_guard (design doc
2026-09-16-clos-describe-fail-closed section 4.1): {version, path, abs_path,
file_digest, form_start, form_end, form_digest}. When given, the edit (including
dry_run) is refused with a conflict object, and nothing is written, unless the
file and the matched form still look exactly as observed. Without it, this call
behaves as before: the located form may not be the one an earlier read saw.")
         (guard-token :type :string
                      :description "The same edit guard in the compact one-line form
clos-describe prints beside a matched definition as [guard: ...]:
version|file_digest|form_start|form_end|form_digest|abs_path. Copy that token
verbatim; it is checked exactly as the guard object is. Use this rather than
'guard' when reading clos-describe's content text, which is where the token
appears. Passing both is an error, and so is sending either one as null,
false or any other non-token value: omit the argument entirely to edit
without a guard."))
  :body
  (progn
    (when (and (not content) (string/= (string-downcase operation) "delete"))
      (error 'arg-validation-error :arg-name "content"
             :message (format nil "content is required for ~A operation" operation)))
    (handler-case
        (multiple-value-bind (updated parinfer-warning changed-p repair-fixes
                              repaired-form bracket-warning reparented forms
                              kept-feature blank-lines-normalized target-line
                              inactive-feature next-target)
            (%edit-form :file-path file_path
                       :form-type form_type
                       :form-name form_name
                       :operation operation
                       :content content
                       :dry-run dry_run
                       :normalize-blank-lines normalize_blank_lines
                       :readtable (%parse-readtable-designator readtable)
                       :include-next-target t
                       :guard (%resolve-guard-argument args guard guard-token))
          (if dry_run
              ;; Keep the whole file in "preview". A text-only client also
              ;; needs the diff when the shortened snippets can hide an edit.
              ;; Repair line numbers refer to the untrimmed content.
              (let* ((preview (gethash "preview" updated))
                     (preview-form (gethash "preview_form" updated))
                     (would-change (eq t (gethash "would_change" updated)))
                     (original-form (gethash "original" updated))
                     (signature (gethash "matched_signature" updated))
                     (counts (gethash "summary" updated))
                     (diff (gethash "diff" updated))
                     (show-diff (and would-change
                                     (or (> (length original-form) +dry-run-snippet-limit+)
                                         (> (length preview-form) +dry-run-snippet-limit+))))
                     (pw (gethash "parinfer_warning" updated))
                     (bw (gethash "bracket_warning" updated))
                     (block-forms (gethash "forms" updated))
                     (dry-kept (gethash "kept_feature_expression" updated))
                     (dry-blank-lines (gethash "blank_lines_normalized" updated))
                     (dry-inactive (gethash "inactive_form" updated))
                     (summary
                      (format nil "Dry-run ~A~@[ of ~D forms~] on ~A ~A~@[ (line ~D)~] in ~A ~
                                   (~:[no change~;would change~])~
                                   ~%Matched ~A~%~D inserted, ~D replaced, ~D deleted. ~
                                   Line delta ~@D.~
                                   ~@[~A~]~@[~A~]~@[~A~]~@[~A~]~@[~%WARNING: ~A~]~
                                   ~@[~%~%--- diff ---~%~A~]~
                                   ~@[~%~%--- original ---~%~A~]~
                                   ~@[~%~%--- preview ---~%~A~]"
                              operation block-forms form_type form_name
                              (gethash "line" updated) file_path
                              would-change signature
                              (gethash "inserted_forms" counts)
                              (gethash "replaced_forms" counts)
                              (gethash "deleted_forms" counts)
                              (gethash "line_delta" counts)
                              (%inactive-form-note dry-inactive)
                              (%kept-feature-note dry-kept)
                              (%blank-lines-note dry-blank-lines)
                              (%repair-summary pw (gethash "repair_fixes" updated)
                                               (or (gethash "validated_content" updated)
                                                   preview-form)
                                               :moved (gethash "repair_reparented" updated))
                              bw
                              (and show-diff diff)
                              (%truncate-snippet original-form)
                              (%truncate-snippet preview-form))))
                (setf (gethash "would_change" counts) (json-bool would-change))
                (result id
                        (apply #'make-ht
                               "path" file_path
                               "operation" operation
                               "form_type" form_type
                               "form_name" form_name
                               "would_change" (json-bool would-change)
                               "target" (gethash "target" updated)
                               "matched_signature" signature
                               "summary" counts
                               "diff" diff
                               "original" original-form
                               "preview" preview
                               "preview_form" preview-form
                               "content" (text-content summary)
                               (append
                                (when pw
                                  (list "parinfer_warning" pw))
                                (when bw
                                  (list "bracket_warning" bw))
                                (when block-forms
                                  (list "forms" block-forms))
                                (when (gethash "line" updated)
                                  (list "line" (gethash "line" updated)))
                                (when dry-kept
                                  (list "kept_feature_expression" dry-kept))
                                (when dry-blank-lines
                                  (list "blank_lines_normalized" t))
                                (when dry-inactive
                                  (list "inactive_form" dry-inactive))))))
              (let ((summary
                     (cond
                       ((not changed-p)
                        (format nil
                                "No change to ~A ~A~@[ (line ~D)~] in ~A (content matches ~
                                 existing form)~@[~A~]~@[~%WARNING: ~A~]"
                                form_type form_name target-line file_path
                                (%repair-summary parinfer-warning repair-fixes
                                                 repaired-form :include-form t
                                                 :moved reparented)
                                bracket-warning))
                       (t
                        (format nil "Applied ~A~@[ of ~D forms~] to ~A ~A~@[ (line ~D)~] in ~A ~
                                     (~D chars)~@[~A~]~@[~A~]~@[~A~]~@[~A~]~@[~A~]~
                                     ~@[~%WARNING: ~A~]"
                                operation forms form_type form_name target-line file_path
                                (length updated)
                                (when (string-equal operation "replace")
                                  (%next-edit-note next-target))
                                (%inactive-form-note inactive-feature)
                                (%kept-feature-note kept-feature)
                                (%blank-lines-note blank-lines-normalized)
                                (%repair-summary parinfer-warning repair-fixes
                                                 repaired-form :include-form t
                                                 :moved reparented)
                                bracket-warning)))))
                (result id
                        (apply #'make-ht
                               "path" file_path
                               "operation" operation
                               "form_type" form_type
                               "form_name" form_name
                               "would_change" (json-bool changed-p)
                               "bytes" (length updated)
                               "content" (text-content summary)
                               (append
                                (when next-target
                                  (list "next_target" next-target))
                                (when bracket-warning
                                  (list "bracket_warning" bracket-warning))
                                (when forms
                                  (list "forms" forms))
                                (when target-line
                                  (list "line" target-line))
                                (when kept-feature
                                  (list "kept_feature_expression" kept-feature))
                                (when blank-lines-normalized
                                  (list "blank_lines_normalized" t))
                                (when inactive-feature
                                  (list "inactive_form" inactive-feature))))))))
      (content-unrepairable-error (e)
        (let* ((data (%content-error-data e content))
               (message
                 (format nil "~A~%Check content~@[ at line ~D, column ~D~]. ~
                              Pass it as code to lisp-check-parens."
                         (sanitize-for-json (princ-to-string e))
                         (gethash "line" data) (gethash "column" data))))
          (%edit-remediation id (protocol-version state) message data)))
      (edit-guard-conflict-error (e)
        (let* ((conflict (edit-guard-conflict e))
               (message (sanitize-for-json (princ-to-string e)))
               (conflict-ht (make-ht "reason" (getf conflict :reason)
                                     "expected" (getf conflict :expected)
                                     "actual" (getf conflict :actual))))
          (if (and (protocol-version state)
                   (string>= (protocol-version state) "2025-11-25"))
              (result id (make-ht "content" (text-content message)
                                  "isError" t
                                  "conflict" conflict-ht))
              (rpc-error id -32602 message conflict-ht))))
      (file-unparseable-error (e)
        (tool-error id (sanitize-for-json (princ-to-string e))
                    :protocol-version (protocol-version state)))
      (multiple-top-level-forms-error ()
        (%edit-remediation id (protocol-version state)
                           (%multiple-top-level-forms-error-message)
                           (%multiple-top-level-forms-error-data)))
      ;; A rejected guard argument is an argument error, not an internal one.
      ;; Without this clause the generic ERROR clause below would relabel it
      ;; -32603, unlike every other argument this tool refuses -- and
      ;; %RESOLVE-GUARD-ARGUMENT signals from inside the call below, so
      ;; DEFINE-TOOL's own ARG-VALIDATION-ERROR handler never sees it.
      (arg-validation-error (e)
        (tool-error id (princ-to-string e)
                    :protocol-version (protocol-version state)))
      (error (e)
        (let ((msg (sanitize-for-json
                    (sanitize-error-message (bounded-princ-to-string e)))))
          (if (and (protocol-version state)
                   (string>= (protocol-version state) "2025-11-25"))
              (result id (make-ht "content" (text-content msg) "isError" t))
              (rpc-error id -32603 msg)))))))
