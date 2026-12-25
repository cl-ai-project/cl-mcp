;;;; src/tools/response-builders.lisp
;;;;
;;;; Shared response builders used by both the MCP tool wrappers
;;;; (inline execution path) and the worker handlers.  Centralizes
;;;; the response structure so changes only need to happen in one place.

(defpackage #:cl-mcp/src/tools/response-builders
  (:use #:cl)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:text-content #:json-bool)
  (:import-from #:cl-mcp/src/wire/framing #:+max-json-line-bytes+)
  (:import-from #:cl-mcp/src/object-registry
                #:inspectable-p #:register-object)
  (:import-from #:cl-mcp/src/inspect-core
                #:generate-result-preview
                #:inspection-continuation-text
                #:format-inspect-elements)
  (:import-from #:cl-mcp/src/utils/sanitize
                #:sanitize-for-json)
  (:import-from #:cl-mcp/src/utils/deadline #:elapsed-milliseconds)
  (:import-from #:cl-mcp/src/utils/paths
                #:normalize-path-for-display)
  (:import-from #:alexandria
                #:copy-hash-table)
  ;; No cycle: macroexpand-core imports only cl-mcp/src/utils/sanitize and
  ;; cl-mcp/src/utils/printing.
  (:import-from #:cl-mcp/src/macroexpand-core
                #:macroexpand-forms
                #:macroexpand-package-error
                #:*backquote-template-marker*
                #:*shadowed-binding-marker*)
  (:import-from #:cl-mcp/src/repl-core
                #:*default-max-output-length*)
  (:import-from #:cl-mcp/src/warning-records
                #:load-failure-hint)
  (:export #:build-eval-response
           #:build-load-system-response
           #:build-run-tests-response
           #:build-code-find-response
           #:build-code-describe-response
           #:build-code-describe-not-found-response
           #:build-tool-refusal-response
           #:build-code-find-references-response
           #:build-inspect-response
           #:build-macroexpand-response
           #:expand-and-build-response))

(in-package #:cl-mcp/src/tools/response-builders)

(defun %inspection-for-json (node)
  "Preserve NIL booleans and lists for Lisp callers, using false and [] on the wire.
Walk the finite inspection tree, never the inspected objects. Primitive values
and references need no copy. Hash entries, slots and dotted tails wrap children."
  (unless (and (hash-table-p node)
               (or (gethash "meta" node)
                   (hash-table-p (gethash "key" node))
                   (hash-table-p (gethash "value" node))))
    (return-from %inspection-for-json node))
  (let ((copy (copy-hash-table node))
        (meta (gethash "meta" node)))
    (when meta
      (multiple-value-bind (flag present) (gethash "truncated" meta)
        (when (and present (null flag))
          (setf (gethash "meta" copy) (copy-hash-table meta)
                (gethash "truncated" (gethash "meta" copy)) (json-bool nil)))))
    (dolist (key '("elements" "entries" "slots" "dimensions"))
      (multiple-value-bind (rows present) (gethash key node)
        (when present
          (setf (gethash key copy) (or (map 'list #'%inspection-for-json rows) #())))))
    (dolist (key '("key" "value"))
      (when (hash-table-p (gethash key node))
        (setf (gethash key copy) (%inspection-for-json (gethash key node)))))
    copy))

(defun %build-error-context-ht (error-context)
  "Build a hash-table from an error-context plist for JSON serialization.
ERROR-CONTEXT is a plist with keys :condition-type, :message, :restarts,
and :frames as returned by repl-eval.
frames holds the frames CAPTURE-ERROR-CONTEXT recorded, every one: those of the
code that signalled, from the frame that signalled down to the form repl-eval
evaluated.  A frame of SBCL's own code carries implementation, true.
frames_truncated is present, true, when the code's stack held more frames than
were recorded (:FRAMES-TRUNCATED), and frames_total then says how many."
  (let ((ht (make-ht
             "condition_type" (sanitize-for-json (getf error-context :condition-type))
             "message" (sanitize-for-json (getf error-context :message))
             "restarts"
             (coerce
              (mapcar (lambda (r)
                        (make-ht "name" (sanitize-for-json (getf r :name))
                                 "description" (sanitize-for-json (getf r :description))))
                      (getf error-context :restarts))
              'vector)
             "frames"
             (coerce
              (mapcar (lambda (f)
                        (let ((fht (make-ht
                                    "index" (getf f :index)
                                    "function" (sanitize-for-json (getf f :function))
                                    "source_file" (getf f :source-file)
                                    "source_line" (getf f :source-line)
                                    "locals"
                                    ;; A vector, so a frame with none is
                                    ;; [] on the wire rather than null.
                                    (coerce
                                     (mapcar (lambda (l)
                                               (let ((lht (make-ht
                                                           "name" (sanitize-for-json
                                                                   (getf l :name))
                                                           "value" (sanitize-for-json
                                                                    (getf l :value)))))
                                                 (when (getf l :object-id)
                                                   (setf (gethash "object_id" lht)
                                                         (getf l :object-id)))
                                                 (when (getf l :object-id-omitted)
                                                   (setf (gethash "object_id_omitted" lht) t))
                                                 (when (getf l :preview)
                                                   (setf (gethash "preview" lht)
                                                         (%inspection-for-json (getf l :preview))))
                                                 lht))
                                             (getf f :locals))
                                     'vector))))
                          (when (getf f :implementation)
                            (setf (gethash "implementation" fht) t))
                          fht))
                      (getf error-context :frames))
              'vector))))
    (when (getf error-context :frames-truncated)
      (setf (gethash "frames_truncated" ht) t)
      (when (getf error-context :frames-total)
        (setf (gethash "frames_total" ht) (getf error-context :frames-total))))
    ht))

(defparameter *backtrace-frames-shown* 5
  "Entries listed in repl-eval's backtrace text (%BACKTRACE-ENTRIES): the first
ones less one, and the outermost; the frames of those between are counted, and
all are in error_context.frames.")

(defparameter *locals-shown-per-frame* 10
  "Locals listed per backtrace frame in repl-eval's content text; the rest are
counted.  A frame compiled at (debug 3) can hold more names than a reader
wants at once, and the whole response is bounded again by max_output_length.")

(defparameter *locals-value-max-chars* 200
  "Characters of one local's printed value written into the backtrace text.

print_level and print_length do NOT bound this.  Per the standard they limit
the depth and the element count of a printed structure, and neither applies to
a string, a symbol name or a bignum: a local holding a 100 KB request body
prints all of it.  Without a cap here the first such local spends the whole
max_output_length budget, and the locals after it -- and every caller frame
below it -- fall off the end of the text a client actually reads.")

(defparameter *locals-preview-max-lines* 20
  "Lines of one local's expanded preview written into the backtrace text.
preview_max_elements bounds how wide each level of a preview is, but a raised
locals_preview_max_depth multiplies those levels together, so the rendered
body needs a bound of its own.")

(defun %clip-local-text (text limit)
  "Return TEXT, or its first LIMIT characters marked as cut.
The marker carries the full length, because the useful thing about a value too
big to show is usually how big it is."
  (if (and (stringp text) (> (length text) limit))
      (format nil "~A… [cut, ~D chars]" (subseq text 0 limit) (length text))
      text))

(defun %write-frame-locals (stream frame indent)
  "Write FRAME's locals to STREAM, one per line, indented INDENT spaces.
Writes nothing when the frame has none.

Locals are what a backtrace is read for, and they were reaching the caller
only as error_context.frames[].locals -- a sibling JSON field a client that
renders content[].text never sees.  That made locals_preview_frames and its
three companion arguments produce no observable output at all, so the
debugging procedure in prompts/repl-driven-development.md could be followed
exactly and return nothing.

Every displayed frame gets its locals, because CL-MCP/SRC/FRAME-INSPECTOR's
%FRAME-LOCALS collects a name and a printed value for all of them regardless
of that argument.  What locals_preview_frames selects is the structural
preview attached to a non-primitive local in the top N frames, and that is
what gets expanded underneath the local's own line here -- so the argument is
visible in the text exactly where it does its work.

Each value and each preview line is cut at *LOCALS-VALUE-MAX-CHARS*, and the
preview at *LOCALS-PREVIEW-MAX-LINES* lines.  That is not tidiness: the text
is truncated whole at max_output_length afterwards, so without a per-value
bound one local holding a large string would push the locals after it, and
every caller frame below it, off the end -- taking away frames that were
visible before locals were written here at all."
  (let ((locals (getf frame :locals)))
    (when locals
      (let ((pad (make-string indent :initial-element #\Space))
            (item-pad (make-string (+ indent 2) :initial-element #\Space))
            (preview-pad (make-string (+ indent 4) :initial-element #\Space))
            (shown 0))
        (format stream "~&~Alocals:" pad)
        (dolist (local locals)
          (when (>= shown *locals-shown-per-frame*)
            (format stream "~&~A... and ~D more"
                    item-pad (- (length locals) shown))
            (return))
          (incf shown)
          (format stream "~&~A~A = ~A~@[  [object-id: ~A]~]"
                  item-pad
                  (sanitize-for-json (getf local :name))
                  (%clip-local-text (sanitize-for-json (getf local :value))
                                    *locals-value-max-chars*)
                  (getf local :object-id))
          (case (getf local :object-id-omitted)
            (:cleared (write-string "  [object registry cleared]" stream))
            (:stack (write-string "  [stack-allocated data, no object id]" stream))
            (:scan-limit (write-string "  [lifetime check limit, no object id]" stream))
            ((t) (write-string "  [object id limit reached]" stream)))
          (let ((preview (getf local :preview)))
            (when (hash-table-p preview)
              (let ((body (format-inspect-elements preview :header nil))
                    (written 0))
                ;; The preview's own indentation is kept and shifted whole, so
                ;; its nesting (Entries: above its rows) still reads as nesting.
                (dolist (line (uiop:split-string body :separator '(#\Newline)))
                  (when (plusp (length (string-trim " " line)))
                    (when (>= written *locals-preview-max-lines*)
                      (format stream "~&~A… (preview cut)" preview-pad)
                      (return))
                    (incf written)
                    (format stream "~&~A~A" preview-pad
                            (%clip-local-text line *locals-value-max-chars*))))))))))))

(defun %contiguous-run (frames predicate)
  "Return the longest prefix of FRAMES whose frames all satisfy PREDICATE and
follow one another on the stack (their :INDEX values are consecutive)."
  (let ((run '()))
    (loop for frame in frames
          for previous = nil then (first run)
          while (and (funcall predicate frame)
                     (or (null previous)
                         (eql (getf frame :index) (1+ (or (getf previous :index) -2)))))
          do (push frame run))
    (nreverse run)))

(defun %backtrace-entries (frames)
  "Group FRAMES, a capture's frames innermost first, into the entries the
backtrace text lists, each a plist with :KIND and :COUNT, the frames it stands
for:
  :FRAME          -- one frame (:FRAME), written whole
  :REPEAT         -- the middle of a run of three or more consecutive frames of
                     one function (:FUNCTION, :FIRST and :LAST their indexes),
                     whose first and last frames are :FRAME entries around it
  :IMPLEMENTATION -- consecutive frames of SBCL's own code (:FRAMES)
  :GAP            -- frames the capture did not record, between two it did.
Only what the frames are -- their order, their names, whether SBCL's own --
decides the grouping; nothing is left out."
  (let ((entries '())
        (rest frames)
        (previous nil))
    (loop while rest
          do (let* ((frame (first rest))
                    (index (getf frame :index)))
               (when (and previous index (getf previous :index)
                          (> index (1+ (getf previous :index))))
                 (push (list :kind :gap :count (- index (getf previous :index) 1))
                       entries))
               (let ((run (if (getf frame :implementation)
                              (%contiguous-run rest (lambda (f) (getf f :implementation)))
                              (%contiguous-run
                               rest (lambda (f)
                                      (and (not (getf f :implementation))
                                           (equal (getf f :function)
                                                  (getf frame :function))))))))
                 (cond
                   ((getf frame :implementation)
                    (push (list :kind :implementation :count (length run) :frames run)
                          entries))
                   ((>= (length run) 3)
                    (let ((middle (butlast (rest run))))
                      (push (list :kind :frame :count 1 :frame (first run)) entries)
                      (push (list :kind :repeat :count (length middle)
                                  :function (getf frame :function)
                                  :first (getf (first middle) :index)
                                  :last (getf (car (last middle)) :index))
                            entries)
                      (push (list :kind :frame :count 1 :frame (car (last run))) entries)))
                   (t
                    (dolist (f run)
                      (push (list :kind :frame :count 1 :frame f) entries))))
                 (setf previous (car (last run))
                       rest (nthcdr (length run) rest)))))
    (nreverse entries)))

(defparameter *implementation-names-shown* 3
  "Names listed for one run of SBCL frames in repl-eval's backtrace text.")

(defun %write-backtrace-entry (stream entry)
  "Write ENTRY, one of %BACKTRACE-ENTRIES', to STREAM."
  (ecase (getf entry :kind)
    (:frame
     (let ((frame (getf entry :frame)))
       (format stream "~&  ~A: ~A~@[ (~A~@[:~A~])~]"
               (or (getf frame :index) "?")
               (sanitize-for-json (or (getf frame :function) ""))
               (sanitize-for-json (getf frame :source-file))
               (getf frame :source-line))
       (%write-frame-locals stream frame 5)))
    (:repeat
     (format stream "~&  ~D-~D: ~D more call~:P of the same function"
             (getf entry :first) (getf entry :last) (getf entry :count)))
    (:implementation
     ;; SBCL's own code: named, so nothing is hidden, but without locals,
     ;; which error_context.frames keeps.
     (let* ((frames (getf entry :frames))
            (names (mapcar (lambda (f) (sanitize-for-json (or (getf f :function) "")))
                           frames))
            (shown (subseq names 0 (min (length names) *implementation-names-shown*))))
       (format stream "~&  ~A~@[-~A~]: ~{~A~^, ~}~@[, and ~D more~] (SBCL)"
               (or (getf (first frames) :index) "?")
               (and (rest frames) (getf (car (last frames)) :index))
               shown
               (and (> (length names) (length shown))
                    (- (length names) (length shown))))))
    (:gap
     (format stream "~&  ... ~D frame~:P not recorded here" (getf entry :count)))))

(defun %write-backtrace (stream error-context)
  "Write repl-eval's backtrace text for ERROR-CONTEXT to STREAM: its frames as
%BACKTRACE-ENTRIES groups them, the first *BACKTRACE-FRAMES-SHOWN* entries less
one and the outermost, with a line counting the frames of those between.
Writes nothing when ERROR-CONTEXT records no stack (a reader error)."
  (let* ((frames (getf error-context :frames))
         (total (or (getf error-context :frames-total) (length frames)))
         (truncated (getf error-context :frames-truncated))
         (limit (max 1 *backtrace-frames-shown*)))
    (cond
      (frames
       (let* ((entries (%backtrace-entries frames))
              (shown (if (> (length entries) limit)
                         (append (subseq entries 0 (1- limit)) (last entries))
                         entries))
              (left-out (reduce #'+ (set-difference entries shown) :key
                                (lambda (e) (getf e :count)))))
         (format stream "~&Backtrace:")
         (loop for entry in shown
               for position from 1
               do (when (and (plusp left-out) (= position limit))
                    (format stream "~&  ... ~D more frame~:P left out here; error_context.frames ~
                                    has ~:[all ~D of them~;~D of the ~D~]"
                            left-out truncated (length frames) total))
                  (%write-backtrace-entry stream entry))
         (when (and truncated (<= (length entries) limit))
           (if (> total (length frames))
               (format stream "~&  (error_context.frames has ~D of the ~D)"
                       (length frames) total)
               (format stream "~&  (the stack held more frames than error_context.frames ~
                               records)")))))
      ((eql (getf error-context :frames-total) 0)
       (format stream "~&Backtrace: none -- the form evaluated signalled it itself")))))

(defun build-eval-response
    (printed raw-value stdout stderr error-context
     &key (retain-result t)
          evaluation-start
          include-result-preview
          (preview-max-depth 1)
          (preview-max-elements 8)
          max-output-length
          timed-out)
  "Build the standard repl-eval response hash-table.
Called by both the inline tool path and the worker handler.
Returns content, stdout, stderr, the outcome for the tool to publish if
negotiated, and optional result_object_id, result_preview, and error_context.
The content text includes stdout/stderr/error-context/object-id
so that MCP clients rendering only content[].text still see them --
each displayed frame's locals included (%WRITE-FRAME-LOCALS), with the
structural preview of one from a locals_preview_frames frame expanded
under it.

With RETAIN-RESULT false, omit the result handle and skip the entire preview
so nested objects never enter the registry. Error diagnostics are independent.

EVALUATION-START is an optional internal clock reading just before REPL-EVAL.
Report the time spent in the evaluator before building any result preview.
The queue wait is zero locally. The proxy records the actual wait for a worker.

TIMED-OUT, repl-eval's sixth value, marks the response an error whose
execution_status is \"execution-unknown\"."
  ;; Classify before clipping the text or projecting the diagnostic. Neither
  ;; the printed value nor the presence of frames identifies the outcome.
  (let* ((outcome (cond (timed-out "timeout")
                        ((getf error-context :diagnostic-capture-failed)
                         "diagnostics-unavailable")
                        (error-context "condition")
                        (t "returned")))
         (ht (make-ht "stdout" stdout "stderr" stderr
                      "structuredContent" (make-ht "outcome" outcome)))
         (object-id nil)
         (effective-limit (or max-output-length *default-max-output-length*)))
    (when evaluation-start
      (setf (gethash "evaluation_ms" ht) (elapsed-milliseconds evaluation-start)
            (gethash "queue_wait_ms" ht) 0))
    ;; Determine object-id (needed for text enrichment below)
    (when (and retain-result (null error-context) (inspectable-p raw-value))
      (if include-result-preview
          (handler-case
              (let ((preview (generate-result-preview
                              raw-value
                              :max-depth preview-max-depth
                              :max-elements preview-max-elements)))
                (setf object-id (gethash "id" preview))
                (setf (gethash "result_object_id" ht) object-id)
                (setf (gethash "result_preview" ht) (%inspection-for-json preview)))
            (serious-condition ()
              ;; Fall back to simple registration without preview
              (let ((oid (register-object raw-value)))
                (when oid
                  (setf object-id oid)
                  (setf (gethash "result_object_id" ht) oid)))))
          (let ((oid (register-object raw-value)))
            (when oid
              (setf object-id oid)
              (setf (gethash "result_object_id" ht) oid)))))
    (when error-context
      (setf (gethash "error_context" ht)
            (%build-error-context-ht error-context)))
    (when timed-out
      ;; A timeout is not a result.  The evaluation was stopped partway, or
      ;; could not be stopped at all, so whether it did what it was asked --
      ;; and what it changed -- is not known.
      (setf (gethash "isError" ht) t
            (gethash "execution_status" ht) "execution-unknown"))
    ;; Build enriched text for content[].text so MCP clients see everything
    (let* ((preview (gethash "result_preview" ht))
           (details (gethash "error_context" ht))
           (ctype (or (and details (gethash "condition_type" details)) "ERROR"))
           (message (and details (gethash "message" details)))
           (same-message (and details (equal printed message)))
           (next (and preview (inspection-continuation-text preview)))
           (marker (when object-id (format nil "[object-id: ~A]~@[~%~A~]" object-id next)))
           ;; Keep the continuation visible to a text-only client even when
           ;; the printed value alone would consume the whole display budget.
           (lead-with-marker (and next
                                  (> (+ (length printed) 1 (length marker)) effective-limit)))
           (enriched
            (with-output-to-string (s)
              (when lead-with-marker (write-line marker s))
              ;; Keep the headline at the top even when stdout fills the budget.
              (when same-message (format s "[~A] " ctype))
              (write-string printed s)
              (when (and marker (not lead-with-marker))
                (format s "~&~A" marker))
              (when (and stdout (plusp (length stdout)))
                (format s "~&~%;; stdout~%~A" stdout))
              (when (and stderr (plusp (length stderr)))
                (format s "~&~%;; stderr~%~A" stderr))
              (when error-context
                (let ((restarts (getf error-context :restarts)))
                  (cond
                    ((not same-message)
                     (format s "~&~%[~A] ~A" ctype (or message "")))
                    ((and (or restarts (getf error-context :frames))
                          (or (plusp (length stdout)) (plusp (length stderr))))
                     (format s "~&~%")))
                  (when restarts
                    (format s "~&Restarts: ~{~A~^, ~}"
                            (mapcar (lambda (r)
                                      (sanitize-for-json (getf r :name)))
                                    restarts)))
                  (%write-backtrace s error-context))))))
      (setf (gethash "content" ht)
            (text-content
             (if (> (length enriched) effective-limit)
                 (concatenate 'string
                              (subseq enriched 0 effective-limit)
                              "...(truncated)")
                 enriched))))
    ht))

(defparameter *load-full-warnings-shown* 20
  "Full warnings listed one by one in load-system's text; the rest are counted.")

(defparameter *load-style-kinds-shown* 8
  "Kinds of style warning listed in load-system's text; the rest are counted.")

(defparameter *load-warning-places-shown* 3
  "Places listed for one kind of style warning in load-system's text; the rest
are counted.")

(defparameter *load-outside-kinds-shown* 8
  "Kinds of full warning from outside the project listed in load-system's text;
the rest are counted.")

(defun %load-warning-records (ht severity)
  "Return HT's warning records of SEVERITY, \"warning\" or \"style-warning\", as a
list in the order they were signalled."
  (remove-if-not (lambda (record) (equal severity (gethash "severity" record)))
                 (coerce (gethash "warning_records" ht) 'list)))

(defun %fails-compile-p (record)
  "True when RECORD, one of load-system's warning records, is a full warning
signalled while a file compiled: the kind COMPILE-FILE reports failure for."
  (gethash "fails_compile" record))

(defun %load-warning-place (record)
  "Return RECORD's place as \"file:line (defun name)\", with as much of it as
RECORD has, or NIL for a warning that was not signalled during a compilation."
  (let ((file (gethash "file" record)))
    (when file
      (format nil "~A~@[:~D~]~@[ ~A~]"
              file (gethash "line" record) (gethash "form" record)))))

(defun %load-warning-count-text (full style)
  "Return \"1 warning, 3 style warnings\" for FULL and STYLE, two counts, or NIL
when both are zero."
  (let ((parts (remove nil
                       (list (and (plusp full) (format nil "~D warning~:P" full))
                             (and (plusp style)
                                  (format nil "~D style warning~:P" style))))))
    (when parts
      (format nil "~{~A~^, ~}" parts))))

(defun %write-full-warnings (stream records)
  "Write RECORDS, full warnings, to STREAM: each message whole, its further
lines indented under the first, then its place.  A full warning is what a build
fails on, so none is summed up; *LOAD-FULL-WARNINGS-SHOWN* only bounds a flood."
  (loop for record in records
        for shown from 1 to *load-full-warnings-shown*
        do (with-input-from-string (in (or (gethash "message" record) ""))
             (loop for line = (read-line in nil)
                   for first-p = t then nil
                   while line
                   do (format stream "~%~:[    ~;  ~]~A" first-p line)))
           (let ((place (%load-warning-place record)))
             (when place
               (format stream "~%    at ~A" place))))
  (let ((hidden (- (length records) *load-full-warnings-shown*)))
    (when (plusp hidden)
      (format stream "~%  ... and ~D more warning~:P (all are in warning_records)"
              hidden))))

(defparameter *headline-max-chars* 200
  "Characters of a warning's headline (%HEADLINE) written into load-system's text.")

(defun %headline (text)
  "Return TEXT's first sentence or line: its first non-blank line, continued by
the lines after it while what is taken so far ends in no . : ! or ?, joined by
single spaces.  What the joining adds is cut at *HEADLINE-MAX-CHARS*; a first
line longer than that is kept whole, as it always was.  SBCL breaks some
messages at fixed places mid-sentence (\"... of the symbol (X), not the\" /
\"dynamic binding ...\"), and puts advice or the offending form on the lines after
a sentence that ends."
  (let ((taken '()))
    (loop for line in (uiop:split-string text :separator '(#\Newline))
          for trimmed = (string-trim '(#\Space #\Tab) line)
          until (and taken (zerop (length trimmed)))
          do (unless (zerop (length trimmed))
               (push trimmed taken))
          until (and taken
                     (member (char (first taken) (1- (length (first taken))))
                             '(#\. #\: #\! #\?))))
    (let* ((lines (reverse taken))
           (headline (format nil "~{~A~^ ~}" lines))
           (limit (max *headline-max-chars* (length (or (first lines) "")))))
      (if (> (length headline) limit)
          (concatenate 'string (string-right-trim " " (subseq headline 0 limit)) "...")
          headline))))

(defun %in-project-p (record)
  "True unless RECORD, a load-system warning record, says it came from outside the
project.  A record without \"in_project\" -- one nothing tells the origin of, or
one made by hand -- counts as the project's: it is listed whole, as every
warning was before, rather than hidden in the summary."
  (multiple-value-bind (value presentp) (gethash "in_project" record)
    (or (not presentp) (eq value t))))

(defun %write-outside-warnings (stream records)
  "Write RECORDS, full warnings from outside the project, to STREAM summed up by
kind: how many there are of the kind, when more than one, and the first one's
headline (%HEADLINE), marked as an example when the others read differently.  Nothing in
them is the project's to fix, so none is listed whole; *LOAD-OUTSIDE-KINDS-SHOWN*
kinds are written, the rest counted, and every record stays in warning_records."
  (let ((kinds '()))
    (dolist (record records)
      (let ((entry (assoc (gethash "kind" record) kinds :test #'equal)))
        (if entry
            (setf (cdr entry) (append (cdr entry) (list record)))
            (setf kinds (append kinds (list (list (gethash "kind" record) record)))))))
    (format stream "~%  ~D from outside the project's files, by kind (all are in ~
warning_records):"
            (length records))
    (loop for (nil . members) in kinds
          for shown from 1 to *load-outside-kinds-shown*
          do (let ((headlines (mapcar #'%record-headline members)))
               (format stream "~%    ~@[~Dx ~]~:[e.g. ~;~]~A"
                       (and (rest members) (length members))
                       (every (lambda (headline) (string= headline (first headlines)))
                              headlines)
                       (first headlines))))
    (let ((hidden (- (length kinds) *load-outside-kinds-shown*)))
      (when (plusp hidden)
        (format stream "~%    ... and ~D more kind~:P" hidden)))))

(defun %write-load-warnings (stream records)
  "Write RECORDS, full warnings, to STREAM: the project's own whole and with their
places (%WRITE-FULL-WARNINGS), then those from outside it summed up
(%WRITE-OUTSIDE-WARNINGS).  A project's dependencies load first, so in the order
signalled their warnings took every listed line and hid the project's."
  (let ((own (remove-if-not #'%in-project-p records))
        (outside (remove-if #'%in-project-p records)))
    (when own
      (%write-full-warnings stream own))
    (when outside
      (%write-outside-warnings stream outside))))

(defun %project-variance-p (full details)
  "True when the project has a package at variance with its DEFPACKAGE: one of
FULL, the full warning records, from the project says so, or, for a result
without records, DETAILS, the warning text, does.  A dependency at variance is
left out: a dependency can be at variance on every fresh load too (two systems
defining one package), where the hint would throw the worker away for nothing,
and the load went on either way.  After an update that changed a dependency's
exports a fresh worker would cure it, but the warning does not tell the two
cases apart, and the hint is still given when a compile is refused for it."
  (if full
      (some (lambda (record)
              (and (%in-project-p record)
                   ;; By its class: an "also uses" or "also shadows" variance
                   ;; is one as much as "also exports".
                   (equal "SB-INT:PACKAGE-AT-VARIANCE" (gethash "class" record))))
            full)
      (and (stringp details)
           (some (lambda (phrase) (search phrase details))
                 '("also exports" "also uses" "also shadows"))
           t)))

(defun %place-precedes-p (a b)
  "True when load-system warning record A is listed before B: by file, then by
line, and a record with a place before one without."
  (let ((file-a (gethash "file" a))
        (file-b (gethash "file" b)))
    (cond ((null file-a) nil)
          ((null file-b) t)
          ((string< file-a file-b) t)
          ((string< file-b file-a) nil)
          (t (< (or (gethash "line" a) 0) (or (gethash "line" b) 0))))))

(defun %project-first (records)
  "Return RECORDS, load-system warning records, the project's (%IN-PROJECT-P)
before the rest, each part in file and line order (%PLACE-PRECEDES-P)."
  (stable-sort (stable-sort (copy-list records) #'%place-precedes-p)
               (lambda (a b) (and (%in-project-p a) (not (%in-project-p b))))))

(defun %record-headline (record)
  "Return the headline (%HEADLINE) of RECORD's message, a load-system warning
record's."
  (%headline (or (gethash "message" record) "")))

(defun %write-style-warnings (stream records)
  "Write RECORDS, style warnings, to STREAM summed up by kind: how many there are
of the kind and the first *LOAD-WARNING-PLACES-SHOWN* of them, the project's
before a dependency's, each in file and line order (%PROJECT-FIRST).  A kind
whose warnings all read the same is headed by that headline (%HEADLINE) and lists
their places; otherwise no one message stands for the kind -- SBCL signals every
unused variable with one format control, whatever the variable -- so each
listed warning gives its place and its own headline.

Kinds holding a warning of the project's come first, each part in the order the
kinds first appeared.  *LOAD-STYLE-KINDS-SHOWN* kinds are written so; as many
again past them get one line each, their count and first warning -- an
undefined function is reported when the compilation unit ends, so its kind comes
last, and it is often a typo -- and any further kinds are counted.  Every record
stays in warning_records."
  (let ((kinds '()))
    (dolist (record records)
      (let ((entry (assoc (gethash "kind" record) kinds :test #'equal)))
        (if entry
            (setf (cdr entry) (append (cdr entry) (list record)))
            (setf kinds (append kinds (list (list (gethash "kind" record) record)))))))
    (setf kinds (stable-sort kinds
                             (lambda (a b)
                               (and (some #'%in-project-p (cdr a))
                                    (notany #'%in-project-p (cdr b))))))
    (loop for (nil . members) in kinds
          for shown from 1 to *load-style-kinds-shown*
          do (let* ((ordered (%project-first members))
                    (headlines (mapcar #'%record-headline ordered))
                    (listed (min *load-warning-places-shown* (length ordered)))
                    (hidden (- (length ordered) listed)))
               ;; "2x", not the multiplication sign: that is the mark a test
               ;; runner's log gives a failure, and this text ends up in one.
               (if (every (lambda (headline) (string= headline (first headlines)))
                          headlines)
                   (let ((places (remove nil (mapcar #'%load-warning-place ordered))))
                     (format stream "~%  ~@[~Dx ~]~A"
                             (and (rest members) (length members))
                             (first headlines))
                     (when places
                       (let ((at (subseq places 0 (min listed (length places)))))
                         (format stream "~%    at ~{~A~^; ~}~@[ (+~D more)~]"
                                 at
                                 (let ((more (- (length places) (length at))))
                                   (and (plusp more) more))))))
                   (progn
                     (format stream "~%  ~Dx of one kind:" (length members))
                     (loop for record in ordered
                           for headline in headlines
                           repeat listed
                           do (format stream "~%    ~@[~A: ~]~A"
                                      (%load-warning-place record) headline))
                     (when (plusp hidden)
                       (format stream "~%    (+~D more)" hidden))))))
    (let ((rest (nthcdr *load-style-kinds-shown* kinds)))
      (when rest
        (format stream "~%  ... and ~D more kind~:P (all are in warning_records):"
                (length rest))
        (loop for (nil . members) in rest
              for named from 1 to *load-style-kinds-shown*
              do (let* ((first (first (%project-first members)))
                        (headline (%record-headline first))
                        (place (%load-warning-place first)))
                   (cond ((null (rest members))
                          (format stream "~%    ~A~@[ at ~A~]" headline place))
                         ((every (lambda (record)
                                   (string= headline (%record-headline record)))
                                 members)
                          (format stream "~%    ~Dx ~A~@[, first at ~A~]"
                                  (length members) headline place))
                         (t
                          (format stream "~%    ~Dx of one kind, such as ~A~@[ at ~A~]"
                                  (length members) headline place)))))
        (let ((unnamed (- (length rest) *load-style-kinds-shown*)))
          (when (plusp unnamed)
            (format stream "~%    ... and ~D more kind~:P, not named" unnamed)))))))

(defun %failure-kind-keyword (text)
  "Return the LOAD-FAILURE-HINT kind TEXT, a load-system failure_kind, names, or
NIL when it names none."
  (cond ((equal text "missing-dependency") :missing-dependency)
        ((equal text "missing-system") :missing-system)
        ((equal text "defconstant") :defconstant)))

(defun %write-system-source (stream report)
  "Show the requested target's .asd, drawing attention to an external copy."
  (let ((path (gethash "resolved_asd" report))
        (location (gethash "asd_location" report)))
    (cond (path
           (format stream "~&ASDF definition: ~A~:[~; (outside the project root)~]"
                   path (equal location "external")))
          ((equal location "unknown")
           (format stream "~&ASDF definition: unavailable")))))

(defun build-load-system-response (system ht)
  "Build the standard load-system response with summary text.
HT is the hash-table returned by load-system core.  Adds a content
key with a human-readable summary and returns the same HT.

The warnings HT carries are written into the summary, since MCP clients render
content[].text alone: every full warning whole and with its place, the style
warnings summed up by kind (%WRITE-LOAD-WARNINGS, %WRITE-STYLE-WARNINGS); a full
warning from outside the project is summed up by kind too, after the project's.  An
HT with warning_details but no warning_records -- one built by hand, or by a
worker older than the records -- gets that text instead, cut at ~2KB.  When
the load failed, the full warnings recorded before the failure are written the
same way.  For a compile ASDF refused, those signalled while a file compiled
(\"fails_compile\") are given as the cause and the rest apart from them, as
what came before; a compile refused with none of the first kind failed for
something else, and no warning is blamed for it."
  (let* ((status (gethash "status" ht))
         (full (%load-warning-records ht "warning"))
         (style (%load-warning-records ht "style-warning"))
         (summary
           (with-output-to-string (s)
             (cond
               ((string= status "loaded")
                (format s "System ~A loaded successfully in ~Dms"
                        system (gethash "duration_ms" ht))
                (let ((wc (gethash "warnings" ht 0)))
                  (cond
                    ((or full style)
                     (format s " (~A)"
                             (%load-warning-count-text (length full) (length style))))
                    ((plusp wc)
                     (format s " (~D warning~:P)" wc))))
                (%write-system-source s ht)
                (multiple-value-bind (deleted presentp)
                    (gethash "fasls_deleted" ht)
                  (when presentp
                    (let ((from (gethash "fasls_cleared_from" ht)))
                      (if (plusp deleted)
                          ;; What was deleted, not what was recompiled: a
                          ;; sibling subsystem this load never reaches loses
                          ;; its FASLs too and is compiled only when loaded.
                          (format s "~%clear_fasls: deleted ~D cached FASL~:P~@[ of ~A~]; ~
every file this load reached without a FASL was compiled from source"
                                  deleted (and from (string/= from system) from))
                          (format s "~%⚠ clear_fasls deleted no FASLs (~A), so it forced ~
no recompilation: a file with a FASL elsewhere was reused unless ASDF judged it stale"
                                  (if from
                                      (format nil "none were cached for ~A" from)
                                      (format nil "no source directory found for ~A ~
or its primary system" system)))))))
                (let ((discovered (gethash "auto_discovered_asd" ht)))
                  (when discovered
                    (format s
                            "~%Auto-registered ~A (was not on ASDF search path)"
                            discovered)))
                (let ((wd (gethash "warning_details" ht)))
                  (cond
                    ((or full style)
                     (when full
                       (format s "~%⚠ Warnings (~D):" (length full))
                       (%write-load-warnings s full))
                     (when style
                       (format s "~%⚠ Style warnings (~D)~:[~;, by kind~]:"
                               (length style) (rest style))
                       (%write-style-warnings s style)))
                    ((and (plusp (gethash "warnings" ht 0))
                          (stringp wd)
                          (plusp (length wd)))
                     (let* ((limit 2048)
                            (truncated-p (> (length wd) limit))
                            (body (if truncated-p
                                      (concatenate 'string
                                                   (subseq wd 0 limit)
                                                   (format nil
                                                           "~%... [~D more characters truncated]"
                                                           (- (length wd) limit)))
                                      wd)))
                       (format s "~%⚠ ~A" (string-right-trim '(#\Newline) body)))))
                  (when (%project-variance-p full wd)
                    (format s "~%~%~A" (load-failure-hint :variance "load-system"))))
                (let ((same-second (gethash "same_second_fasls_deleted" ht)))
                  (when same-second
                    ;; Deleted, not recompiled: the project's tree is checked
                    ;; whole, and a sibling subsystem this load never reaches
                    ;; is compiled only when something loads it.
                    (format s "~%Deleted ~D FASL~:P whose source was written in the ~
same second, which ASDF would have kept; every file this load reached without a FASL ~
was compiled from source"
                            same-second))))
               ((string= status "timeout")
                (format s "~A" (gethash "message" ht)))
               ((string= status "error")
                (format s "Error loading ~A: ~A"
                        system (gethash "message" ht))
                (let* ((compile-failed (gethash "compile_failed" ht))
                       ;; What a compile is refused for is a full warning
                       ;; signalled while a file compiled.  One signalled as an
                       ;; earlier file loaded came before the error and is not
                       ;; its cause: removing it changes nothing.
                       (refusing (and compile-failed
                                      (remove-if-not #'%fails-compile-p full)))
                       (others (if refusing
                                   (remove-if #'%fails-compile-p full)
                                   full)))
                  (when refusing
                    (format s "~%~%Warnings (~D) -- ASDF refuses a file that compiles ~
with a WARNING:"
                            (length refusing))
                    (%write-full-warnings s refusing))
                  (when others
                    (format s "~%~%~:[Warnings~;Other warnings~] before the error (~D):"
                            refusing (length others))
                    (%write-load-warnings s others))
                  ;; Summed up as on success: one can be the cause -- a macro
                  ;; used before its DEFMACRO is an undefined function, then
                  ;; an illegal function call.
                  (when style
                    (format s "~%~%Style warnings before the error (~D)~:[~;, by kind~]:"
                            (length style) (rest style))
                    (%write-style-warnings s style))
                  (let ((co (gethash "compiler_output" ht)))
                    (when (and (stringp co) (plusp (length co)))
                      (let ((limit 2048)
                            (size (length co)))
                        (format s "~%~%Compiler output:~%")
                        (when (> size limit)
                          ;; The compiler echoes the form before reporting the error.
                          (let ((half (floor limit 2)))
                            (write-string co s :end half)
                            (format s "~%... [~D character~:P omitted from the middle] ...~%"
                                    (- size limit))
                            (setf co (subseq co (- size half)))))
                        (write-string (string-right-trim '(#\Newline) co) s))))
                  ;; Withheld when this load never started -- a concurrent
                  ;; load still holding the ASDF lock, say.  There the advice
                  ;; is actively harmful: following it aborts work that was
                  ;; about to finish.
                  (unless (gethash "load_not_started" ht)
                    (cond
                      ;; Nothing in the file is wrong: the worker still
                      ;; exports what the file no longer declares.
                      ((and refusing
                            (every (lambda (record)
                                     (equal "SB-INT:PACKAGE-AT-VARIANCE"
                                            (gethash "class" record)))
                                   refusing))
                       (format s "~%~%~A" (load-failure-hint :variance "load-system")))
                      ;; The warning is the cause, and a fresh worker would
                      ;; meet it again -- unless it is about what this
                      ;; worker holds, which only a fresh worker cures.
                      ;; Named as the one the file was refused for, not as
                      ;; "the warning above": the warnings from before the
                      ;; error are above too.
                      (refusing
                       (format s "~%~%Hint: fix the warning~P ASDF refused the file for ~
and load again. A warning about a definition this worker already holds -- a ~
structure's layout, say -- needs a fresh worker instead: pool-kill-worker, then ~
load-system."
                               (length refusing)))
                      ;; Causes a fresh worker meets again: name what to fix.
                      ((%failure-kind-keyword (gethash "failure_kind" ht))
                       (format s "~%~%~A"
                               (load-failure-hint
                                (%failure-kind-keyword (gethash "failure_kind" ht))
                                "load-system" (gethash "failure_detail" ht))))
                      (compile-failed
                       (format s "~%~%~A" (load-failure-hint :did-not-compile "load-system")))
                      (t
                       (format s "~%~%~A" (load-failure-hint nil "load-system")))))))))))
    ;; Internal classifications for the hints above, not fields.
    (remhash "load_not_started" ht)
    (remhash "compile_failed" ht)
    (remhash "failure_kind" ht)
    (remhash "failure_detail" ht)
    (when (equal status "timeout")
      (setf (gethash "isError" ht) t))
    ;; The core returns Lisp flags on success. Do not invent flags on a failure.
    (dolist (key '("forced" "clear_fasls"))
      (multiple-value-bind (value present) (gethash key ht)
        (when (and present (null value))
          (setf (gethash key ht) (json-bool nil)))))
    (setf (gethash "content" ht) (text-content summary))
    ht))

(defun %output-tail (text &key (max-lines 30) (max-chars 3000))
  "Return the last MAX-LINES lines of TEXT, at most MAX-CHARS characters, with
trailing blank lines dropped; NIL when TEXT is empty or not a string."
  (when (and (stringp text) (plusp (length text)))
    (let* ((trimmed (string-right-trim '(#\Newline #\Return #\Space) text))
           (start (length trimmed)))
      (loop repeat max-lines
            for newline = (position #\Newline trimmed :end start :from-end t)
            while newline
            do (setf start newline)
            finally (unless newline (setf start -1)))
      (let ((tail (subseq trimmed (min (length trimmed) (1+ start)))))
        (when (> (length tail) max-chars)
          (setf tail (subseq tail (- (length tail) max-chars))))
        (and (plusp (length tail)) tail)))))

(defun %run-tests-verdict (framework-name passed failed pending failed-tests unreached outside
                           mismatches)
  "Return two values for a run-tests report: its verdict, a lower-case string a
client can branch on, and the headline the summary text opens with.  They are
decided together so that the two never disagree: a client shown only the
structured report (Claude Code shows structuredContent in place of the text)
reads the same judgement as one shown the text.  FAILED-TESTS is the failure
list, UNREACHED the omitted tests, OUTSIDE the FiveAM suites outside the root
and MISMATCHES the Prove files whose top-level counts violated their plans."
  (cond ((string= framework-name "load-error") (values "load-failed" "✗ LOAD FAILED"))
        ((string= framework-name "unresolved") (values "unresolved" "✗ UNRESOLVED"))
        ((string= framework-name "timeout") (values "timeout" "✗ TIMEOUT"))
        ;; Nothing ran.  Zero failures is not a pass here -- that is what let a
        ;; mis-detected framework report green while executing no test at all.
        ;; Not an error either: a system may genuinely have none.
        ;;
        ;; The ASDF fallback is excluded: it shells out to ASDF:TEST-SYSTEM,
        ;; which reports no counts at all, so its successful run is zero/zero
        ;; too and saying nothing ran would be false.  A non-empty failed_tests
        ;; is excluded for the same reason -- whatever produced those entries
        ;; did run.
        ((and (zerop failed) (zerop passed) (zerop pending)
              (not (string= framework-name "asdf"))
              (zerop (length failed-tests)))
         (values "no-tests-ran" "⚠ NO TESTS RAN"))
        ;; The ASDF fallback's successful run: it counts nothing, and a runner
        ;; that reports failure by return value returns normally from a red
        ;; suite too, so this is not a pass (#131).
        ((and (string= framework-name "asdf") (zerop failed) (zerop passed))
         (values "result-unknown"
                 "⚠ RAN, RESULT UNKNOWN (the ASDF fallback counts nothing; read its stdout below)"))
        ;; Every test only skipped: nothing was checked, and a pass would say
        ;; something had been.
        ((and (zerop failed) (zerop passed) (plusp pending))
         (values "all-skipped" "⚠ ALL SKIPPED (no test checked anything)"))
        ((and (zerop failed) unreached)
         (values "pass-incomplete"
                 (format nil "⚠ PASS, BUT ~D ~:[TESTS~;TEST~] DID NOT RUN"
                         (length unreached) (= 1 (length unreached)))))
        ((and (zerop failed) outside)
         (values "pass-incomplete"
                 (format nil "⚠ PASS, BUT ~D ~:[SUITES ARE~;SUITE IS~] OUTSIDE THE ROOT SUITE"
                         (length outside) (= 1 (length outside)))))
        ((and (zerop failed) (plusp (length mismatches)))
         (values "pass-incomplete" "⚠ PASS, BUT PROVE PLAN MISMATCH"))
        ((zerop failed) (values "pass" "✓ PASS"))
        (t (values "fail" "✗ FAIL"))))

(defparameter *failures-detailed* 10
  "Failures written out with their details in run-tests' text.  The tests the
rest come from are listed with object-ids (*FAILURES-INDEXED*).")

(defparameter *failures-indexed* 30
  "Tests in run-tests' failure index, in the order they first failed.  Each is
listed in failures_index, and in the text when it has failures past
*FAILURES-DETAILED*, with an object-id that holds all its failures whole.  The
failures of the tests past it are counted, under one object-id of their own.")

(defvar *retain-test-objects* t
  "Bound by BUILD-RUN-TESTS-RESPONSE. A disposable worker cannot offer inspection.")

(defparameter *failure-field-max-chars* 1000
  "Characters of one field of a test's failure -- its name, description, form,
values, reason or frame -- written into run-tests' text (%CLIP-FAILURE-FIELD).
A test that compares a large structure prints all of it, and one such field can
be as long as many failures. The whole failure stays available via inspect-object.")

(defun %clip-failure-field (text &optional (limit *failure-field-max-chars*)
                                           (head (floor limit 2)))
  "Keep LIMIT characters around a marker saying how much was cut.
Keep HEAD characters from the start and the balance from the end. The
object-id on the failure or list holds the original."
  (let ((text (if (stringp text) text (princ-to-string text)))
        (tail (- limit head)))
    (if (<= (length text) limit)
        text
        (let ((cut (format nil "~A … [~D of ~D chars cut~:[~;; whole under its object-id~]] … ~A"
                           (subseq text 0 head) (- (length text) limit)
                           (length text) *retain-test-objects*
                           (subseq text (- (length text) tail)))))
          ;; Just past the limit, the marker would be longer than what it cuts.
          (if (< (length cut) (length text)) cut text)))))

(defun %failure-file (failure)
  "Return the file FAILURE's source names, or NIL when it names none."
  (let ((source (gethash "source" failure)))
    (and (hash-table-p source) (gethash "file" source))))

(defun %index-source (source)
  "Return SOURCE, a failure's source, as a failures_index entry carries it: its
file as a filesystem path, relative to the project root when the file lies under
it and absolute otherwise, as clgrep-search writes a match's file
(NORMALIZE-PATH-FOR-DISPLAY).  A file that does not read as a namestring is kept
as recorded, and a relative one is unescaped but not re-rooted.  SOURCE itself
is left alone, for failed_tests and the failures under an object-id.

The index is what an agent reads on every failing run, and an absolute path
repeated the checkout's whole prefix, the user's home directory with it, in
each entry: a quarter of the index on a deep checkout."
  (let* ((file (and (hash-table-p source) (gethash "file" source)))
         ;; Rove records SBCL namestrings with pathname-reader escapes,
         ;; so parse them with PARSE-NAMESTRING before displaying them.
         (shown (and (stringp file)
                     (ignore-errors
                      (normalize-path-for-display (parse-namestring file))))))
    (if (and shown (string/= shown file))
        (let ((copy (copy-hash-table source)))
          (setf (gethash "file" copy) shown)
          copy)
        source)))

(defun %group-failures (failures detailed)
  "Group by package and name in first-failure order.
Each group holds (DISPLAY-NAME FAILURES UNDETAILED FILES). UNDETAILED
counts failures past the first DETAILED. When there is no package, keep
consecutive failures together across helper files. A later recurrence of
that bare name must share a file or have an unknown source."
  (let ((by-test (make-hash-table :test 'equal))
        (groups '())
        (previous-key nil)
        (current nil))
    (loop for fail across failures
          for position from 0
          for name = (gethash "test_name" fail)
          for package = (gethash "package" fail)
          for key = (if package (cons package name) name)
          for file = (unless package (%failure-file fail))
          for group = (or (and (equal key previous-key) current)
                          (find-if (lambda (candidate)
                                     (or (null file) (null (fourth candidate))
                                         (member file (fourth candidate) :test #'equal)))
                                   (gethash key by-test)))
          do (unless group
               (setf group (list (or (gethash "test_id" fail) name)
                                 (make-array 1 :adjustable t :fill-pointer 0)
                                 0 nil))
               (push group groups)
               (push group (gethash key by-test)))
             (vector-push-extend fail (second group))
             (when (>= position detailed)
               (incf (third group)))
             (when file
               (pushnew file (fourth group) :test #'equal))
             (setf previous-key key current group))
    (nreverse groups)))

(defun %write-failures (stream failures &key framework)
  "Write FAILURES, a vector of failure details, to STREAM under a Failures:
heading, and return the failure index as two values: a list of entries for
failures_index and an entry for failures_index_rest, or NIL.

The first *FAILURES-DETAILED* failures are written with their details, each
field cut by %CLIP-FAILURE-FIELD; one with a field cut carries the object-id of
its failure, which holds it whole.  The failures are then grouped by test
(%GROUP-FAILURES; a test fails once per failed assertion), and the first
*FAILURES-INDEXED* tests are indexed.  Each gets an object-id holding all its
failures: the failure itself for a test with one, else a vector of them.  Those
with failures past the detailed ones are listed under them.  The failures of the
remaining tests are counted, under one object-id: a table from test name to its
failures.  The ids are this image's object registry's (inspect-object), so they
go stale with the worker, and a run registers at most *FAILURES-INDEXED* + 1 +
*FAILURES-DETAILED* objects.

Unbounded, a run whose shared fixture broke wrote every failure in full, and
twice in structuredContent, whose summary is this text beside failed_tests.

Synthetic load, resolution and timeout failures have no index. Allow more
room for their reasons and hints."
  (format stream "~%Failures:~%")
  (let* ((load-error-p (equal framework "load-error"))
         (index-p (not (or load-error-p (equal framework "unresolved")
                           (equal framework "timeout"))))
         (total (length failures))
         (detailed (min total *failures-detailed*))
         (tests (and index-p (%group-failures failures detailed)))
         (indexed (subseq tests 0 (min (length tests) *failures-indexed*)))
         (rest (nthcdr (length indexed) tests))
         (ids (make-hash-table :test 'eq))
         (index (loop for group in indexed
                      collect (let* ((failures (second group))
                                     ;; A test's one failure itself, so one
                                     ;; inspect-object shows it.
                                     (object (if (= 1 (length failures))
                                                 (aref failures 0)
                                                 (coerce failures 'simple-vector)))
                                     (id (and *retain-test-objects* (register-object object)))
                                     (first (aref failures 0))
                                     (entry (make-ht "failures" (length failures))))
                                (when id (setf (gethash "object_id" entry) id))
                                ;; Keyed by group, and by the failure for a test
                                ;; with one, so a cut detailed failure reuses it.
                                (setf (gethash group ids) id
                                      (gethash object ids) id)
                                (dolist (field '("test_name" "test_id" "package"))
                                  (let ((value (gethash field first)))
                                    (when value
                                      (setf (gethash field entry) (%clip-failure-field value)))))
                                (multiple-value-bind (source presentp)
                                    (gethash "source" first)
                                  (when presentp
                                    (setf (gethash "source" entry) (%index-source source))))
                                entry)))
         (rest-entry
           (and rest
                (let ((table (make-hash-table :test 'equal))
                      (count 0))
                  (dolist (group rest)
                    ;; The qualified key stays unambiguous even when a
                    ;; namesake is in the index. Bare names retain the file rule.
                    (let ((name (princ-to-string (first group))))
                      (setf (gethash (if (nth-value 1 (gethash name table))
                                         (format nil "~A (~{~A~^, ~})" name (fourth group))
                                         name)
                                     table)
                            (coerce (second group) 'simple-vector))
                      (incf count (length (second group)))))
                  (let ((entry (make-ht "failures" count "tests" (length rest))))
                    (when *retain-test-objects*
                      (setf (gethash "object_id" entry) (register-object table)))
                    entry)))))
    (flet ((field (text)
             (cond (index-p (%clip-failure-field text))
                   ;; Leave room for the 4000-character compiler tail plus
                   ;; the file location and recovery hint around it.
                   (load-error-p (%clip-failure-field text 8000 2000))
                   (t (%clip-failure-field text 4000)))))
      (loop for i from 0 below detailed
            for fail = (aref failures i)
            do (let* ((raw (list (or (gethash "test_id" fail) (gethash "test_name" fail))
                                 (gethash "description" fail)
                                 (gethash "form" fail)
                                 (let ((vals (gethash "values" fail)))
                                   (and vals (plusp (length vals))
                                        (format nil "~{~A~^, ~}" (coerce vals 'list))))
                                 (gethash "reason" fail)
                                 (gethash "error_frame" fail)))
                      (shown (mapcar (lambda (text) (and text (field text))) raw))
                      (cut (notevery (lambda (a b)
                                       (or (null a)
                                           (equal (if (stringp a) a (princ-to-string a)) b)))
                                     raw shown)))
                 (destructuring-bind (name description form got reason frame) shown
                   (format stream "  ~D. ~A~@[ [object-id: ~A]~]~%" (1+ i) name
                           (and cut *retain-test-objects*
                                (or (gethash fail ids) (register-object fail))))
                   (when description (format stream "     ~A~%" description))
                   (when form (format stream "     Form: ~A~%" form))
                   (when got (format stream "     Got: ~A~%" got))
                   (when reason
                     (format stream "     ~:[Reason~;Error~]: ~A~%"
                             (gethash "signalled" fail) reason))
                   (when frame (format stream "     In: ~A~%" frame)))))
      (when (> total detailed)
        (format stream "  ~D more failure~:P without details, from:~%" (- total detailed))
        (dolist (group indexed)
          (when (plusp (third group))
            (format stream "    ~A~@[ (~D failures in all)~]~@[ [object-id: ~A]~]~%"
                    (field (first group))
                    (let ((count (length (second group)))) (and (> count 1) count))
                    (gethash group ids))))
        (when rest-entry
          (format stream "    ... and ~D more failure~:P from ~D more test~:P~
                          ~@[ [object-id: ~A]~]~%"
                  (gethash "failures" rest-entry) (gethash "tests" rest-entry)
                  (gethash "object_id" rest-entry)))
        (when *retain-test-objects*
          (format stream "  inspect-object an object-id to read those failures whole: ~
                          a vector lists each failure's own id, a table each test's.~%"))))
    (values index rest-entry)))

(defparameter *test-detail-budget* 65536
  "Budget per legacy array, failed_tests or passed_tests, before JSON escaping.
The summary and index have their own limits.")

(defun %test-budget-left (value left)
  "Charge the strings and structure of a test result against LEFT.
The runner produces JSON objects, vectors, strings, counts and flags.
Allow 16 characters per node for punctuation and scalars. Stop as soon
as the budget runs out, without copying or encoding the remaining data."
  (decf left 16)
  (unless (minusp left)
    (typecase value
      (string (decf left (length value)))
      (vector
       (loop for item across value until (minusp left)
             do (setf left (%test-budget-left item left))))
      (hash-table
       (loop for key being the hash-keys of value using (hash-value item)
             until (minusp left)
             do (setf left (%test-budget-left item (%test-budget-left key left)))))))
  left)

(defun %copy-observation-counts (from to)
  "Copy known counts, including zeros, even when a large report needs a handle."
  (dolist (key '("test_bodies_entered" "assertions_observed" "skips_observed"
                 "partial_skips" "empty_test_count" "plan_mismatch_count"))
    (multiple-value-bind (value present-p) (gethash key from)
      (when present-p (setf (gethash key to) value)))))

(defun %fit-test-report (report summary)
  "Leave room for six-character JSON escapes and the worker envelope.
If an unusually large capture or source still overflows the budget, keep
the verdict, counts and index, with one handle to the report as built."
  (if (minusp (%test-budget-left report (floor +max-json-line-bytes+ 8)))
      (let* ((id (and *retain-test-objects* (register-object report)))
             (text (format nil "~A~%Large report shortened~@[ [object-id: ~A]~]~%"
                           (%clip-failure-field summary 4000) id))
             (small (make-ht "content" (text-content text))))
        (when id (setf (gethash "report_object_id" small) id))
        (%copy-observation-counts report small)
        (dolist (field '("verdict" "passed" "failed" "pending" "duration_ms" "framework"
                         "success" "counts_available" "failures_index_rest"))
          (multiple-value-bind (value presentp) (gethash field report)
            (when presentp (setf (gethash field small) value))))
        (when (gethash "failures_index" report)
          (setf (gethash "failures_index" small)
                (map 'vector (lambda (entry)
                               (let ((copy (copy-hash-table entry)))
                                 (remhash "source" copy)
                                 copy))
                     (gethash "failures_index" report))))
        small)
      report))

(defun %compact-failure (failure)
  "Shorten a failure for the wire, leaving its registered original untouched."
  (let ((copy (copy-hash-table failure))
        (values (gethash "values" failure)))
    (dolist (field '("description" "form" "reason" "error_frame"))
      (let ((text (gethash field failure)))
        (when (stringp text)
          (setf (gethash field copy) (%clip-failure-field text)))))
    ;; Even a vector of short values can exceed the entire array budget.
    (when (and values (minusp (%test-budget-left values *failure-field-max-chars*)))
      (let ((count (min 5 (length values))))
        (setf (gethash "values" copy)
              (map 'vector #'%clip-failure-field (subseq values 0 count)))
        (when (< count (length values))
          (setf (gethash "values_omitted" copy) (- (length values) count)))))
    ;; Preserve names and source locations unless the identity alone
    ;; would still make the entry too large for the entire array.
    (when (minusp (%test-budget-left copy *test-detail-budget*))
      (let ((source (gethash "source" failure)))
        (dolist (field '("test_name" "test_id" "package"))
          (when (gethash field failure)
            (setf (gethash field copy) (%clip-failure-field (gethash field failure)))))
        (cond ((stringp source)
               (setf (gethash "source" copy) (%clip-failure-field source)))
              ((%failure-file failure)
               (let ((place (copy-hash-table source)))
                 (setf (gethash "file" place) (%clip-failure-field (%failure-file failure))
                       (gethash "source" copy) place))))))
    copy))

(defun %compact-failure-prefix (entries)
  "Retry from the first failure so a large early entry cannot crowd out
later ones. Charge the compact entries against the same array budget."
  (coerce (loop with left = *test-detail-budget*
                for entry across entries
                for shown = (%compact-failure entry)
                do (setf left (%test-budget-left shown left))
                until (minusp left)
                collect shown)
          'vector))

(defun %test-detail-prefix (entries &key failures-p)
  "Keep a complete array as is. Only shorten failure fields on overflow."
  (loop with left = *test-detail-budget*
        for entry across entries for i from 0
        do (setf left (%test-budget-left entry left))
        when (minusp left)
          return (if failures-p (%compact-failure-prefix entries) (subseq entries 0 i))
        finally (return entries)))

(defun %add-test-details (report field entries)
  (let* ((kept (%test-detail-prefix entries :failures-p (equal field "failed_tests")))
         (omitted (- (length entries) (length kept))))
    (setf (gethash field report) kept)
    (when (plusp omitted)
      (setf (gethash (concatenate 'string field "_omitted") report) omitted)
      ;; Failures are already reachable from the index or the synthetic
      ;; failure's id. Passing test names have no index.
      (when (and *retain-test-objects* (equal field "passed_tests"))
        (setf (gethash "passed_tests_object_id" report) (register-object entries))))))

(defun %test-list-preview (report field entries)
  "Put a small preview in REPORT and return it for the text renderer.
Keep the original list for inspection if even one field was shortened."
  (let* ((items (coerce entries 'vector))
         (count (min 20 (length items)))
         (cut (< count (length items))))
    (labels ((clip (text limit)
               (let ((shown (%clip-failure-field text limit)))
                 (unless (equal text shown) (setf cut t))
                 shown))
             (preview (entry)
               (if (stringp entry)
                   (clip entry 500)
                   (let ((copy (copy-hash-table entry)))
                     (maphash
                      (lambda (key value)
                        (cond ((stringp value)
                               (setf (gethash key copy)
                                     (clip value (if (equal key "message") 1000 500))))
                              ((equal key "reasons")
                               (when (> (length value) 5)
                                 (setf cut t
                                       (gethash "reasons_omitted" copy) (- (length value) 5)))
                               (setf (gethash key copy)
                                     (map 'vector (lambda (reason) (clip reason 500))
                                          (subseq value 0 (min 5 (length value))))))))
                      entry)
                     copy))))
      (let ((shown (map 'vector #'preview (subseq items 0 count))))
        (when (plusp count)
          (setf (gethash field report) shown))
        (when cut
          (setf (gethash (concatenate 'string field "_omitted") report)
                (- (length items) count))
          (when *retain-test-objects*
            (setf (gethash (concatenate 'string field "_object_id") report)
                  (register-object items))))
        shown))))

(defun %write-test-list-note (stream report field)
  (let ((id (gethash (concatenate 'string field "_object_id") report))
        (more (gethash (concatenate 'string field "_omitted") report)))
    (when more
      (format stream "~&  ~A: ~A.~@[ Full list [object-id: ~A]~]~%"
              field (if (plusp more)
                        (format nil "~D more entr~:@P" more)
                        "some fields shortened")
              id))))

(defun %write-test-observations (stream report result)
  "Show execution and assertion evidence separately from the outcome counts."
  (%copy-observation-counts result report)
  (let ((bodies (gethash "test_bodies_entered" result))
        (checks (gethash "assertions_observed" result))
        (empty (gethash "empty_tests" result))
        (mismatches (gethash "plan_mismatches" result)))
    (when bodies (format stream "Test bodies entered: ~D~%" bodies))
    (when checks
      (format stream "Assertions observed: ~D~@[, Skips: ~D~]~@[, Partial skips: ~D~]~%"
              checks (gethash "skips_observed" result) (gethash "partial_skips" result)))
    (when (plusp (length empty))
      (format stream "Completed without assertions or skips (~D): ~{~A~^, ~}~%"
              (length empty) (coerce (%test-list-preview report "empty_tests" empty) 'list)))
    (when (plusp (length mismatches))
      (format stream "Prove plan mismatches (~D):~%" (length mismatches))
      (loop for item across (%test-list-preview report "plan_mismatches" mismatches)
            do (format stream "  ~A: planned ~D, observed ~D top-level checks~%"
                       (gethash "file" item) (gethash "planned" item)
                       (gethash "observed" item))))))

(defun %discovery-response (result)
  "Show a prefix of whole selectors. Never turn a shortened name into a test target."
  (let* ((report (copy-hash-table result))
         (names (gethash "tests" result))
         (count (length names))
         (end (loop for name across names
                    for i from 0
                    sum (length name) into size
                    when (or (>= i 200) (> size 32768)) return i
                    finally (return count))))
    (when (< end count)
      (setf (gethash "tests" report) (subseq names 0 end)
            (gethash "tests_omitted" report) (- count end))
      (when *retain-test-objects*
        (setf (gethash "tests_object_id" report) (register-object names))))
    (let ((summary
            (with-output-to-string (out)
              (format out "Discovered ~D selectable test~:P for ~A (~A). No tests run."
                      count (gethash "system" report) (gethash "framework" report))
              (%write-system-source out report)
              (loop for name across (gethash "tests" report) do (format out "~%~A" name))
              (%write-test-list-note out report "tests"))))
      (setf (gethash "content" report) (text-content summary)
            (gethash "verdict" report) "discovered")
      report)))

(defun build-run-tests-response (test-result &key ((:retain-objects *retain-test-objects*) t))
  "Build the standard run-tests response with summary text.
TEST-RESULT is the hash-table returned by run-tests core.
Returns a new hash-table with content, verdict (%RUN-TESTS-VERDICT, decided with
the summary's headline), counts, and failure details, with failures_index and
failures_index_rest for a run with real failures: writing the failures
(%WRITE-FAILURES) registers them in this image's object registry unless
RETAIN-OBJECTS is NIL for a disposable worker.
Includes rich failure details (description, form, values), bounded by
%WRITE-FAILURES, and debug output in the summary text so MCP clients rendering
only content[].text see them. Bound detail arrays before crossing the worker wire.
Raw stdout/stderr are kept in structured fields only (not in content text)."
  (when (gethash "discovered" test-result)
    (return-from build-run-tests-response (%discovery-response test-result)))
  (let* ((passed (gethash "passed" test-result 0))
         (failed (gethash "failed" test-result 0))
         (pending (gethash "pending" test-result 0))
         (framework-name (or (gethash "framework" test-result) "unknown"))
         (duration (gethash "duration_ms" test-result 0))
         (failed-tests (gethash "failed_tests" test-result))
         (failed-tests-vector
          (if (vectorp failed-tests)
              failed-tests
              (coerce (or failed-tests 'nil) 'vector)))
         (response (make-ht "passed" passed "failed" failed "pending" pending
                            "framework" framework-name "duration_ms" duration))
         (skips (gethash "skipped_tests" test-result))
         (skipped-tests (%test-list-preview response "skipped_tests" skips))
         (warnings (gethash "warning_records" test-result))
         (shown-warnings (%test-list-preview response "warning_records" warnings))
         (debug-output-str (gethash "debug_output" test-result))
         ;; Rove and FiveAM can omit loaded tests. FiveAM can also run
         ;; suites the root suite's test-op would miss.
         (unreached (gethash "unreached_tests" test-result))
         (outside (gethash "suites_outside_root" test-result))
         (shown-unreached (%test-list-preview response "unreached_tests" unreached))
         (shown-outside (%test-list-preview response "suites_outside_root" outside))
         ;; Set by %WRITE-FAILURES while the summary is written.
         (failures-index nil)
         (failures-index-rest nil)
         (verdict-and-headline
          (multiple-value-list
           (%run-tests-verdict framework-name passed failed pending failed-tests-vector
                               (and (plusp (length unreached)) unreached)
                               (and (plusp (length outside)) outside)
                               (gethash "plan_mismatches" test-result))))
         (summary
          (with-output-to-string (s)
            (format s "~A~%" (second verdict-and-headline))
            (format s "Passed: ~D, Failed: ~D~@[, Pending: ~D~]~%" passed
                    failed (when (plusp pending) pending))
            (%write-test-observations s response test-result)
            (format s "Duration: ~Dms~%" duration)
            (%write-system-source s test-result)
            (fresh-line s)
            ;; Keep the original counts even when only a prefix is shown.
            (when (plusp (length skipped-tests))
              (format s "~%Skipped (~D test~:P):~%" (length skips))
              (loop for entry across skipped-tests
                    do (format s "  ~A~@[ (~A)~] — ~{~A~^; ~}~@[ (~D more reason~:P)~]~%"
                               (or (gethash "test_id" entry) (gethash "test_name" entry))
                               (let ((status (gethash "status" entry)))
                                 (if (equal status "passed") "passed the rest" status))
                               (coerce (gethash "reasons" entry) 'list)
                               (gethash "reasons_omitted" entry))))
            (when (and (plusp (length unreached)) (string= framework-name "rove"))
              (format s "~%Did not run (~D): ~{~A~^, ~}~%  Rove loaded these tests but ~
                         did not run them. List each test system directly in the test ~
                         aggregate's :depends-on in the .asd. An :import-from alone ~
                         can leave a sibling suite out.~%"
                      (length unreached) (coerce shown-unreached 'list)))
            (when (and (plusp (length unreached)) (not (string= framework-name "rove")))
              (format s "~%Did not run (~D): ~{~A~^, ~}~%  Defined in this system's ~
                         packages, but the run did not reach them. Two causes: (1) a ~
                         file declaring its suite :in the root suite loaded before the ~
                         root's file, so its suite joined an earlier load of the root, ~
                         which the new one replaced -- add (:import-from <the root ~
                         suite file's package>) to that file's defpackage, or put it ~
                         after the root's file in the .asd; (2) a test in no suite, ~
                         (test (NAME :suite nil) ...), that no test that ran depends ~
                         on -- put it in a suite, or name it in a :depends-on.~%"
                      (length unreached) (coerce shown-unreached 'list)))
            (when (plusp (length outside))
              (format s "~%Suites outside the root suite (~D): ~{~A~^, ~}~%  run-tests ~
                         ran them, but a test-op that runs the root suite -- the ~
                         scaffold's runs (fiveam:run! :<system>) -- skips them. Nest ~
                         each with (def-suite NAME :in <the root suite>). One that ~
                         already says so loaded before the root's file on this worker ~
                         and joined an earlier load of the root: add (:import-from ~
                         <the root suite file's package>) to its file's defpackage.~%"
                      (length outside) (coerce shown-outside 'list)))
            (when (plusp (length failed-tests-vector))
              (multiple-value-setq (failures-index failures-index-rest)
                (%write-failures s failed-tests-vector :framework framework-name)))
            ;; A test system refused for a warning: the warning with its
            ;; place, written as load-system writes it.
            (let ((refusing (remove-if-not #'%fails-compile-p
                                          (coerce shown-warnings 'list))))
              (when refusing
                (format s "~%Warnings (~D) -- ASDF refuses a file that compiles with a ~
                           WARNING:"
                        (count-if #'%fails-compile-p warnings))
                (%write-full-warnings s refusing)
                (terpri s)))
            (%test-list-preview response "available_tests" (gethash "available_tests" test-result))
            (dolist (field '("skipped_tests" "unreached_tests" "suites_outside_root"
                             "empty_tests" "plan_mismatches" "warning_records" "available_tests"))
              (%write-test-list-note s response field))
            ;; The fallback's only verdict is what the runner printed, and
            ;; content[].text is all a client shows: without its tail here,
            ;; "read stdout" pointed at a field nobody sees.
            (when (and (string= framework-name "asdf")
                       (zerop failed) (zerop passed))
              ;; stdout_tail is the end of everything printed; stdout is only
              ;; its bounded head, which a chatty suite fills before its
              ;; summary is written.
              (let ((tail (%output-tail (or (gethash "stdout_tail" test-result)
                                            (gethash "stdout" test-result)))))
                (format s "~%;; stdout (~:[empty~;last lines~])~%~@[~A~%~]"
                        tail tail)))
            (when (and debug-output-str (plusp (length debug-output-str)))
              (format s "~%;; debug output~%~A" debug-output-str)))))
    (setf (gethash "content" response) (text-content summary)
          (gethash "verdict" response) (first verdict-and-headline))
    (%add-test-details response "failed_tests" failed-tests-vector)
    (when (gethash "passed_tests" test-result)
      (%add-test-details response "passed_tests" (coerce (gethash "passed_tests" test-result)
                                                        'vector)))
    (dolist (field '("success" "stdout" "stderr" "debug_output" "counts_available"
                     "resolved_asd" "asd_location"))
      (multiple-value-bind (value presentp) (gethash field test-result)
        (when presentp (setf (gethash field response) value))))
    (when failures-index
      (setf (gethash "failures_index" response) (coerce failures-index 'vector)))
    (when failures-index-rest
      (setf (gethash "failures_index_rest" response) failures-index-rest))
    (%fit-test-report response summary)))

(defun %stale-location-note (line)
  "Return the sentence appended to a location whose file changed after it was
compiled: LINE was computed from the old text, so it is named as unreliable."
  (format nil " -- the file changed since it was loaded, so ~:[the location~;this line~] ~
may be off; run load-system for an accurate one" line))

(defun build-code-find-response (symbol path line &optional (on-disk t on-disk-supplied-p)
                                                     stale)
  "Build the standard code-find response hash-table.
PATH is the source file path, LINE the line number.  When PATH is
NIL the symbol was not found and an isError payload is returned.

ON-DISK says whether the source file exists.  The caller decides it, because
by the time PATH reaches here it has been made relative for display, and
relative to what is not knowable from this side (NORMALIZE-PATH-FOR-DISPLAY
makes a path under *PROJECT-ROOT* relative to it).  Probing the relative string
here resolved it against the process's
CWD -- which in a worker is whatever it inherited -- so every existing file was
annotated \"source not on disk\".

The argument is optional; when it is omitted the builder falls back to probing
PATH itself, so a caller that has not been updated keeps exactly its old
behaviour rather than silently claiming every file is present.  Do not
\"simplify\" this into a plain default of T: that is the direction that turns a
missing file into a reported one.

STALE (CODE-FIND-DEFINITION's fourth value) says the file was written after the
definition was compiled.  LINE then still comes from the old text, so the text
says so and names the reload, and the JSON carries \"stale\": true."
  (if path
      (let ((r (make-ht "path" path "line" line "content"
                        (text-content
                         (let ((on-disk (if on-disk-supplied-p
                                            on-disk
                                            (ignore-errors (probe-file path)))))
                           (concatenate
                            'string
                            (cond
                              ((and line on-disk)
                               (format nil "~A defined in ~A at line ~D" symbol path
                                       line))
                              (line
                               (format nil
                                       "~A defined in ~A at line ~D (source not on disk)"
                                       symbol path line))
                              (on-disk (format nil "~A defined in ~A" symbol path))
                              (t
                               (format nil "~A defined in ~A (source not on disk)" symbol
                                       path)))
                            (if stale (%stale-location-note line) "")))))))
        (when stale
          (setf (gethash "stale" r) t))
        r)
      (make-ht "isError" t "content"
               (text-content
                (format nil "Definition not found for ~A" symbol)))))

(defun %clos-describe-hint (type method-count)
  "Return the line pointing code-describe's reader at clos-describe for a
symbol of TYPE, or NIL.  METHOD-COUNT is a generic function's method count."
  (cond
    ((equal type "generic-function")
     (format nil "~@[~D method~:P; ~]clos-describe lists ~:[its methods~;them~] ~
with their specializers and source lines."
             method-count method-count))
    ((member type '("class" "condition" "structure") :test #'equal)
     "clos-describe shows its slots, superclasses, subclasses and methods.")))

(defun build-code-describe-response (name type arglist doc path line &key method-count stale)
  "Build the standard code-describe response hash-table.
The text ends with %CLOS-DESCRIBE-HINT's line for a generic function (with
METHOD-COUNT, its number of methods) or a class, since code-describe shows
neither methods nor more than a class's direct slot names.  STALE, as in
BUILD-CODE-FIND-RESPONSE, annotates the Defined at line and sets \"stale\"."
  (let ((text (format nil "~A :: ~A~@[ ~A~]~@[~%~A~]~@[~A~]"
                      name type arglist doc
                      ;; Built apart so a missing PATH consumes LINE with it.
                      (and path
                           (format nil "~%Defined at ~A~@[:~D~]~A" path line
                                   (if stale (%stale-location-note line) "")))))
        (hint (%clos-describe-hint type method-count)))
    (let ((r (make-ht "name" name
                      "type" type
                      "arglist" arglist
                      "documentation" doc
                      "path" path
                      "line" line
                      "content" (text-content (format nil "~A~@[~%~A~]" text hint)))))
      (when (and path stale)
        (setf (gethash "stale" r) t))
      r)))

(defun build-code-describe-not-found-response (name)
  "Build code-describe's answer for NAME, a qualified symbol name bound as
nothing it can describe: an isError result, as code-find's not-found one is,
rather than an error signalled through to the transport, which a client reads
as an internal fault."
  (make-ht "isError" t
           "content"
           (text-content
            (format nil "Nothing to describe for ~A: it is not bound as a function, macro, ~
variable, class, condition or structure type. If the system defining it is not loaded yet, ~
run load-system first; a name such as a restart's has no definition to describe."
                    name))))

(defun build-tool-refusal-response (condition)
  "Build an isError result whose text is CONDITION's report: what code-find and
code-describe answer for a name they cannot look up (a package that does not
exist, say), rather than an error signalled through to the transport, which a
client reads as an internal fault."
  (make-ht "isError" t
           "content" (text-content (princ-to-string condition))))

(defparameter *references-sites-shown* 5
  "Call sites listed per form in code-find-references' text; the rest are counted.")

(defparameter *references-context-width* 120
  "Characters of source shown per call site in code-find-references' text.")

(defun %clip-context (text)
  "Return TEXT trimmed and cut to *REFERENCES-CONTEXT-WIDTH* characters."
  (let ((text (string-trim '(#\Space #\Tab) (or text ""))))
    (if (> (length text) *references-context-width*)
        (concatenate 'string (subseq text 0 (1- *references-context-width*)) "…")
        text)))

(defun %shared-notes (refs)
  "Return the notes that more than one of REFS carries, in the order they first
appear.  Such a note is written out once under the list, as Note N, and the
rows carrying it say only `note N': in a FiveAM project the same sentence about
xref otherwise follows every test row."
  (let ((seen '())
        (shared '()))
    (dolist (ref refs)
      (let ((note (gethash "note" ref)))
        (when note
          (if (member note seen :test #'equal)
              (pushnew note shared :test #'equal)
              (push note seen)))))
    (remove-if-not (lambda (note) (member note shared :test #'equal))
                   (reverse seen))))

(defun %format-reference (stream ref &optional shared-notes)
  "Write REF, one code-find-references reference object, to STREAM.
A note among SHARED-NOTES (%SHARED-NOTES) is written as `note N', its position
there counted from one; any other note is written out."
  (let ((form-type (gethash "form_type" ref))
        (note (let* ((note (gethash "note" ref))
                     (shared (and note (position note shared-notes :test #'equal))))
                (if shared (format nil "note ~D" (1+ shared)) note)))
        (form-name (gethash "form_name" ref))
        (caller (gethash "caller" ref))
        (type (gethash "type" ref))
        (sites (coerce (or (gethash "call_sites" ref) #()) 'list)))
    (format stream "~A:~A" (gethash "path" ref) (gethash "line" ref))
    (cond
      ((and form-type form-name)
       (format stream " (~A ~A)" form-type form-name))
      ((and caller (plusp (length caller)) (string/= caller "(lambda)"))
       (format stream " (used in ~A)" caller))
      (form-type
       (format stream " (~A)" form-type)))
    (format stream " [~A]~:[~; TEST~]~@[ — ~A~]~%"
            type (gethash "test" ref) note)
    ;; Sites sharing a line carry their column too: their context is the
    ;; same line of source, so without it the rows read as one site twice.
    ;; All sites are counted, so a shown row may carry a column because its
    ;; twin is among the "+N more" -- a hint that the line holds more.
    (loop for site in sites
          for shown below *references-sites-shown*
          do (let ((kind (gethash "kind" site))
                   (line (gethash "line" site)))
               (format stream "  ~A~@[:~A~]~:[ (~A)~;~*~]: ~A~@[  [shadowed by ~A]~]~%"
                       line
                       (and (< 1 (count line sites
                                        :key (lambda (s) (gethash "line" s))
                                        :test #'eql))
                            (gethash "column" site))
                       (equal kind type)
                       kind
                       (%clip-context (gethash "context" site))
                       (gethash "shadowed_by" site))))
    (when (> (length sites) *references-sites-shown*)
      (format stream "  +~D more~%" (- (length sites) *references-sites-shown*)))))

(defun %scan-summary (report)
  "Return a phrase saying what the source scan behind REPORT covered."
  (let ((skipped (gethash "scan_skipped" report))
        (files (or (gethash "files_scanned" report) 0))
        (matches (or (gethash "name_matches" report) 0)))
    (if skipped
        (format nil "skipped (~A)" skipped)
        (format nil "~D file~:P, ~D match~:[es~;~]" files matches (= matches 1)))))

(defun %unparsed-phrase (report)
  "Return \", N file(s) not scanned (could not be parsed)\" for the files REPORT's
source scan could not read, or \"\" when it read them all.  It belongs in the
headline: a count that left files out is only a lower bound."
  (let ((unparsed (or (gethash "files_unparsed" report) 0)))
    (if (and (integerp unparsed) (plusp unparsed))
        (format nil ", ~D file~:P not scanned (could not be parsed)" unparsed)
        "")))

(defun %format-references-report (report)
  "Return the content text for REPORT, a code-find-references payload."
  (let ((status (gethash "symbol_status" report))
        (refs (coerce (or (gethash "refs" report) #()) 'list))
        (count (or (gethash "count" report) 0))
        (tests (coerce (or (gethash "tests" report) #()) 'list))
        (unresolved (coerce (or (gethash "unresolved" report) #()) 'list))
        (notes (coerce (or (gethash "notes" report) #()) 'list))
        (matches (or (gethash "name_matches" report) 0)))
    (with-output-to-string (s)
      (cond
        ((equal status "package_not_found")
         (format s "Package ~S not found (nothing was interned). ~
                    Load the system that defines it with load-system.~%"
                 (gethash "lookup_package" report)))
        ((equal status "not_found")
         (format s "Symbol ~S not found in ~A (nothing was interned). ~
                    Is the system loaded? Run load-system first.~%"
                 (gethash "lookup_name" report) (gethash "lookup_package" report)))
        ((zerop count)
         (format s "~A (~A) — no references~A.~%  xref: ~D entr~:@P   source scan: ~A~%"
                 (gethash "resolved_symbol" report) (gethash "symbol_kind" report)
                 (%unparsed-phrase report)
                 (or (gethash "xref_count" report) 0) (%scan-summary report)))
        (t
         (format s "~A (~A) — ~D form~:P in ~D file~:P~[~:;, ~:*~D test~:P~]~A~%"
                 (gethash "resolved_symbol" report) (gethash "symbol_kind" report)
                 count (gethash "file_count" report) (length tests)
                 (%unparsed-phrase report))
         (let ((shared-notes (%shared-notes refs)))
           (dolist (ref refs)
             (%format-reference s ref shared-notes))
           (when (> count (length refs))
             (format s "… ~D more form~:P (raise limit to see them)~%"
                     (- count (length refs))))
           (loop for note in shared-notes
                 for number from 1
                 do (format s "Note ~D: ~A~%" number note)))
         (when tests
           (format s "Tests: ~{~A~^, ~}~%"
                   (mapcar (lambda (test)
                             (format nil "~A~:[~; (may reach)~]"
                                     (gethash "name" test) (gethash "may_reach" test)))
                           tests)))))
      (when (and (member status '("not_found" "package_not_found") :test #'equal)
                 (plusp matches))
        (format s "~D textual match~:[es~;~] for that name in project files.~%"
                matches (= matches 1)))
      (when unresolved
        (let ((total (reduce #'+ unresolved :key (lambda (entry) (gethash "count" entry)))))
          (format s "+ ~D possible match~:[es~;~] in files whose package is not loaded:~%"
                  total (= total 1))
          (dolist (entry unresolved)
            (format s "  ~A (~A~@[; tests: ~{~A~^, ~}~]) — load that system to check them~%"
                    (gethash "path" entry)
                    (gethash "package" entry)
                    (coerce (or (gethash "tests" entry) #()) 'list)))))
      (dolist (note notes)
        (format s "Note: ~A~%" note)))))

(defun build-code-find-references-response (report)
  "Return REPORT, a CL-MCP/SRC/CODE-REFS-CORE:BUILD-REFERENCES-REPORT payload,
with its content text set.

The text is the only part an MCP client shows, so it carries everything a
caller needs to judge the impact of a change: one line per top-level form with
its type and name (ready for lisp-read-file or lisp-edit-form), the exact call
sites under it, a note when only one of xref and the source scan found a form,
the tests involved, and why nothing was found when that happens."
  (setf (gethash "content" report)
        (text-content (%format-references-report report)))
  report)

(defun build-inspect-response (inspection-result)
  "Build the standard inspect-object response hash-table.
INSPECTION-RESULT is the hash-table from inspect-object-by-id.
Returns a response with content added, or an isError payload."
  (if (gethash "error" inspection-result)
      (let* ((code (gethash "code" inspection-result))
             (message (gethash "message" inspection-result))
             ;; Some MCP clients expose only the text of an error to the caller.
             (text (if code (format nil "~A: ~A" code message) message))
             (response (make-ht "isError" t "content" (text-content text))))
        (dolist (key '("code" "reason") response)
          (when (gethash key inspection-result)
            (setf (gethash key response) (gethash key inspection-result)))))
      (let ((response (%inspection-for-json inspection-result)))
        (setf (gethash "content" response)
              (text-content (format-inspect-elements inspection-result)))
        response)))

(defun %macroexpand-result->ht (result)
  "Convert one MACROEXPAND-FORMS plist into a JSON-ready hash-table."
  (make-ht "label" (getf result :label)
           "printed" (getf result :printed)
           "expanded" (json-bool (getf result :expanded-p))
           "steps" (getf result :steps)
           "steps_capped" (json-bool (getf result :steps-capped-p))
           "truncated" (json-bool (getf result :truncated-p))
           "error" (getf result :error)))

(defun %expansion-summary (result level)
  "Return the one-line status shown above an expanded RESULT at LEVEL.

Hitting the step limit must be loud: the form below it is still a macro
call, and rendering that as a finished expansion would mislead the caller
into thinking the macro bottomed out.  Level \"all\" reports no step
count because it walks the whole tree rather than stepping the head."
  (cond
    ((getf result :steps-capped-p)
     (format nil "STOPPED at the ~D-step expansion limit: the result below is ~
STILL A MACRO CALL, not a fully expanded form"
             (getf result :steps)))
    ((string-equal level "all")
     "expanded (full code walk)")
    (t
     (format nil "expanded in ~D step~:P" (getf result :steps)))))

(defun %format-macroexpand-text (results level package note sub-form-p)
  "Render RESULTS as the agent-facing content text.
Everything a caller needs must appear here: MCP clients display only
content[].text, so anything left in a sibling JSON field is invisible.

SUB-FORM-P is true when the request addressed nested calls with sub_form.
It is threaded in from the caller rather than inferred from the label.
The two label shapes do differ -- \"name (file line N)\" for a sub-form
match against \"type name (file line N)\" for a whole form -- but telling
them apart on that basis would misfire on any form_name containing a
space, such as \"(setf foo)\" or a defmethod written with specializers.

*SHADOWED-BINDING-MARKER* is explained on both the expanded and the NOT
EXPANDED path, with different wording: on the first the expansion shown
is the global definition and is not what the compiler sees, while on the
second there is nothing to expand at all."
  (with-output-to-string (stream)
    (format stream "lisp-macroexpand (level: ~A, package: ~A)~%"
            (or level "once")
            (or package "COMMON-LISP-USER"))
    (when note
      (format stream "~A~%" note))
    (loop for result in results
          for index from 1
          for label = (getf result :label)
          for shadowed = (and sub-form-p label (search *shadowed-binding-marker* label))
          do (format stream "~%[~D] ~A~%" index (or label "form"))
             (cond
               ((getf result :error)
                (format stream "ERROR: ~A~%" (getf result :error))
                ;; Said only on the failing path.  A template fragment with no
                ;; commas in it reads and expands perfectly well, so attaching
                ;; this to the label instead would be wrong for those.
                (when (and label (search *backquote-template-marker* label))
                  (format stream
                          "This match is a fragment of a backquote template: ~
its commas have no enclosing backquote, so the fragment cannot be read on ~
its own. Expand the enclosing macro instead.~%")))
               ((not (getf result :expanded-p))
                ;; A shadowed match gets its own diagnosis, replacing both
                ;; stock lines rather than joining them.  "Load its system"
                ;; is wrong -- an FLET/LABELS binding is a function and has
                ;; no expansion at any load state -- and the positional-blind
                ;; guess is exactly what the shadow detection already ruled
                ;; out, so printing them here would contradict this line.
                (if shadowed
                    (format stream
                            "NOT EXPANDED: an enclosing macrolet, ~
symbol-macrolet, flet or labels binds this name and no macro by that name is ~
defined in this image, so there is nothing to expand. An flet or labels ~
binding is a function, not a macro; a macrolet binding is a macro, but it is ~
not reachable from the null lexical environment expansion runs in.~%")
                    (progn
                      (format stream
                              "NOT EXPANDED: the head of this form has no macro ~
definition in this image. If you expected a macro, load its system with ~
'load-system' first.~%")
                      (when sub-form-p
                        (format stream
                                "sub_form matching is also positional-blind: this ~
may be a binding position -- the variable of a let binding pair, say -- rather ~
than a call. Binding pairs of macrolet, symbol-macrolet, flet and labels are ~
the detected cases, and are skipped before they get here.~%"))))
                (format stream "~A~%" (getf result :printed)))
               (t
                (format stream "~A~A~%"
                        (%expansion-summary result level)
                        (if (getf result :truncated-p) " (truncated)" ""))
                ;; Said on the SUCCESSFUL path, before the expansion rather
                ;; than after it: the expansion below is real output of a real
                ;; macro, and without this line it reads as the answer.  It is
                ;; the answer for the global definition only.
                (when shadowed
                  (format stream
                          "WARNING: an enclosing macrolet, symbol-macrolet, ~
flet or labels binds this name, so the expansion below came from the GLOBAL ~
definition and is NOT what the compiler sees here. Expansion always uses a ~
null lexical environment; the local definition cannot be reached.~%"))
                (format stream "~A~%" (getf result :printed)))))))

(defun build-macroexpand-response (results &key level package note sub-form-p)
  "Build the standard lisp-macroexpand response hash-table.
RESULTS is the list of plists returned by MACROEXPAND-FORMS.  NOTE is an
optional advisory line (for example, that the sub-form match list was
capped) that must be visible to the caller.  SUB-FORM-P says whether the
request came in through sub_form, which changes how a NOT EXPANDED result
is explained."
  (let ((payload (make-ht "content" (text-content
                                     (%format-macroexpand-text results level
                                                               package note
                                                               sub-form-p))
                          "level" (or level "once")
                          "package" package
                          "note" note
                          "count" (length results)
                          "expansions" (map 'vector #'%macroexpand-result->ht
                                            results))))
    (when (some (lambda (result) (getf result :error)) results)
      (setf (gethash "isError" payload) t))
    payload))

(defun expand-and-build-response (entries &key package level readtable
                                               print-level print-length
                                               max-output-length note
                                               sub-form-p)
  "Expand ENTRIES and build the lisp-macroexpand response payload.

Shared by the worker handler and the parent's inline fallback so the two
paths cannot produce different shapes.  An absent package short-circuits
to the minimal {content, isError} payload rather than a full response,
because there is nothing to report per entry.

SUB-FORM-P is a request-level flag, not a per-entry one: sub_form yields
only sub-form entries and its absence yields exactly one whole-form or
code entry, so the two never mix within a single call."
  (handler-case
      (build-macroexpand-response
       (macroexpand-forms entries
                          :package package
                          :level level
                          :readtable readtable
                          :print-level print-level
                          :print-length print-length
                          :max-output-length max-output-length)
       :level level :package package :note note :sub-form-p sub-form-p)
    (macroexpand-package-error (condition)
      (make-ht "content" (text-content (princ-to-string condition))
               "isError" t))))
