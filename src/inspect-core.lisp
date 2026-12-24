;;;; src/inspect-core.lisp

(uiop:define-package #:cl-mcp/src/inspect-core
  (:use #:cl)
  ;; Keep previously imported inspection symbols live across a reload of the old tool module.
  (:recycle #:cl-mcp/src/inspect-core #:cl-mcp/src/inspect)
  (:import-from #:cl-mcp/src/object-registry
                #:inspectable-p
                #:call-with-inspection-ids)
  (:import-from #:cl-mcp/src/code-refs-core
                #:qualified-symbol-name)
  (:import-from #:cl-mcp/src/utils/printing
                #:safe-prin1)
  (:import-from #:cl-mcp/src/utils/sanitize
                #:copy-stack-string
                #:json-number-p)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht)
  (:export #:inspect-object-by-id
           #:generate-result-preview
           #:format-inspect-elements
           #:inspection-continuation-text))

(in-package #:cl-mcp/src/inspect-core)

(defun %type-name (object)
  "Return the type name of OBJECT as a string."
  (let ((type (type-of object)))
    (if (consp type)
        (symbol-name (car type))
        (symbol-name type))))

(defun %package-name-or-nil (symbol)
  "Return package name of SYMBOL or NIL if uninterned."
  (let ((pkg (symbol-package symbol)))
    (when pkg (package-name pkg))))

(defun %primitive-value-repr (object)
  "Return OBJECT's data value and the Lisp spelling used in inspection text.
The value is OBJECT itself when JSON can carry it, and its printed text when it
cannot (see JSON-NUMBER-P): a complex, an infinity, a NaN, a ratio past double
range, or anything that is not a number, string, character or symbol."
  (let ((printed (safe-prin1 object)))
    (flet ((repr (value type)
             (make-ht "value" value "type" type "printed" printed)))
      (typecase object
        (string (repr (copy-stack-string object) (%type-name object)))
        (number (repr (if (json-number-p object) object printed) (%type-name object)))
        (character (repr (string object) "CHARACTER"))
        (symbol
         (let ((node (repr (symbol-name object) "SYMBOL"))
               (package (%package-name-or-nil object)))
           (when package
             (setf (gethash "package" node) package))
           node))
        (t (repr printed (%type-name object)))))))

(defstruct (inspection (:constructor %make-inspection (max-depth max-elements offset id-for)))
  "State shared by every branch of one result preview or explicit inspection."
  max-depth
  max-elements
  offset
  id-for
  (seen (make-hash-table :test #'eq))
  (active (make-hash-table :test #'eq))
  (id-limit-p nil))

;;; DEFSTRUCT has no per-slot docstring syntax. Document the readers.
(setf (documentation 'inspection-id-for 'function)
      "The id allocator shared by all previews in this response."
      (documentation 'inspection-max-depth 'function)
      "Depth at which a new child becomes an object reference."
      (documentation 'inspection-max-elements 'function)
      "Maximum number of elements or entries per collection."
      (documentation 'inspection-offset 'function)
      "Number of rows to skip in the root, before registering any children."
      (documentation 'inspection-seen 'function)
      "Map of distinct objects to handles in this traversal, including the root."
      (documentation 'inspection-active 'function)
      "Objects on the current path, for distinguishing cycles from shared references."
      (documentation 'inspection-id-limit-p 'function)
      "True once a new object would exceed this response's id budget.")

(defun %value-repr (object view depth)
  "Describe a child. A cycle or shared reference still fits at capacity.
The response shares its id allocator across previews, but each preview
tracks its own expansion path so one local cannot hide another."
  (unless (inspectable-p object)
    (return-from %value-repr (%primitive-value-repr object)))
  (let* ((seen (inspection-seen view))
         (known (gethash object seen))
         (child-depth (1+ depth)))
    (multiple-value-bind (id withheld) (or known (funcall (inspection-id-for view) object))
      (cond
        ;; A snapshot has no persistent handle. Keep this row and its siblings.
        ((and (null id) withheld)
         (make-ht "kind" "object-ref" "summary" (safe-prin1 object) "type" (%type-name object)))
        ((null id)
         (setf (inspection-id-limit-p view) t)
         nil)
        ((gethash object (inspection-active view))
         (make-ht "kind" "circular-ref" "ref_id" id
                  "summary" (format nil "<circular to #~A>" id)))
        (t
         (setf (gethash object seen) id)
         (if (or known (>= child-depth (inspection-max-depth view)))
             (make-ht "kind" "object-ref" "id" id
                      "summary" (safe-prin1 object) "type" (%type-name object))
             (%inspect-object-impl object view child-depth)))))))

(defun %collect-rows (object view depth meta visit)
  "Call VISIT with the starting index and a function to accept each row.
Stop each enclosing collection at the first incomplete row. Reopen that
row at depth one so even a single very large subtree makes progress."
  (let* ((offset (if (zerop depth) (inspection-offset view) 0))
         (index offset)
         (end (+ offset (inspection-max-elements view)))
         (rows nil))
    (when (plusp offset)
      (setf (gethash "offset" meta) offset))
    (block collect
      (funcall visit offset
               (lambda (row)
                 (when (inspection-id-limit-p view)
                   (setf (gethash "truncated" meta) t
                         (gethash "continuation" meta)
                         (make-ht "id" (gethash object (inspection-seen view))
                                  "offset" index "max_depth" 1
                                  "max_elements" (max 1 (- end index))))
                   (return-from collect))
                 (push row rows)
                 (incf index))))
    (nreverse rows)))

;;; Type-specific inspection functions

(defun %inspect-cons (object view depth)
  "Count distinct conses and report a repeated CDR by its absolute position."
  (let* ((limit (inspection-max-elements view))
         (meta (make-ht "max_elements" limit "truncated" nil))
         (seen (make-hash-table :test #'eq))
         (count 0)
         (extent nil))
    (flet ((visit (offset emit)
             (loop with current = object
                   while (consp current)
                   ;; A repeated cons is already known even at the page boundary.
                   ;; Do not walk ahead to find a cycle outside this page.
                   do (let ((start (gethash current seen)))
                        (when start
                          (setf extent "circular"
                                (gethash "cycle_start" meta) start
                                (gethash "cycle_length" meta) (- count start))
                          (return)))
                      (when (>= count (+ offset limit))
                        (setf (gethash "truncated" meta) t)
                        (return))
                      (setf (gethash current seen) count)
                      (when (>= count offset)
                        (funcall emit (%value-repr (car current) view depth)))
                      (incf count)
                      (setf current (cdr current))
                   finally
                      ;; A dotted tail can exhaust the id budget after every
                      ;; cons has been counted.
                      (setf extent count)
                      (when (and current (>= count offset))
                        (funcall emit (make-ht "kind" "dotted-tail"
                                               "value" (%value-repr current view depth)))))))
      (let ((elements (%collect-rows object view depth meta #'visit)))
        (setf (gethash "length" meta) (or extent (format nil ">~D" count)))
        (make-ht "kind" "list" "summary" (safe-prin1 object)
                 "elements" elements "meta" meta)))))

(defun %inspect-array (object view depth)
  "Report storage dimensions, but visit only active elements in row-major order."
  (let* ((total (array-total-size object))
         (pointer (and (vectorp object) (array-has-fill-pointer-p object)
                       (fill-pointer object)))
         (active (or pointer total))
         (limit (inspection-max-elements view))
         (meta (make-ht "total_elements" total "max_elements" limit)))
    (when pointer
      (setf (gethash "active_length" meta) pointer))
    (flet ((visit (offset emit)
             (let ((end (min active (+ offset limit))))
               (setf (gethash "truncated" meta) (< end active))
               (loop for i from offset below end
                     do (funcall emit (%value-repr (row-major-aref object i) view depth))))))
      (make-ht "kind" "array" "summary" (safe-prin1 object)
               "element_type" (let ((type (array-element-type object)))
                                (if (eq type t) "T" (prin1-to-string type)))
               "dimensions" (array-dimensions object)
               "elements" (%collect-rows object view depth meta #'visit)
               "meta" meta))))

(defun %inspect-hash-table (object view depth)
  "Inspect complete key/value pairs, sharing the budget between both sides."
  (let* ((total (hash-table-count object))
         (limit (inspection-max-elements view))
         (meta (make-ht "count" total "max_elements" limit)))
    (flet ((visit (offset emit)
             (let ((index 0)
                   (end (+ offset limit)))
               (setf (gethash "truncated" meta) (< end total))
               (maphash (lambda (key value)
                          (when (>= index end) (return-from visit))
                          (when (>= index offset)
                            (funcall emit (make-ht "key" (%value-repr key view depth)
                                                   "value" (%value-repr value view depth))))
                          (incf index))
                        object))))
      (make-ht "kind" "hash-table" "summary" (safe-prin1 object)
               "test" (symbol-name (hash-table-test object))
               "entries" (%collect-rows object view depth meta #'visit)
               "meta" meta))))

(defun %inspect-function (object)
  "Inspect a function."
  (let ((name nil)
        (lambda-list nil))
    #+sbcl
    (handler-case
        (let ((fun-name-fn (find-symbol "%FUN-NAME" "SB-KERNEL"))
              (introspect-pkg (find-package "SB-INTROSPECT")))
          (when (and fun-name-fn (fboundp fun-name-fn))
            (setf name (funcall fun-name-fn object)))
          (when introspect-pkg
            (let ((lambda-list-fn (find-symbol "FUNCTION-LAMBDA-LIST" introspect-pkg)))
              (when (and lambda-list-fn (fboundp lambda-list-fn))
                (setf lambda-list (funcall lambda-list-fn object))))))
      (error () nil))
    (let ((ht (make-ht "kind" "function"
                       "summary" (safe-prin1 object))))
      (when name
        (setf (gethash "name" ht) (safe-prin1 name)))
      (when lambda-list
        (setf (gethash "lambda_list" ht) (safe-prin1 lambda-list)))
      ht)))

#+sbcl
(defun %sbcl-structure-p (object)
  "Check if OBJECT is an SBCL structure (not standard-object)."
  (and (not (typep object 'standard-object))
       (let ((class (class-of object)))
         (typep class 'structure-class))))

(defun %inspect-slots (object view depth kind slots describe-slot)
  "Report the total number of slots even when only part of the object fits."
  (let ((meta (make-ht "slot_count" (length slots))))
    (flet ((visit (offset emit)
             (handler-case
                 (dolist (slot (nthcdr offset slots))
                   (funcall emit (funcall describe-slot slot)))
               (error () nil))))
      (make-ht "kind" kind "class" (%type-name object) "summary" (safe-prin1 object)
               "slots" (%collect-rows object view depth meta #'visit)
               "meta" meta))))

#+sbcl
(defun %structure-slots (object)
  "Read the structure's slot descriptions using the available SBCL layout API."
  (let ((layout (funcall (find-symbol "LAYOUT-OF" "SB-KERNEL") object))
        (dd-slots (find-symbol "DD-SLOTS" "SB-KERNEL")))
    (or (ignore-errors
          (funcall dd-slots (funcall (find-symbol "LAYOUT-INFO" "SB-KERNEL") layout)))
        ;; Legacy SBCL used a wrapper between the layout and the description.
        (let ((wrapper (funcall (find-symbol "WRAPPER-INFO" "SB-KERNEL") layout)))
          (funcall dd-slots (funcall (find-symbol "WRAPPER-DD" "SB-KERNEL") wrapper))))))

#+sbcl
(defun %inspect-structure (object view depth)
  "Inspect a structure, skipping slots before the requested offset."
  (let ((name-fn (find-symbol "DSD-NAME" "SB-KERNEL"))
        (accessor-fn (find-symbol "DSD-ACCESSOR-NAME" "SB-KERNEL")))
    (flet ((describe-slot (slot)
             (let* ((name (funcall name-fn slot))
                    (accessor (funcall accessor-fn slot))
                    (repr (handler-case (values (funcall accessor object))
                            (:no-error (value) (%value-repr value view depth))
                            (error () (make-ht "kind" "unbound" "summary" "#<unbound-slot>")))))
               (make-ht "name" (symbol-name name) "value" repr))))
      (%inspect-slots object view depth "structure" (ignore-errors (%structure-slots object))
                      #'describe-slot))))

(defun %inspect-instance (object view depth)
  "Inspect a CLOS instance."
  (flet ((describe-slot (slot)
           #-sbcl (declare (ignore slot))
           #+sbcl
           (let* ((name (sb-mop:slot-definition-name slot))
                  (repr (if (slot-boundp object name)
                            (%value-repr (slot-value object name) view depth)
                            (make-ht "kind" "unbound" "summary" "#<unbound-slot>"))))
             (make-ht "name" (symbol-name name) "value" repr))))
    (%inspect-slots object view depth "instance"
                    #+sbcl (ignore-errors (sb-mop:class-slots (class-of object)))
                    #-sbcl nil
                    #'describe-slot)))

(defun %inspect-object-impl (object view depth)
  "Expand a registered object, marking it active only along the current path."
  (let ((active (inspection-active view)))
    (setf (gethash object active) t)
    (unwind-protect
         (let ((result
                 (cond
                   ((consp object) (%inspect-cons object view depth))
                   ((arrayp object) (%inspect-array object view depth))
                   ((hash-table-p object) (%inspect-hash-table object view depth))
                   ((functionp object) (%inspect-function object))
                   #+sbcl
                   ((%sbcl-structure-p object) (%inspect-structure object view depth))
                   ((typep object 'standard-object) (%inspect-instance object view depth))
                   (t (make-ht "kind" "other" "summary" (safe-prin1 object)
                               "type" (%type-name object))))))
           (let ((id (gethash object (inspection-seen view))))
             (when id (setf (gethash "id" result) id)))
           result)
      (remhash object active))))

(defun %clos-hint (object)
  "Return the line pointing at clos-describe for OBJECT, or NIL.
OBJECT qualifies when it is the class its symbol names, or the generic function
its name -- a symbol or (SETF symbol) -- names.  inspect-object shows such an
object's internal representation; clos-describe describes the class or generic
function itself.  Anything else, an anonymous or replaced class included, gets
no hint, and so does an object whose check signals."
  (ignore-errors
   (cond
     ((typep object 'class)
      (let ((name (class-name object)))
        (when (and name (symbolp name) (eq (find-class name nil) object))
          (let ((qualified (qualified-symbol-name name)))
            (format nil "This is the class ~A; clos-describe ~A shows its slots, ~
superclasses, subclasses and methods with source lines."
                    qualified qualified)))))
     ((typep object 'generic-function)
      (let* ((name (sb-mop:generic-function-name object))
             (setf-p (and (consp name) (eq (first name) 'setf)))
             (base (if setf-p (second name) name)))
        (when (and base (symbolp base) (fboundp name) (eq (fdefinition name) object))
          (format nil "This is the generic function ~:[~A~;(SETF ~A)~]; clos-describe ~A ~
lists its methods with their specializers and source lines."
                  setf-p (qualified-symbol-name base) (qualified-symbol-name base))))))))

(defun %lookup-failure (id why)
  "Return the error result for handle ID, which names no object here, WHY
being LOOKUP-OBJECT's third value."
  (ecase why
    (:stale
     (make-ht "error" t
              "code" "OBJECT_STALE"
              "message" (format nil "Object ~A is stale in this session's current worker. ~
It may belong to another session or REPL, a replaced worker, or a registry that was cleared. ~
Use the issuing REPL or obtain a new id in this one."
                                id)))
    (:unissued
     (make-ht "error" t
              "code" "OBJECT_NOT_FOUND"
              "reason" "unissued"
              "message" (format nil "Object id ~A was never issued by this registry. ~
Copy the exact id from the result in this REPL."
                                id)))
    (:evicted
     (make-ht "error" t
              "code" "OBJECT_NOT_FOUND"
              "reason" "evicted"
              "message" (format nil "Object ~A is no longer registered. It may have been evicted ~
to make room for newer objects. Obtain a current id in this REPL."
                                id)))
    (:invalid
     (make-ht "error" t
              "code" "INVALID_OBJECT_ID"
              "message" (format nil "~S is not an object id: ids are strings such as ~
\"o-4f1c9a0e7b2d58c3a91e06f2d7b48c5e-17\", taken from result_object_id or an [object-id: ...] marker."
                                id)))))

(defun %inspect-root (object id-for max-depth max-elements offset)
  "Seed a fresh traversal with the root's response-wide id."
  (let ((view (%make-inspection max-depth max-elements offset id-for)))
    (setf (gethash object (inspection-seen view)) (funcall id-for object))
    (%inspect-object-impl object view 0)))

(defun inspect-object-by-id (id &key (max-depth 1) (max-elements 50) (offset 0))
  "Inspect the object named by ID, skipping OFFSET rows of the root only.
Return structured data or an error. A handle from a previous generation
is stale (OBJECT_STALE) and never resolves to another object."
  (unless (typep offset '(integer 0 *))
    (return-from inspect-object-by-id
      (make-ht "error" t "code" "INVALID_OFFSET"
               "message" "offset must be a non-negative integer")))
  (flet ((inspect-root (id-for object)
           (let ((result (%inspect-root object id-for max-depth max-elements offset))
                 (hint (%clos-hint object)))
             (when hint (setf (gethash "hint" result) hint))
             result)))
    (handler-case
        (multiple-value-bind (result why) (call-with-inspection-ids #'inspect-root :root-id id)
          (or result (%lookup-failure id why)))
      (serious-condition (e)
        (make-ht "error" t "code" "INSPECTION_FAILED"
                 "message" (format nil "Cannot inspect object ~A: ~A" id e))))))

(defun generate-result-preview (object &key (max-depth 1) (max-elements 8) id-for)
  "Preview OBJECT, sharing the enclosing error context's ID-FOR when supplied.
If the tree needs more ids, meta.continuation holds inspect-object arguments
for resuming from the first incomplete row without reevaluating the input."
  (flet ((preview (allocate)
           (%inspect-root object allocate max-depth max-elements 0)))
    (if id-for
        (preview id-for)
        (call-with-inspection-ids #'preview))))

(defparameter *inspect-format-max-depth* 8
  "How deep %WRITE-INSPECT-BODY will recurse into an already-generated preview.

The preview tree is finite -- %VALUE-REPR stops at its own MAX-DEPTH and emits
a circular-ref rather than revisiting an object on the active path -- so this
is not what terminates the walk.  It is a guard for a renderer that is also
handed data decoded from a worker's JSON, where nothing in this process
produced the shape.")

(defun %inspect-repr-text (repr)
  "Return a primitive's Lisp spelling or a composite's summary.
Representations made before the printed field was added use their value."
  (if (hash-table-p repr)
      (or (gethash "printed" repr)
          (let ((value (gethash "value" repr)))
            (if (and value (not (hash-table-p value)))
                (princ-to-string value)
                (or (gethash "summary" repr) "?"))))
      (princ-to-string repr)))

(defun %inspect-expandable-p (repr)
  "True when REPR is a node whose own contents were already expanded.

An object-ref and a circular-ref carry a summary and an id and nothing else,
so they answer false and the walk stops there -- which is exactly where
%VALUE-REPR decided the expansion should stop, whether for depth, for sharing
or for a cycle."
  (and (hash-table-p repr)
       (flet ((filled (key)
                (let ((v (gethash key repr)))
                  (and v (plusp (length v))))))
         (or (filled "elements") (filled "entries") (filled "slots")))))

(defun inspection-continuation-text (result)
  "When the registry limit cut RESULT short, explain how to resume it."
  (let* ((meta (gethash "meta" result))
         (next (and meta (gethash "continuation" meta))))
    (when next
      (format nil "Object ID limit reached. Continue with inspect-object id=~A ~
offset=~D max_depth=1 max_elements=~D."
              (gethash "id" next) (gethash "offset" next) (gethash "max_elements" next)))))

(defun %write-collection-status (stream node pad)
  "Describe a cycle, a fill pointer or the rest of a clipped page."
  (let* ((meta (gethash "meta" node))
         (start (and meta (gethash "cycle_start" meta)))
         (active (and meta (gethash "active_length" meta))))
    (when start
      (format stream "~&~ACDR of [~D] points to [~D]"
              pad (1- (+ start (gethash "cycle_length" meta))) start))
    (when active
      (format stream "~&~AActive length ~D, capacity ~D"
              pad active (gethash "total_elements" meta)))
    (when (and meta (member (gethash "truncated" meta) '(t yason:true)))
      (let ((next (inspection-continuation-text node))
            (total (or active (gethash "total_elements" meta)
                       (gethash "count" meta) (gethash "length" meta))))
        (if next
            (format stream "~&~A... (truncated) ~A" pad next)
            (format stream "~&~A... (truncated, ~A total)" pad total))))))

(defun %write-inspect-body (stream node indent depth)
  "Write NODE's elements, entries, slots and truncation note to STREAM, each
line indented INDENT spaces, recursing into a child that was itself expanded.

The recursion is what makes a raised max_depth visible.  %VALUE-REPR already
builds the nested node -- a hash-table inside a hash-table comes back with its
own \"entries\" -- and this used to print only its summary, so asking for more
depth changed the JSON and nothing a reader could see.  Nothing is inspected
again here; only what was already generated is written out.

A composite hash-table KEY is named with its object-id rather than expanded:
its structure under the row it keys reads as the value's."
  (let ((pad (make-string indent :initial-element #\Space))
        (item-pad (make-string (+ indent 2) :initial-element #\Space)))
    (flet ((nested (repr)
             (when (and (< depth *inspect-format-max-depth*)
                        (%inspect-expandable-p repr))
               (%write-inspect-body stream repr (+ indent 4) (1+ depth)))))
      (let ((elements (gethash "elements" node))
            (meta (gethash "meta" node)))
        (when (and elements (plusp (length elements)))
          (format stream "~&~AElements:" pad)
          (loop for element in (coerce elements 'list)
                for i from (or (and (hash-table-p meta) (gethash "offset" meta)) 0)
                for tail-p = (and (hash-table-p element)
                                  (equal "dotted-tail" (gethash "kind" element)))
                for value = (if tail-p (gethash "value" element) element)
                for id = (when (hash-table-p value)
                           (or (gethash "id" value) (gethash "ref_id" value)))
                do (format stream "~&~A[~D] ~A~A~@[ [object-id: ~A]~]"
                           item-pad i (if tail-p ". " "") (%inspect-repr-text value) id)
                   (nested value))))
      (let ((entries (gethash "entries" node)))
        (when (and entries (plusp (length entries)))
          (format stream "~&~AEntries (~A test):" pad
                  (or (gethash "test" node) "EQL"))
          (loop for entry in (coerce entries 'list)
                do (when (hash-table-p entry)
                     (let ((k (gethash "key" entry))
                           (v (gethash "value" entry)))
                       (format stream
                               "~&~A~A~@[ [key-object-id: ~A]~] => ~A~@[ [object-id: ~A]~]"
                               item-pad
                               (%inspect-repr-text k)
                               (when (hash-table-p k)
                                 (or (gethash "id" k) (gethash "ref_id" k)))
                               (%inspect-repr-text v)
                               (when (hash-table-p v)
                                 (or (gethash "id" v) (gethash "ref_id" v))))
                       (nested v))))))
      (let ((slots (gethash "slots" node)))
        (when (and slots (plusp (length slots)))
          (format stream "~&~ASlots:" pad)
          (loop for slot in (coerce slots 'list)
                do (when (hash-table-p slot)
                     (let ((v (gethash "value" slot)))
                       (format stream "~&~A~A: ~A~@[ [object-id: ~A]~]"
                               item-pad
                               (gethash "name" slot "?")
                               (%inspect-repr-text v)
                               (when (hash-table-p v)
                                 (or (gethash "id" v) (gethash "ref_id" v))))
                       (nested v))))))
      (%write-collection-status stream node item-pad))))

(defun format-inspect-elements (inspection-result &key (header t))
  "Format structured inspection data as human-readable text lines.

HEADER, true by default, writes the leading kind/summary, object-id and hint
lines.  A caller that has already named the object -- repl-eval's backtrace,
which prints a local's name, value and object-id on its own line before
expanding it -- passes NIL and gets only the body: the elements, entries,
slots and truncation note.  The result is then the empty string for an object
whose preview has no body, so a caller must check before writing it.

A child that was itself expanded is written out under its own row
(%WRITE-INSPECT-BODY), so raising max_depth shows more here and not only in
the JSON."
  (with-output-to-string (s)
    (when header
      (format s "[~A] ~A"
              (gethash "kind" inspection-result)
              (gethash "summary" inspection-result))
      (when (gethash "id" inspection-result)
        (format s "~&[object-id: ~A]" (gethash "id" inspection-result)))
      (when (gethash "hint" inspection-result)
        (format s "~&Hint: ~A" (gethash "hint" inspection-result))))
    (%write-inspect-body s inspection-result 0 0)))
