(defpackage #:cl-mcp/src/debugger-preview
  (:use #:cl)
  (:import-from #:cl-mcp/src/object-registry #:inspectable-p #:call-with-inspection-ids)
  (:import-from #:cl-mcp/src/utils/sanitize #:copy-stack-string #:json-number-p)
  (:export #:generate-debugger-preview))

(in-package #:cl-mcp/src/debugger-preview)

(declaim (optimize (debug 3) (safety 3)))

(defun %table (&rest pairs)
  (let ((table (make-hash-table :test #'equal)))
    (loop for (key value) on pairs by #'cddr
          do (setf (gethash key table) value))
    table))

(defun %type-name (object)
  (let ((type (type-of object)))
    (symbol-name (if (consp type) (car type) type))))

(defun %print-preview (object)
  ;; Match ordinary preview bounds, but never recover around user printers.
  (let ((*print-level* 3) (*print-length* 10)
        (*print-readably* nil) (*print-circle* nil))
    (prin1-to-string object)))

(defun %primitive (object)
  (let* ((printed (%print-preview object))
         (result (%table "type" (if (characterp object) "CHARACTER" (%type-name object))
                         "value" (typecase object
                                   (string (copy-stack-string object))
                                   (symbol (symbol-name object))
                                   (character (string object))
                                   ;; A number JSON cannot carry goes as its text,
                                   ;; as in the ordinary inspector (#417).
                                   (number (if (json-number-p object) object printed))
                                   (t object))
                         "printed" printed)))
    (when (symbolp object)
      (setf (gethash "type" result) "SYMBOL")
      (when (symbol-package object)
        (setf (gethash "package" result) (package-name (symbol-package object)))))
    result))

(defun %function-preview (object)
  (let ((result (%table "kind" "function" "summary" (%print-preview object))))
    #+sbcl
    (let* ((name (sb-kernel:%fun-name object))
           (package (find-package "SB-INTROSPECT"))
           (accessor (and package (find-symbol "FUNCTION-LAMBDA-LIST" package))))
      (when name
        (setf (gethash "name" result) (%print-preview name)))
      (when (and accessor (fboundp accessor))
        (let ((lambda-list (funcall accessor object)))
          (when lambda-list
            (setf (gethash "lambda_list" result) (%print-preview lambda-list))))))
    result))

(defun generate-debugger-preview (object &key (max-depth 1) (max-elements 8) id-for)
  "Collect an object preview only under a debugger diagnostic boundary.

This collector has no printer or inspector recovery handlers: every secondary
condition must reach the caller's diagnostic handler or secondary debugger hook.
It depends only on the registry, not on the ordinary inspector's tool graph."
  (unless id-for
    (return-from generate-debugger-preview
      (call-with-inspection-ids
       (lambda (allocate)
         (generate-debugger-preview object :max-depth max-depth :max-elements max-elements
                                           :id-for allocate)))))
  (let ((seen (make-hash-table :test #'eq))
        (active (make-hash-table :test #'eq)))
    (labels
        ((handle (value)
           (or (gethash value seen)
               (multiple-value-bind (id withheld) (funcall id-for value)
                 (when (and (null id) withheld)
                   (return-from handle nil))
                 ;; Do not intercept any conditions in the diagnostic path.
                 ;; A local already has a reserved root. Leave its expansion
                 ;; to inspect-object if the remaining budget cannot fit it.
                 (unless id
                   (let ((root (gethash object seen)))
                     (return-from generate-debugger-preview
                       (%table "kind" "object-ref" "id" root "summary" (%print-preview object)
                               "meta" (%table "truncated" t "continuation"
                                              (%table "id" root "offset" 0 "max_depth" 1
                                                      "max_elements" max-elements))))))
                 (setf (gethash value seen) id))))
         (summary (value)
           (%table "kind" "object-ref" "summary" (%print-preview value) "type" (%type-name value)))
         (reference (value &optional circular-p)
           (let ((id (handle value)))
             (cond ((null id) (summary value))
                   (circular-p
                    (%table "kind" "circular-ref" "ref_id" id
                            "summary" (format nil "<circular to #~A>" id)))
                   (t (let ((node (summary value)))
                        (setf (gethash "id" node) id)
                        node)))))
         (child (value depth)
           (cond
             ((not (inspectable-p value)) (%primitive value))
             ((gethash value active) (reference value t))
             ((or (>= (1+ depth) max-depth) (gethash value seen)) (reference value))
             (t (expand value (1+ depth)))))
         (list-preview (value depth)
           (let ((elements nil) (count 0) (current value)
                 (positions (make-hash-table :test #'eq))
                 (meta (%table "max_elements" max-elements "truncated" nil)))
             (loop while (and (consp current) (< count max-elements)
                              (not (gethash current positions)))
                   do (setf (gethash current positions) count)
                      (push (child (car current) depth) elements)
                      (incf count)
                      (setf current (cdr current)))
             ;; Recognize a repeated cons even at the exact element limit.
             (let ((start (gethash current positions)))
               (cond
                 (start
                  (setf (gethash "length" meta) "circular"
                        (gethash "cycle_start" meta) start
                        (gethash "cycle_length" meta) (- count start)))
                 ((consp current)
                  (setf (gethash "length" meta) (format nil ">~D" count)
                        (gethash "truncated" meta) t))
                 (t
                  (setf (gethash "length" meta) count)
                  (when current
                    (push (%table "kind" "dotted-tail" "value" (child current depth))
                          elements)))))
             (%table "kind" "list" "summary" (%print-preview value)
                     "elements" (nreverse elements) "meta" meta)))
         (array-preview (value depth)
           (let* ((total (array-total-size value))
                  (active (if (vectorp value) (length value) total))
                  (limit (min active max-elements))
                  (meta (%table "total_elements" total "truncated" (> active limit)
                                "max_elements" max-elements)))
             (when (array-has-fill-pointer-p value)
               (setf (gethash "active_length" meta) active))
             (%table "kind" "array" "summary" (%print-preview value)
                     "element_type" (prin1-to-string (array-element-type value))
                     "dimensions" (array-dimensions value)
                     "elements" (loop for i below limit
                                      collect (child (row-major-aref value i) depth))
                     "meta" meta)))
         (hash-preview (value depth)
           (let ((entries nil) (count 0))
             (block collect
               (maphash (lambda (key item)
                          (when (>= count max-elements) (return-from collect))
                          (push (%table "key" (child key depth) "value" (child item depth))
                                entries)
                          (incf count))
                        value))
             (%table "kind" "hash-table" "summary" (%print-preview value)
                     "test" (symbol-name (hash-table-test value)) "entries" (nreverse entries)
                     "meta" (%table "count" (hash-table-count value)
                                    "truncated" (> (hash-table-count value) count)
                                    "max_elements" max-elements))))
         (instance-preview (value depth structure-p)
           (let ((slots nil))
             #+sbcl
             (dolist (slot (sb-mop:class-slots (class-of value)))
               (let ((name (sb-mop:slot-definition-name slot)))
                 (push (%table "name" (symbol-name name)
                               "value" (if (slot-boundp value name)
                                           (child (slot-value value name) depth)
                                           (%table "kind" "unbound"
                                                   "summary" "#<unbound-slot>")))
                       slots)))
             (setf slots (nreverse slots))
             (%table "kind" (if structure-p "structure" "instance")
                     "class" (%type-name value) "summary" (%print-preview value)
                     "slots" slots "meta" (%table "slot_count" (length slots)))))
         (expand (value depth)
           (let ((id (handle value)))
             (when (and (null id) (plusp depth))
               (return-from expand (summary value)))
             (setf (gethash value active) t)
             (unwind-protect
                  (let ((result
                          (cond
                            ((consp value) (list-preview value depth))
                            ((arrayp value) (array-preview value depth))
                            ((hash-table-p value) (hash-preview value depth))
                            ((functionp value) (%function-preview value))
                            ((typep value 'structure-object) (instance-preview value depth t))
                            ((typep value 'standard-object) (instance-preview value depth nil))
                            (t (%table "kind" "other" "summary" (%print-preview value)
                                       "type" (%type-name value))))))
                    (when id (setf (gethash "id" result) id))
                    result)
               (remhash value active)))))
      (expand object 0))))
