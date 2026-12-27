;;;; src/test-runner/printing.lisp
;;;;
;;;; Printing a failure's values within character, depth and stack limits.

(defpackage #:cl-mcp/src/test-runner/printing
  (:use #:cl)
  (:export #:%internal-function
           #:%nested-past-limit-p
           #:%printed
           #:%render-framework-report
           #:%source-text))

(in-package #:cl-mcp/src/test-runner/printing)

(defparameter *failure-print-max-chars* 1000000
  "Characters one printed field of a failure may run to.  Printing stops there,
so a value with no end -- a circular one that even *PRINT-CIRCLE* cannot
shorten, a PRINT-OBJECT method that writes without end -- keeps this much text
and no more.  It bounds the text written to the stream, not every cost: a print
with *PRINT-CIRCLE* T first walks the object without writing, and a PRINT-OBJECT
method that builds a string of its own before writing it is outside it.  The
report's text shows a field cut to *FAILURE-FIELD-MAX-CHARS*; this bounds the
whole copy kept under its object-id.")

(define-condition %print-overflow (serious-condition) ()
  (:documentation "Signalled by a %CAPPED-TEXT-STREAM written past its room.  Not an
ERROR, so an IGNORE-ERRORS or (HANDLER-CASE … (ERROR …)) inside a PRINT-OBJECT
method does not swallow it and print on."))

(defun %render-framework-report (render &rest arguments)
  "Call RENDER with ARGUMENTS while a framework formats a diagnostic.
A test can print shared structure itself or set a short *PRINT-LENGTH*.
Only the framework's own printer needs to handle unbounded circular lists."
  (let ((*print-circle* t)
        (*print-length* nil))
    (apply render arguments)))

(defun %internal-function (package &rest names)
  "Return the function the first of NAMES, fbound in PACKAGE, names, or NIL.  For
an SBCL internal that was renamed between releases -- LAYOUT-INFO was
WRAPPER-INFO in SBCL 2.1 to 2.3 -- which written as PACKAGE::NAME would stop
this file from reading at all where the name is missing.  Defined before the
LOAD-TIME-VALUE forms that call it, which run as this file's FASL loads."
  (loop for name in names
        for symbol = (find-symbol name package)
        when (and symbol (fboundp symbol))
          return (fdefinition symbol)))

(defparameter *print-stack-reserve* (* 512 1024)
  "Bytes of control stack a failure's print must leave free.  A print that gets
closer is stopped (%PRINT-TOO-DEEP) at its next write.  *PRINT-LEVEL* bounds the
printer's own recursion, but a PRINT-OBJECT method that prints its slots with
FORMAT ~S adds no level of its own, so a chain of such objects is not cut, nor
is a rank-0 array inside another: those recursed until the test's thread ran
out of stack.  SBCL handles
a thread's first exhaustion and leaves its guard page down, and the next one in
the process ends it -- the worker.")

(define-condition %print-too-deep (serious-condition) ()
  (:documentation "Signalled by a %CAPPED-TEXT-STREAM written to with less than
*PRINT-STACK-RESERVE* bytes of stack left."))

(defun %stack-room ()
  "Return how many bytes of this thread's control stack are left: its size less
what is in use, or MOST-POSITIVE-FIXNUM when this SBCL does not say.  Counted
this way, not from the stack pointer to one end, since the stack grows down on
x86-64 but up on ARM64, where the pointer starts at the stack's start.  Read
from the exported per-thread stack bounds that CONTROL-STACK-USAGE itself
reads: a thread-structure slot constant used for the end is missing from SBCL
2.0, and naming it kept this file from loading there.  CONTROL-STACK-USAGE,
internal, is looked up by name for the same reason."
  (let ((usage (load-time-value
                (%internal-function "SB-KERNEL" "CONTROL-STACK-USAGE"))))
    (if usage
        (- (- (sb-kernel:get-lisp-obj-address sb-vm:*control-stack-end*)
              (sb-kernel:get-lisp-obj-address sb-vm:*control-stack-start*))
           (funcall usage))
        most-positive-fixnum)))

(defclass %capped-text-stream (sb-gray:fundamental-character-output-stream)
  ((sink :initform (make-string-output-stream) :reader %sink)
   (room :initarg :room :accessor %room)
   (column :initform 0 :accessor %column))
  (:documentation "A character sink that keeps ROOM characters and then signals
%PRINT-OVERFLOW, stopping the printer that writes to it, and that signals
%PRINT-TOO-DEEP at a write made with less than *PRINT-STACK-RESERVE* bytes of
stack left.  The column is kept, since the pretty printer and FRESH-LINE ask for
it."))

(defun %note-written (stream string start end)
  "Count STRING[START,END), just written to STREAM, against its room and column."
  (decf (%room stream) (- end start))
  (let ((newline (position #\Newline string :start start :end end :from-end t)))
    (if newline
        (setf (%column stream) (- end newline 1))
        (incf (%column stream) (- end start)))))

(defmethod sb-gray:stream-write-char ((stream %capped-text-stream) character)
  (when (<= (%room stream) 0)
    (error '%print-overflow))
  (when (< (%stack-room) *print-stack-reserve*)
    (error '%print-too-deep))
  (write-char character (%sink stream))
  (decf (%room stream))
  (if (char= character #\Newline)
      (setf (%column stream) 0)
      (incf (%column stream)))
  character)

(defmethod sb-gray:stream-write-string ((stream %capped-text-stream) string
                                        &optional (start 0) end)
  (when (< (%stack-room) *print-stack-reserve*)
    (error '%print-too-deep))
  (let* ((end (or end (length string)))
         (taken (min (- end start) (max 0 (%room stream)))))
    (write-string string (%sink stream) :start start :end (+ start taken))
    (%note-written stream string start (+ start taken))
    (when (< (+ start taken) end)
      (error '%print-overflow)))
  string)

(defmethod sb-gray:stream-line-column ((stream %capped-text-stream))
  (%column stream))

(defparameter *failure-print-max-depth* 500
  "Levels of nesting a failure's printed field may reach: the *PRINT-LEVEL* every
field is printed with.  The printer recurses once per level, and a test's
thread that runs out of its stack twice in one process ends it (SBCL leaves the
guard page down after the first).  Pretty printing one level costs at most about
1.5 KB of stack, so 500 levels stay well inside a thread's 2 MB.  A value the
walk finds nested this deep is printed to this level and says it was cut, except
a condition, whose report prints only what it chooses of its data: one cut
there shows the printer's # alone, as does nesting inside an object that prints
its own slots, which the walk does not enter.")

(defparameter *failure-print-walk-limit* 1000000
  "Conses and array elements %NESTING looks at before it stops with what it has
found and says it is unsure: it walks before every print, so a value of tens of
millions of elements must not cost a walk of all of them.")

(defun %walked-p (item)
  "True when %NESTING walks into ITEM: a cons, an array that is not a string, a
structure, or a condition."
  (or (consp item)
      (and (arrayp item) (not (stringp item)))
      (typep item 'structure-object)
      (typep item 'condition)))

(defun %children (item printing-slots budget)
  "Return what the printer prints inside ITEM, a level deeper, that %NESTING walks
into, and how many elements it looked at to find them, at most BUDGET.  Those
are a vector's active elements or an array's (not a string's characters), a
condition's slot values, which its report may print, or the boxed slots of a
structure that prints them -- one whose PRINT-OBJECT is the default structure
method, which a hash table's, say, is not.  PRINTING-SLOTS is an EQ table from
class to that answer, filled as classes are met.  A list is walked by %NESTING
itself.

A structure's slots are read by the layout the instance itself carries, and
only below its own length: an instance made before an incompatible DEFSTRUCT
redefinition is shorter than the current definition, and reading it by that
definition read past its end."
  (flet ((walked (values)
           (values (remove-if-not #'%walked-p values) (length values))))
    (cond ((and (arrayp item) (not (stringp item)) (eq (array-element-type item) t))
           (let ((size (min (if (vectorp item) (length item) (array-total-size item))
                            budget)))
             (walked (loop for index from 0 below size
                           collect (row-major-aref item index)))))
          ((typep item 'condition)
           (walked (loop for slot in (sb-mop:class-slots (class-of item))
                         for name = (sb-mop:slot-definition-name slot)
                         when (slot-boundp item name)
                           collect (slot-value item name))))
          ((typep item 'structure-object)
           (let* ((class (class-of item))
                  (prints (multiple-value-bind (known present) (gethash class printing-slots)
                            (if present
                                known
                                (setf (gethash class printing-slots)
                                      (let ((method (first (compute-applicable-methods
                                                            #'print-object
                                                            (list item *standard-output*)))))
                                        (and method
                                             (equal (sb-mop:method-specializers method)
                                                    (list (find-class 'structure-object)
                                                          (find-class t))))))))))
             (if prints
                 (let* ((layout-of (load-time-value
                                    (%internal-function "SB-KERNEL" "%INSTANCE-LAYOUT"
                                                        "%INSTANCE-WRAPPER")))
                        (info-of (load-time-value
                                  (%internal-function "SB-KERNEL" "LAYOUT-INFO"
                                                      "WRAPPER-INFO")))
                        (description (and layout-of info-of
                                          (funcall info-of (funcall layout-of item))))
                        (length (sb-kernel:%instance-length item)))
                   (walked (and (typep description 'sb-kernel:defstruct-description)
                                (loop for slot in (sb-kernel:dd-slots description)
                                      for index = (sb-kernel:dsd-index slot)
                                      when (and (eq (sb-kernel:dsd-raw-type slot) t)
                                                (< index length))
                                        collect (sb-kernel:%instance-ref item index)))))
                 (values nil 0))))
          (t (values nil 0)))))

(defun %nesting (object)
  "Return three values for OBJECT, a failure's value: how deep its lists, arrays,
structures and conditions nest, whether they hold a cycle, and whether the walk
was unsure of either -- it met a node twice, whose depth it counts only where it
met it first, or it stopped at its limit.  Walked with a stack of its own, not
by recursion, so a value that would exhaust the printer's stack is measured
without exhausting this one.  A list's CDR is the same level as the list, as
the printer sees it, and its CAR one deeper.  Every element looked at counts
towards *FAILURE-PRINT-WALK-LIMIT*, an array's included."
  (let ((on-path (make-hash-table :test 'eq))
        (done (make-hash-table :test 'eq))
        (printing-slots (make-hash-table :test 'eq))
        (stack (list (list :enter object 0)))
        (deepest 0)
        (cyclic nil)
        (unsure nil)
        (visits 0))
    (loop while stack
          do (when (>= visits *failure-print-walk-limit*)
               (setf unsure t)
               (return))
             (destructuring-bind (action item depth) (pop stack)
               (cond ((eq action :exit)
                      (remhash item on-path)
                      (setf (gethash item done) t))
                     ((not (%walked-p item)))
                     ((gethash item on-path)
                      ;; Not the end of the walk: what lies past the cycle
                      ;; still nests, and is printed.
                      (setf cyclic t))
                     ((gethash item done)
                      (setf unsure t))
                     (t
                      (incf visits)
                      (setf deepest (max deepest depth)
                            (gethash item on-path) t)
                      (push (list :exit item depth) stack)
                      (if (consp item)
                          ;; Atoms are not pushed: a long list of numbers
                          ;; would cons an entry for each.
                          (progn (when (%walked-p (cdr item))
                                   (push (list :enter (cdr item) depth) stack))
                                 (when (%walked-p (car item))
                                   (push (list :enter (car item) (1+ depth)) stack)))
                          (multiple-value-bind (children scanned)
                              (%children item printing-slots
                                         (- *failure-print-walk-limit* visits))
                            (incf visits scanned)
                            (dolist (child children)
                              (push (list :enter child (1+ depth)) stack))))))))
    (values deepest cyclic unsure)))

(defun %nested-past-limit-p (object)
  "True when OBJECT nests to *FAILURE-PRINT-MAX-DEPTH* or deeper, where %PRINTED
cuts it.  False too when the walk stopped before it could tell (%NESTING)."
  (>= (handler-case (values (%nesting object))
        (error () 0))
      *failure-print-max-depth*))

(defun %printed (object &key (escape t))
  "Return OBJECT printed for a failure report, with ESCAPE as PRIN1 (true) or
PRINC (false) print it, whatever printer settings the worker holds.

A test runs on a thread of its own, which sees the worker's global printer
variables: a circular value printed forever under *PRINT-CIRCLE* NIL and held
the run until its deadline, and a *PRINT-LENGTH* set in repl-eval cut a list to
(1 2 ...) in a report whose object-id was said to hold it whole.  So length,
lines, base, radix, case, the right margin and SBCL's vector length are fixed
here, and the text is printed into a stream of *FAILURE-PRINT-MAX-CHARS*
characters, which also stops a print that comes within *PRINT-STACK-RESERVE* of
the end of the stack.

The level is always *FAILURE-PRINT-MAX-DEPTH*: the printer recurses once per
level, and a test's thread that runs out of stack twice in one process ends it.
The level bounds the printer's own recursion; the stack check, a PRINT-OBJECT
method's that prints its slots with FORMAT.

The value is walked first (%NESTING) to choose how to print it.  A cycle found
there is printed with *PRINT-CIRCLE* T, which ends it.  Anything else is
printed with *PRINT-CIRCLE* NIL, as source reads -- with it on, two string
constants the compiler made one object print as #1=\"a\" #1#, and an ASSERT's
report shows each subform twice -- and printed again with it on only when it
overflows and the walk was unsure, as with a cycle past the walk's limit.  A
cyclic value, or one nested to the level, is printed without the pretty
printer, which recurses through quoted forms without counting a level.  A value
cut says so, but for a cut the walk cannot see -- inside a condition's report or
an object printing its own slots -- which shows the printer's # alone; a walk
that fails leaves the value to the level and the stream.  A PRINT-OBJECT method
that signals -- one reading an unbound slot, say -- stops the print there, and
the text so far is kept and says which condition stopped it (#418); that text is
printed without the pretty printer, whose buffer the error loses.  A cyclic
value keeps none: the circle walk calls the method before anything is written."
  (multiple-value-bind (depth cyclic unsure)
      (handler-case (%nesting object)
        (error () (values 0 nil t)))
    (let* ((deep (>= depth *failure-print-max-depth*))
           (pretty (and *print-pretty* (not cyclic) (not deep)))
           (signalled nil))
      (flet ((attempt (circle &optional (pretty pretty))
               ;; Values: the text printed, and :WHOLE, :OVERFLOW, :TOO-DEEP,
               ;; :EXHAUSTED or :SIGNALLED (SIGNALLED then names the condition).
               (let ((stream (make-instance '%capped-text-stream
                                            :room *failure-print-max-chars*)))
                 (handler-case
                     (let ((*read-default-float-format* 'single-float)
                           (sb-ext:*print-vector-length* nil))
                       (write object :stream stream :escape escape :readably nil
                                     :circle circle :length nil :lines nil
                                     :level *failure-print-max-depth*
                                     :pretty pretty
                                     :base 10 :radix nil :case :upcase :array t :gensym t
                                     :right-margin nil :miser-width nil)
                       (values (get-output-stream-string (%sink stream)) :whole))
                   (%print-overflow ()
                     (values (get-output-stream-string (%sink stream)) :overflow))
                   (%print-too-deep ()
                     (values (get-output-stream-string (%sink stream)) :too-deep))
                   (storage-condition ()
                     (values (get-output-stream-string (%sink stream)) :exhausted))
                   (error (condition)
                     (setf signalled (type-of condition))
                     (values (get-output-stream-string (%sink stream)) :signalled)))))
             (cut (text outcome)
               (format nil "~A … [~A]" text
                       (ecase outcome
                         (:overflow (format nil "printing stopped at ~D characters"
                                            *failure-print-max-chars*))
                         (:too-deep "printing stopped: nested too deeply to print")
                         (:exhausted "printing stopped: out of stack or memory")
                         (:signalled
                          (format nil "printing stopped: ~A signalled"
                                  (with-standard-io-syntax (prin1-to-string signalled))))
                         (:level (format nil "nested deeper than ~D levels, cut there"
                                         *failure-print-max-depth*))))))
        ;; Printed with escapes, a condition prints its data by code of its
        ;; own: SBCL's TYPE-ERROR writes its datum with WRITE-TO-STRING :PRETTY
        ;; T into a string of its own, out of reach of the level and of the
        ;; stream's stack check.  One whose data nest that deep is named, not
        ;; printed.  Its report, printed without escapes, writes to the stream.
        (when (and escape deep (typep object 'condition))
          (return-from %printed
            (format nil "~S, not printed: it holds data nested ~D levels or more"
                    (type-of object) *failure-print-max-depth*)))
        (multiple-value-bind (text outcome) (attempt cyclic)
          (when (and (eq outcome :overflow) (not cyclic) unsure)
            (multiple-value-bind (circular again) (attempt t)
              (when (eq again :whole)
                (setf text circular outcome :whole))))
          ;; Retry without the pretty printer to retain the text emitted
          ;; before the error. The pretty printer may still hold it in a buffer.
          (when (and (eq outcome :signalled) pretty)
            (setf (values text outcome) (attempt cyclic nil)))
          (cond ((not (eq outcome :whole)) (cut text outcome))
                ;; A condition's report prints what it chooses of its data, so
                ;; one holding a deep value need not have been cut.
                ((and deep (not (typep object 'condition))) (cut text :level))
                (t text)))))))

(defun %source-text (object)
  "Return OBJECT printed the way source is written: escapes on, so a string
keeps its quotes and a keyword its colon, and *PRINT-READABLY* off, so an
object with no readable representation still prints as #<...> instead of
signaling PRINT-NOT-READABLE.  The printer is set by %PRINTED, not by whatever
the worker holds, and stops at *FAILURE-PRINT-MAX-CHARS*.

PRINC-TO-STRING stood here once, and it made failure reports contradict their
own verdict: with escapes off it printed the string \"6\" and the number 6 as
the same token and dropped the colon from every keyword, so a failing
(equal \"6\" 6) was reported as the visibly true (EQUAL 6 6), under a ✗ FAIL,
beside a MAKE-INSTANCE call whose initargs had lost their colons."
  (%printed object))
