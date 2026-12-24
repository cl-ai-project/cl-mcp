;;;; src/object-registry.lisp
;;;;
;;;; FIFO cache for object inspection.
;;;; Stores objects under opaque string handles for later inspection via the
;;;; inspect-object tool.
;;;;
;;;; A handle names its registry's generation as well as the object:
;;;; "o-<generation>-<n>".  A generation is drawn at random the first time a
;;;; registry hands out a handle, and again whenever the registry is cleared,
;;;; so a handle from an earlier worker image -- a worker that crashed, was
;;;; killed or retired, and was replaced by a fresh one numbering its objects
;;;; from 1 again -- or from before a clear, is recognized as stale and
;;;; refused.  It never names whatever object the new image happens to hold
;;;; under the same number.

(defpackage #:cl-mcp/src/object-registry
  (:use #:cl)
  (:import-from #:bordeaux-threads
                #:make-lock
                #:with-lock-held)
  (:import-from #:cl-ppcre #:scan)
  (:import-from #:cl-mcp/src/utils/random
                #:generate-random-hex-string)
  (:export #:*object-registry*
           #:inspectable-p
           #:object-id-p
           #:register-object
           #:lookup-object
           #:call-with-inspection-ids
           #:+max-registry-size+
           #:clear-registry
           #:registry-count))

(in-package #:cl-mcp/src/object-registry)

;;; Configuration

(defconstant +max-registry-size+ 1000
  "Maximum number of objects to keep in the registry.")

;;; Registry Structure

(defstruct (object-registry (:constructor %make-object-registry))
  "FIFO cache for inspectable objects. Explicit inspection refreshes the root."
  (storage (make-hash-table :test 'eql) :type hash-table)
  (history (make-array +max-registry-size+ :initial-element nil) :type simple-vector)
  (head 0 :type fixnum)  ; Next position to write
  (count 0 :type fixnum) ; Number of items in history
  (next-id 1 :type integer)
  ;; Drawn when the first handle is handed out rather than when the registry
  ;; is made: a registry made at load time and saved in a core would
  ;; otherwise give every image started from that core the same generation.
  (generation nil)
  (lock (bt:make-lock "object-registry")))

(defun make-object-registry ()
  "Create a new object registry."
  (%make-object-registry))

(defvar *object-registry* (make-object-registry)
  "Global registry for inspectable objects.")

;;; Predicates

(defun inspectable-p (object)
  "Return T if OBJECT should be registered for inspection.
Primitives (numbers, strings, symbols, characters) are excluded."
  (not (or (numberp object)
           (stringp object)
           (symbolp object)
           (characterp object))))

;;; Handles

(defun %new-generation ()
  "Return a fresh generation token: 128 random bits.  The id's one promise is
that a stale handle never names another object, which a generation shared
by two images would break; at this width that is not a matter of luck."
  (generate-random-hex-string 16))

(defun %generation (registry)
  "Return REGISTRY's generation, drawing one first if it has none.  Called
with the lock held."
  (or (object-registry-generation registry)
      (setf (object-registry-generation registry) (%new-generation))))

(defun %handle (generation number)
  "Return the handle naming object NUMBER of GENERATION."
  (format nil "o-~A-~D" generation number))

(defun object-id-p (value)
  "Whether VALUE has the wire spelling of an object id, independent of its registry."
  (and (stringp value)
       (not (null (scan "^o-[0-9a-fA-F]{32}-[1-9][0-9]*\\z" value)))))

(defun %parse-handle (handle)
  "Return HANDLE's generation and number, or NIL for a malformed id."
  (when (object-id-p handle)
    (let ((dash (position #\- handle :start 2)))
      (values (subseq handle 2 dash) (parse-integer handle :start (1+ dash))))))

;;; Registry Operations

(defun %evict-oldest (registry)
  "Remove the oldest entry from REGISTRY. Called with lock held."
  (let ((history (object-registry-history registry))
         (storage (object-registry-storage registry))
         (head (object-registry-head registry))
         (count (object-registry-count registry)))
    (when (>= count +max-registry-size+)
      ;; Calculate position of oldest entry (FIFO)
      (let* ((oldest-pos (mod head +max-registry-size+))
             (oldest-id (aref history oldest-pos)))
        (when oldest-id
          (remhash oldest-id storage)
          (setf (aref history oldest-pos) nil))))))

(defun %store-object (registry number object)
  "Append a new entry to the FIFO. The caller holds the lock."
  (let ((head (object-registry-head registry)))
    (%evict-oldest registry)
    (setf (gethash number (object-registry-storage registry)) object
          (aref (object-registry-history registry) head) number
          (object-registry-head registry) (mod (1+ head) +max-registry-size+)
          (object-registry-count registry)
          (min (1+ (object-registry-count registry)) +max-registry-size+))))

(defun register-object (object &optional (registry *object-registry*))
  "Register an inspectable OBJECT, evicting the oldest entry if full.
Return its string handle, or NIL for a primitive."
  (when (inspectable-p object)
    (bt:with-lock-held ((object-registry-lock registry))
      (let ((number (object-registry-next-id registry)))
        (incf (object-registry-next-id registry))
        (%store-object registry number object)
        (%handle (%generation registry) number)))))

(defun %refresh-entry (registry number)
  "Move NUMBER to the newest position without changing any other entry's order.
The caller holds the lock and has already verified the handle's generation."
  (let ((history (object-registry-history registry))
        (newest (mod (1- (object-registry-head registry)) +max-registry-size+)))
    (loop for i = (position number history) then next
          for next = (mod (1+ i) +max-registry-size+)
          until (= i newest)
          do (setf (aref history i) (aref history next)))
    (setf (aref history newest) number)))

(defun lookup-object (handle &optional (registry *object-registry*))
  "Look up the object HANDLE names in REGISTRY.
Returns three values: the object (or NIL), a boolean saying whether it was
found, and why not when it was not:

  :STALE    HANDLE belongs to a different generation, possibly a live
            worker in another session, an earlier worker or a cleared registry.
  :UNISSUED This generation has not allocated a number this high.
  :EVICTED  The number is below the counter but absent from storage.
  :INVALID  HANDLE is not a handle at all -- an integer id from a version
            that numbered objects, say."
  (multiple-value-bind (generation number) (%parse-handle handle)
    (unless generation
      (return-from lookup-object (values nil nil :invalid)))
    (bt:with-lock-held ((object-registry-lock registry))
      (unless (equal generation (object-registry-generation registry))
        (return-from lookup-object (values nil nil :stale)))
      (when (>= number (object-registry-next-id registry))
        (return-from lookup-object (values nil nil :unissued)))
      (multiple-value-bind (object found-p)
          (gethash number (object-registry-storage registry))
        (if found-p
            (values object t nil)
            (values nil nil :evicted))))))

(defun %make-inspection-publisher (registry generation entries)
  "Return a one-shot function installing ENTRIES in reverse discovery order.
Only the original root can already be in the FIFO. Move it to the newest
position so a follow-up request can still use the continuation."
  (let ((pending t))
    (lambda ()
      (bt:with-lock-held ((object-registry-lock registry))
        (when pending
          (setf pending nil)
          (let ((batch (shiftf entries nil)))
            (when (or (null batch) (equal generation (object-registry-generation registry)))
              (loop for (number . object) in batch
                    do (if (gethash number (object-registry-storage registry))
                           (%refresh-entry registry number)
                           (%store-object registry number object)))
              t)))))))

(defun call-with-inspection-ids (function &key (root-id nil root-p) defer)
  "Call FUNCTION with a bounded id allocator for one response.
If ROOT-ID is supplied, pass the object it names as a second argument, or
return NIL and the lookup failure reason. The allocator reuses a handle
for shared objects and returns NIL when no new handle fits.

Reserve numbers while walking, then publish the whole response together.
No lock spans a user printer or accessor, and registrations they perform
cannot evict the handles about to be returned. With DEFER, return a
one-shot publisher as a second value for the caller to run after unwind.
The publisher returns NIL after a registry clear or on a repeated call."
  (let ((registry *object-registry*)
        (ids (make-hash-table :test #'eq))
        (entries nil)
        (generation nil)
        (root nil))
    (when root-p
      (multiple-value-bind (object found-p why) (lookup-object root-id registry)
        (unless found-p (return-from call-with-inspection-ids (values nil why)))
        (multiple-value-bind (token number) (%parse-handle root-id)
          (setf root object generation token (gethash object ids) root-id)
          (push (cons number object) entries))))
    (flet ((id-for (object)
             (or (gethash object ids)
                 (when (and (< (hash-table-count ids) +max-registry-size+)
                            (inspectable-p object))
                   (let ((number (bt:with-lock-held ((object-registry-lock registry))
                                   (unless generation (setf generation (%generation registry)))
                                   (prog1 (object-registry-next-id registry)
                                     (incf (object-registry-next-id registry))))))
                     (push (cons number object) entries)
                     (setf (gethash object ids) (%handle generation number)))))))
      (let ((result (if root-p (funcall function #'id-for root) (funcall function #'id-for))))
        (let ((publish (%make-inspection-publisher registry generation entries)))
          (cond (defer (values result publish))
                ((funcall publish) result)
                (t (error "The object registry was cleared during inspection."))))))))

(defun clear-registry (&optional (registry *object-registry*))
  "Remove all objects from REGISTRY, and start a new generation: every handle
it has handed out is stale from now on, rather than free to name an object
registered later under the same number."
  (bt:with-lock-held ((object-registry-lock registry))
    (clrhash (object-registry-storage registry))
    (fill (object-registry-history registry) nil)
    (setf (object-registry-head registry) 0
          (object-registry-count registry) 0
          ;; A new generation has no issued numbers. Lower numbers from the
          ;; previous one must not look like evictions in the new generation.
          (object-registry-next-id registry) 1
          (object-registry-generation registry) nil)
    t))

(defun registry-count (&optional (registry *object-registry*))
  "Return the number of objects currently in REGISTRY."
  (bt:with-lock-held ((object-registry-lock registry))
    (object-registry-count registry)))
