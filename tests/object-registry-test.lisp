;;;; tests/object-registry-test.lisp

(defpackage #:cl-mcp/tests/object-registry-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/object-registry
                #:inspectable-p
                #:register-object
                #:lookup-object
                #:call-with-inspection-ids
                #:clear-registry
                #:registry-count
                #:make-object-registry
                #:+max-registry-size+))

(in-package #:cl-mcp/tests/object-registry-test)

;;; Test inspectable-p predicate

(deftest inspectable-p-primitives
  (testing "primitives are not inspectable"
    (ok (not (inspectable-p 42)))
    (ok (not (inspectable-p 3.14)))
    (ok (not (inspectable-p "hello")))
    (ok (not (inspectable-p 'symbol)))
    (ok (not (inspectable-p :keyword)))
    (ok (not (inspectable-p #\a)))))

(deftest inspectable-p-non-primitives
  (testing "non-primitives are inspectable"
    (ok (inspectable-p '(1 2 3)))
    (ok (inspectable-p #(1 2 3)))
    (ok (inspectable-p (make-hash-table)))
    (ok (inspectable-p (lambda (x) x)))
    (ok (inspectable-p (cons 1 2)))))

;;; Test basic registry operations

(deftest register-and-lookup
  (testing "register and lookup basic objects"
    (let ((registry (make-object-registry)))
      (let* ((obj (list 1 2 3))
             (id (register-object obj registry)))
        (ok (stringp id))
        (ok (eq obj (lookup-object id registry)))))))

(deftest register-returns-nil-for-primitives
  (testing "register returns NIL for primitives"
    (let ((registry (make-object-registry)))
      (ok (null (register-object 42 registry)))
      (ok (null (register-object "string" registry)))
      (ok (null (register-object 'symbol registry)))
      (ok (null (register-object #\x registry))))))

(deftest lookup-nonexistent-returns-nil
  (testing "lookup nonexistent ID returns NIL"
    (let ((registry (make-object-registry)))
      (ok (null (lookup-object 999 registry))))))

(deftest lookup-distinguishes-unissued-and-malformed-ids
  (let* ((registry (make-object-registry))
         (first (register-object (list :first) registry))
         (prefix (subseq first 0 (1+ (position #\- first :from-end t))))
         (next (concatenate 'string prefix "2")))
    (flet ((reason (id) (nth-value 2 (lookup-object id registry))))
      (dolist (suffix '("0" "01" "+1" " 1" "1 " "1a" "1-2"))
        (ok (eq :invalid (reason (concatenate 'string prefix suffix))) suffix))
      (ok (eq :invalid (reason "o-abc-1")))
      (ok (eq :unissued (reason next)))
      (ok (eq :unissued (reason (concatenate 'string prefix "99999"))))
      (ok (eq :stale (nth-value 2 (lookup-object next (make-object-registry)))))
      (ok (= 1 (registry-count registry)))
      (ok (equal next (register-object (list :second) registry)))
      (ok (equal '(:second) (lookup-object next registry)))
      (ok (equal '(:first) (lookup-object first registry)))
      (clear-registry registry)
      (let* ((new (register-object (list :new) registry))
             (new-prefix (subseq new 0 (1+ (position #\- new :from-end t)))))
        (ok (eq :stale (reason first)))
        (ok (eq :unissued (reason (concatenate 'string new-prefix "2"))))))))

(deftest clear-registry-removes-all
  (testing "clear-registry removes all objects"
    (let ((registry (make-object-registry)))
      (register-object (list 1) registry)
      (register-object (list 2) registry)
      (register-object (list 3) registry)
      (ok (= 3 (registry-count registry)))
      (clear-registry registry)
      (ok (= 0 (registry-count registry))))))

(deftest registry-count-tracks-objects
  (testing "registry-count tracks object count"
    (let ((registry (make-object-registry)))
      (ok (= 0 (registry-count registry)))
      (register-object (list 1) registry)
      (ok (= 1 (registry-count registry)))
      (register-object (list 2) registry)
      (ok (= 2 (registry-count registry))))))

;;; Test FIFO eviction

(deftest fifo-eviction
  (testing "FIFO eviction when capacity exceeded"
    (let ((registry (make-object-registry)))
      ;; Register max objects
      (let ((first-id nil)
            (first-obj (list :first)))
        (setf first-id (register-object first-obj registry))
        ;; Fill to capacity
        (loop for i from 2 to +max-registry-size+
              do (register-object (list i) registry))
        (ok (= +max-registry-size+ (registry-count registry)))
        ;; First object should still be accessible
        (ok (eq first-obj (lookup-object first-id registry)))
        ;; Add one more - should evict the first
        (register-object (list :overflow) registry)
        (ok (= +max-registry-size+ (registry-count registry)))
        ;; First object should now be gone
        (ok (null (lookup-object first-id registry)))))))

(defun lookup-inspection-root (handle registry)
  "Open a root without adding children to its inspection."
  (let ((cl-mcp/src/object-registry:*object-registry* registry))
    (call-with-inspection-ids (lambda (id-for root) (declare (ignore id-for)) root)
                              :root-id handle)))

(deftest inspection-refresh-preserves-the-other-entries-order
  (let* ((registry (make-object-registry))
         ;; Wrap the ring before moving a root across its end.
         (ids (loop for i below (+ 2 +max-registry-size+)
                    collect (register-object (list i) registry)))
         (oldest (third ids))
         (root (fourth ids)))
    (ok (equal '(3) (lookup-inspection-root root registry)))
    (ok (equal '(2) (lookup-object oldest registry)) "ordinary lookups leave the queue alone")
    (register-object (list :next) registry)
    (ok (eq :evicted (nth-value 1 (lookup-inspection-root oldest registry))))
    (register-object (list :another) registry)
    (ok (not (lookup-object (fifth ids) registry)))
    (ok (equal '(3) (lookup-object root registry)))
    (ok (= +max-registry-size+ (registry-count registry)))
    (clear-registry registry)
    (ok (eq :stale (nth-value 1 (lookup-inspection-root root registry))))))

(deftest a-cleared-registry-rejects-pending-inspection-ids
  (let* ((cl-mcp/src/object-registry:*object-registry* (make-object-registry))
         (id (register-object (list :old)))
         (child nil))
    (ok (handler-case
            (call-with-inspection-ids
             (lambda (id-for root)
               (declare (ignore root))
               (setf child (funcall id-for (list :pending)))
               (clear-registry)
               (register-object (list :new))
               nil)
             :root-id id)
          (error () t)))
    (ok (= 1 (registry-count)))
    (ok (eq :stale (nth-value 2 (lookup-object id))))
    (ok (eq :stale (nth-value 2 (lookup-object child))))))

(deftest a-deferred-inspection-cannot-restore-an-evicted-id
  (let ((cl-mcp/src/object-registry:*object-registry* (make-object-registry)))
    (multiple-value-bind (id publish)
        (call-with-inspection-ids (lambda (id-for) (funcall id-for (list :first))) :defer t)
      (ok (funcall publish))
      (ok (equal (lookup-object id) '(:first)))
      (loop repeat +max-registry-size+ do (register-object (list :other)))
      (ok (eq :evicted (nth-value 2 (lookup-object id))))
      (ok (not (funcall publish)))
      (ok (eq :evicted (nth-value 2 (lookup-object id)))))))

;;; Test ID uniqueness

(deftest ids-are-unique
  (testing "each registration gets unique ID"
    (let ((registry (make-object-registry))
          (ids '()))
      (dotimes (i 100)
        (push (register-object (list i) registry) ids))
      ;; All IDs should be unique
      (ok (= 100 (length (remove-duplicates ids :test #'equal)))))))

(deftest a-handle-names-its-generation
  ;; A worker that is replaced starts a fresh image, whose registry numbers
  ;; its objects from 1 again.  A handle the old image issued must be
  ;; refused there, never resolved to whatever the new one holds under the
  ;; same number.
  (testing "a handle from another image is stale, not another object"
    (let* ((old (make-object-registry))
           (new (make-object-registry))
           (handle (register-object (list :old) old))
           (other (list :new)))
      (register-object other new)
      (multiple-value-bind (object found-p why) (lookup-object handle new)
        (ok (null object))
        (ok (not found-p))
        (ok (eq :stale why)))
      (ok (eq :stale (nth-value 2 (lookup-object handle new)))
          "and asking again does not change the answer")))
  (testing "clearing a registry makes every handle it issued stale"
    (let* ((registry (make-object-registry))
           (handle (register-object (list :before) registry)))
      (clear-registry registry)
      (register-object (list :after) registry)
      (ok (eq :stale (nth-value 2 (lookup-object handle registry))))
      (ok (null (lookup-object handle registry)))))
  (testing "a handle of this generation whose object was evicted says so"
    (let* ((registry (make-object-registry))
           (handle (register-object (list :first) registry)))
      (dotimes (i +max-registry-size+)
        (register-object (list i) registry))
      (ok (eq :evicted (nth-value 2 (lookup-object handle registry))))))
  (testing "an integer, or a string of the wrong shape, is not a handle"
    (let ((registry (make-object-registry)))
      (register-object (list :x) registry)
      (dolist (bogus (list 1 "1" "o-" "o-abc" "o--1" "o-abc-0" "o-abc-x" nil))
        (ok (eq :invalid (nth-value 2 (lookup-object bogus registry)))
            (format nil "~S is refused as invalid" bogus)))))
  (testing "a handle this generation issued is found"
    (let* ((registry (make-object-registry))
           (object (list :here))
           (handle (register-object object registry)))
      (multiple-value-bind (found found-p why) (lookup-object handle registry)
        (ok (eq object found))
        (ok found-p)
        (ok (null why))))))
