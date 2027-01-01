;;;; tests/inspect-test.lisp

(defpackage #:cl-mcp/tests/inspect-test
  (:use #:cl)
  (:import-from #:rove
                #:deftest #:testing #:ok)
  (:import-from #:cl-mcp/src/object-registry
                #:register-object
                #:lookup-object
                #:inspectable-p
                #:registry-count
                #:+max-registry-size+
                #:*object-registry*
                #:make-object-registry)
  (:import-from #:cl-mcp/src/inspect
                #:inspect-object-by-id
                #:generate-result-preview)
  (:import-from #:cl-mcp/src/tools/response-builders
                #:build-eval-response #:build-inspect-response)
  (:import-from #:cl-mcp/specs/spec-response-fixtures
                #:response-json #:parse-response #:json-at #:json-array-p
                #:json-true-p #:json-false-p #:json-text)
  (:import-from #:cl-mcp/src/repl) ; Register repl-eval when running this suite alone.
  (:import-from #:cl-mcp/src/tools/registry
                #:get-tool-handler)
  (:import-from #:cl-mcp/src/state
                #:make-state)
  (:import-from #:cl-mcp/src/proxy
                #:*use-worker-pool*))

(in-package #:cl-mcp/tests/inspect-test)

;;; Helper to get hash-table value
(defun ht-get (ht key)
  (gethash key ht))

;;; Test class for CLOS inspection
(defclass test-person ()
  ((name :initarg :name :accessor person-name)
   (age :initarg :age :accessor person-age)
   (unbound-slot)))

;;; Test structure for structure inspection
(defstruct test-point
  x y)

;;; A generic function and a SETF generic function for the clos-describe hint
(defgeneric inspect-test-describe (object)
  (:method ((object test-person)) (person-name object)))

(defgeneric (setf inspect-test-label) (value object))

;;; Setup/teardown
(defun with-fresh-registry (thunk)
  (let ((*object-registry* (make-object-registry)))
    (funcall thunk)))

(defun inspection-grid (rows columns)
  "Make ROWS vectors of COLUMNS distinct conses for inspection."
  (coerce (loop for i below rows
                collect (coerce (loop for j below columns collect (list i j)) 'vector))
          'vector))

(defun valid-tree-ids-p (node object)
  "Check every advertised handle against the corresponding vector or list in OBJECT."
  (let ((id (or (gethash "id" node) (gethash "ref_id" node))))
    (if (inspectable-p object)
        (and id (eq object (lookup-object id))
             (loop for child in (gethash "elements" node)
                   for i from 0 always (valid-tree-ids-p child (elt object i))))
        (null id))))

(defun follow-continuation (result)
  "Use the advertised arguments as a client would, through the inline tool."
  (let ((*use-worker-pool* nil)
        (args (gethash "continuation" (gethash "meta" result))))
    (when args
      (gethash "result" (funcall (get-tool-handler "inspect-object") (make-state) 1 args)))))

(deftest inspect-id-budget-spans-the-whole-tree
  (dolist (rows '(19 20 50))
    (let* ((*object-registry* (make-object-registry))
           (grid (inspection-grid rows 50))
           (id (register-object grid))
           (result (inspect-object-by-id id :max-depth 2))
           (meta (gethash "meta" result))
           (elements (gethash "elements" result)))
      (ok (equal id (gethash "id" result)))
      (ok (valid-tree-ids-p result grid) "every id names the object shown")
      (ok (<= (registry-count) +max-registry-size+))
      (cond ((= rows 19)
             (ok (= (length elements) rows))
             (ok (every (lambda (row) (= 50 (length (gethash "elements" row)))) elements))
             (ok (not (gethash "truncated" meta))))
            (t
             (ok (gethash "truncated" meta))
             (ok (search "inspect-object" (cl-mcp/src/inspect:format-inspect-elements result)))
             (let ((page (follow-continuation result)))
               (ok page "continuation leads to the remaining rows")
               (when page
                 (let* ((last-row (car (last (gethash "elements" page))))
                        (row-id (gethash "id" last-row)))
                   (ok (eq (lookup-object row-id) (aref grid (1- rows))))
                   (ok (valid-tree-ids-p (inspect-object-by-id row-id)
                                         (aref grid (1- rows))))))))))))

(deftest result-preview-respects-the-same-id-budget
  (let ((*object-registry* (make-object-registry)))
    (labels ((tree (depth)
               (if (zerop depth)
                   (list :leaf)
                   (coerce (loop repeat 8 collect (tree (1- depth))) 'vector))))
      (let* ((root (tree 4))
             (response (cl-mcp/src/tools/response-builders:build-eval-response
                        "tree" root "" "" nil :include-result-preview t :preview-max-depth 4))
             (preview (gethash "result_preview" response))
             (id (gethash "result_object_id" response)))
        (ok (equal id (gethash "id" preview)))
        (ok (eq root (lookup-object id)))
        (ok (valid-tree-ids-p preview root))
        (ok (gethash "truncated" (gethash "meta" preview)))
        (ok (search "inspect-object" (gethash "text" (aref (gethash "content" response) 0))))
        (ok (follow-continuation preview))))))

(deftest unretained-results-leave-the-registry-untouched
  (let ((*object-registry* (make-object-registry))
        (*use-worker-pool* nil)
        (handler (get-tool-handler "repl-eval")))
    (flet ((evaluate (preview)
             (let ((args (make-hash-table :test 'equal)))
               (setf (gethash "code" args) "(list (list 1 2) (list 3 4))"
                     (gethash "retain_result" args) nil
                     (gethash "include_result_preview" args) preview
                     (gethash "preview_max_depth" args) 3
                     (gethash "preview_max_elements" args) 1)
               (gethash "result" (funcall handler (make-state) 1 args)))))
      (dolist (preview '(t nil))
        (let* ((report (evaluate preview))
               (text (gethash "text" (aref (gethash "content" report) 0))))
          (ok (equal "((1 2) (3 4))" text))
          (ok (not (nth-value 1 (gethash "result_object_id" report))))
          (ok (not (nth-value 1 (gethash "result_preview" report))))
          (ok (zerop (registry-count)) "no root or nested handles were allocated")))
      (let* ((first (list :keep))
             (id (register-object first)))
        (loop repeat (1- +max-registry-size+) do (register-object (list :other)))
        (evaluate t)
        (ok (eq first (lookup-object id)) "no eviction from a full registry")
        (ok (equal "list" (gethash "kind" (inspect-object-by-id id))))))))

(deftest preview-continuation-survives-clipped-result-text
  (let* ((*object-registry* (make-object-registry))
         (root (aref (inspection-grid 1 +max-registry-size+) 0))
         (printed (make-string 600 :initial-element #\a)))
    (flet ((render (limit)
             (let* ((reply (cl-mcp/src/tools/response-builders:build-eval-response
                            printed root "" "" nil :max-output-length limit
                            :include-result-preview t :preview-max-elements (length root)))
                    (text (gethash "text" (aref (gethash "content" reply) 0))))
               (values text (gethash "result_object_id" reply)))))
      (multiple-value-bind (text id) (render 300)
        (ok (search (format nil "[object-id: ~A]" id) text))
        (ok (search "inspect-object" text))
        (ok (search "offset=999" text))
        (ok (search "...(truncated)" text))
        (ok (<= (length text) (+ 300 (length "...(truncated)")))))
      (ok (equal "...(truncated)" (render 0))))))

(deftest inspect-retains-an-old-root-across-repeated-reads
  (let* ((*object-registry* (make-object-registry))
         (root (aref (inspection-grid 1 50) 0))
         (id (register-object root)))
    (loop repeat (1- +max-registry-size+) do (register-object (list :filler)))
    (ok (loop repeat 25
              for result = (inspect-object-by-id id)
              always (and (equal id (gethash "id" result))
                          (= 50 (length (gethash "elements" result)))
                          (valid-tree-ids-p result root)
                          (= +max-registry-size+ (registry-count)))))))

(deftest continuation-survives-intervening-registrations
  (dolist (preview-p '(nil t))
    (let* ((*object-registry* (make-object-registry))
           (grid (inspection-grid 50 50))
           (result (if preview-p
                       (generate-result-preview grid :max-depth 2 :max-elements 50)
                       (inspect-object-by-id (register-object grid) :max-depth 2)))
           (row-id (gethash "id" (first (gethash "elements" result)))))
      (register-object (list 1 2 3))
      (ok (valid-tree-ids-p (inspect-object-by-id row-id) (aref grid 0)))
      (let ((next (follow-continuation result)))
        (ok (equal (gethash "id" result) (gethash "id" next)))
        (ok (= 31 (length (gethash "elements" next))))))))

(defclass registering-printer () ())

(defmethod print-object ((object registering-printer) stream)
  ;; User code can touch the same registry while a summary is printed.
  (register-object (list :other))
  (write-string "#<registering-printer>" stream))

(deftest inspection-ids-survive-registration-by-a-printer
  (let* ((*object-registry* (make-object-registry))
         (root (coerce (loop repeat (1- +max-registry-size+)
                             collect (make-instance 'registering-printer))
                       'vector))
         (result (inspect-object-by-id (register-object root) :max-elements (length root))))
    (ok (valid-tree-ids-p result root))
    (ok (= +max-registry-size+ (registry-count)))))

(deftest inspect-at-capacity-reuses-shared-and-circular-ids
  (let* ((*object-registry* (make-object-registry))
         (capacity +max-registry-size+)
         (root (aref (inspection-grid 1 (+ capacity 3)) 0))
         (id (register-object root)))
    ;; With all ids in use, these three rows need no new id. The next one does.
    (setf (aref root (1- capacity)) (aref root 0)
          (aref root capacity) root
          (aref root (1+ capacity)) 42)
    (let* ((result (inspect-object-by-id id :max-elements (length root)))
           (elements (gethash "elements" result)))
      (ok (valid-tree-ids-p result root))
      (ok (= (+ capacity 2) (length elements)))
      (ok (equal (gethash "id" (first elements)) (gethash "id" (nth (1- capacity) elements))))
      (ok (equal id (gethash "ref_id" (nth capacity elements))))
      (let ((page (follow-continuation result)))
        (ok page)
        (when page
          (ok (= 1 (length (gethash "elements" page))))
          (ok (eq (aref root (+ capacity 2))
                  (lookup-object (gethash "id" (first (gethash "elements" page)))))))))))

(deftest inspect-continuation-covers-a-wide-root
  (let* ((*object-registry* (make-object-registry))
         (size (+ 2 (* 2 +max-registry-size+)))
         (root (aref (inspection-grid 1 size) 0))
         (id (register-object root))
         (index 0))
    (loop for page = (inspect-object-by-id id :max-elements size)
            then (follow-continuation page)
          while page
          repeat 3
          do (ok (eq root (lookup-object id)))
             (ok (loop for row in (gethash "elements" page)
                       always (and (< index size)
                                   (eq (lookup-object (gethash "id" row))
                                       (aref root index))
                                   (incf index))))
             (when (plusp (gethash "offset" (gethash "meta" page) 0))
               (ok (search (format nil "[~D]" (gethash "offset" (gethash "meta" page)))
                           (cl-mcp/src/inspect:format-inspect-elements page)))))
    (ok (= size index) "no skipped or repeated child and no fallback to the default width")))

(deftest inspect-continuation-keeps-hash-pairs-together
  (let ((*object-registry* (make-object-registry))
        (table (make-hash-table))
        (size (1+ (floor +max-registry-size+ 2)))
        (seen (make-hash-table)))
    (dotimes (i size)
      (setf (gethash (list i) table) (list :value i)))
    (loop for page = (inspect-object-by-id (register-object table) :max-elements size)
            then (follow-continuation page)
          while page
          repeat 2
          do (ok (loop for pair in (gethash "entries" page)
                       for key = (lookup-object (gethash "id" (gethash "key" pair)))
                       for value = (lookup-object (gethash "id" (gethash "value" pair)))
                       always (and key value (eq (gethash key table) value)
                                   (not (gethash key seen)) (setf (gethash key seen) t)))))
    (ok (= size (hash-table-count seen)))))

(deftest inspect-offset-applies-only-to-the-root
  (let ((*object-registry* (make-object-registry)))
    (flet ((page (object)
             (inspect-object-by-id (register-object object) :offset 1 :max-depth 2)))
      (let* ((result (page (list :skip (list :first :second))))
             (child (first (gethash "elements" result))))
        (ok (equal "FIRST" (gethash "value" (first (gethash "elements" child))))))
      (ok (equal "Y" (gethash "name" (first (gethash "slots" (page (make-test-point)))))))
      (let ((result (page (make-instance 'test-person :name "A" :age 20))))
        (ok (equal "AGE" (gethash "name" (first (gethash "slots" result))))))
      (ok (gethash "error" (inspect-object-by-id (register-object (list 1)) :offset -1))))))

(deftest continuation-metadata-describes-the-whole-object
  (let ((*object-registry* (make-object-registry)))
    (dolist (instance (list (make-test-point :x 1 :y 2)
                            (make-instance 'test-person :name "Alice" :age 20)))
      (let* ((id (register-object instance))
             (slots (gethash "slots" (inspect-object-by-id id)))
             (page (inspect-object-by-id id :offset 1)))
        (ok (= (length slots) (gethash "slot_count" (gethash "meta" page))))
        (ok (= (1- (length slots)) (length (gethash "slots" page))))))
    (let* ((count (1- +max-registry-size+))
           (tail (vector 42))
           (object (nconc (loop repeat count collect (list :element)) tail))
           (result (inspect-object-by-id (register-object object) :max-elements count))
           (next (follow-continuation result))
           (row (first (gethash "elements" next))))
      (ok (equal count (gethash "length" (gethash "meta" result))))
      (ok (equal count (gethash "length" (gethash "meta" next))))
      (ok (eq tail (lookup-object (gethash "id" (gethash "value" row))))))))

(deftest format-inspect-elements-expands-an-already-expanded-child
  (testing "raising max-depth shows more text, not only more JSON"
    ;; The nested hash table carries its own "entries" for the formatter to show.
    (with-fresh-registry
     (lambda ()
       (let ((outer (make-hash-table :test #'equal))
             (inner (make-hash-table :test #'equal)))
         (setf (gethash "answer" inner) 42)
         (setf (gethash "inner" outer) inner)
         (let ((shallow (cl-mcp/src/inspect:format-inspect-elements
                         (generate-result-preview outer :max-depth 1)))
               (deep (cl-mcp/src/inspect:format-inspect-elements
                      (generate-result-preview outer :max-depth 3))))
           (ok (search "\"inner\" =>" shallow)
               "the outer entry is listed at either depth")
           (ok (not (search "\"answer\" =>" shallow))
               "at depth 1 the child was never expanded, so nothing to write")
           (ok (search "\"inner\" =>" deep))
           (ok (search "\"answer\" =>" deep)
               "at depth 3 the child's own entries are written out")
           (ok (search "42" deep) "with their values")))))))

;;; Test error handling

(deftest inspect-nonexistent-id
  (testing "inspect nonexistent ID returns error"
    (with-fresh-registry
     (lambda ()
       (let ((result (inspect-object-by-id 99999)))
         (ok (ht-get result "error"))
         (ok (string= "INVALID_OBJECT_ID" (ht-get result "code"))
             "an integer is not an id at all"))))))

(deftest inspect-serious-condition-returns-error
  (testing "inspect-object-by-id returns error on serious-condition instead of crashing"
    (with-fresh-registry
     (lambda ()
       ;; Register a valid object, then corrupt the registry entry
       ;; by replacing it with a freed/invalid pointer simulation.
       ;; We test that the handler-case around %inspect-object-impl catches
       ;; serious-condition. Since we can't easily trigger a real memory fault,
       ;; we test via a type that causes an error during inspection.
       (let* ((obj (make-array 3 :element-type '(unsigned-byte 8)
                                 :initial-contents '(1 2 3)))
              (id (register-object obj)))
         ;; First, verify it works normally
         (let ((result (inspect-object-by-id id)))
           (ok (string= "array" (ht-get result "kind"))
               "normal inspection should work"))
         ;; Now register a problematic object - a condition object
         ;; whose inspection may trigger nested errors
         (let ((bad-id (register-object
                        (make-condition 'simple-error
                                        :format-control "test"))))
           (let ((result (inspect-object-by-id bad-id)))
             ;; Should return a result, not crash
             (ok (hash-table-p result)
                 "should return hash-table even for problematic objects"))))))))

;;; Test list inspection

(deftest inspect-simple-list
  (testing "inspect simple list"
    (with-fresh-registry
     (lambda ()
       (let* ((obj '(1 2 3))
              (id (register-object obj))
              (result (inspect-object-by-id id)))
         (ok (string= "list" (ht-get result "kind")))
         (ok (equal id (ht-get result "id")))
         (ok (= 3 (length (ht-get result "elements")))))))))

(deftest inspect-list-with-nested-objects
  (testing "inspect list with nested objects creates refs"
    (with-fresh-registry
     (lambda ()
       (let* ((inner (list :inner))
              (obj (list 1 inner 3))
              (id (register-object obj))
              (result (inspect-object-by-id id :max-depth 1)))
         (ok (string= "list" (ht-get result "kind")))
         ;; First and third elements are primitives
         (let ((elems (ht-get result "elements")))
           (ok (= 1 (ht-get (first elems) "value")))
           ;; Second element should be an object-ref
           (ok (string= "object-ref" (ht-get (second elems) "kind")))))))))

(deftest inspect-keeps-object-ids-when-max-depth-expands
  (testing "raising max-depth does not cost you the ids you drill with"
    ;; At depth 1 the nested value is an object reference. Deeper previews
    ;; expand it in place and must also carry its object id.
    (with-fresh-registry
     (lambda ()
       (let* ((inner (list :inner 1 2))
              (obj (list inner))
              (id (register-object obj)))
         (dolist (depth '(1 2 3))
           (let* ((result (inspect-object-by-id id :max-depth depth))
                  (first-element (first (ht-get result "elements"))))
             (ok (ht-get first-element "id")
                 (format nil "the nested value carries an id at max-depth ~D"
                         depth))
             (ok (stringp (ht-get first-element "id"))
                 "and it is a handle usable as an inspect-object argument"))))))))

(deftest inspect-renders-a-handle-for-a-circular-reference
  (testing "a circular element still shows an id in the rendered text"
    ;; A circular-ref carries its handle under "ref_id", not "id", so the text
    ;; renderer printed nothing for it.  That was invisible while no sibling
    ;; had a marker either; once every other nested value gained one, the
    ;; cycle became the single element an agent could not drill into.
    (with-fresh-registry
     (lambda ()
       (let* ((root (list :a nil (list :c 1)))
              (id (register-object root)))
         (setf (second root) root)
         (dolist (depth '(1 2 3))
           (let ((text (cl-mcp/src/inspect:format-inspect-elements
                        (inspect-object-by-id id :max-depth depth))))
             (ok (search "<circular to" text)
                 (format nil "the cycle is still reported at max-depth ~D"
                         depth))
             (ok (search (format nil "[object-id: ~D]" id) text)
                 "and carries a handle pointing back at the root"))))))))

(deftest inspect-list-truncation
  (testing "inspect list respects max_elements"
    (with-fresh-registry
     (lambda ()
       (let* ((obj (loop for i from 1 to 100 collect i))
              (id (register-object obj))
              (result (inspect-object-by-id id :max-elements 10)))
         (ok (string= "list" (ht-get result "kind")))
         (ok (= 10 (length (ht-get result "elements"))))
         (let ((meta (ht-get result "meta")))
           (ok (ht-get meta "truncated"))))))))

;;; Test vector inspection

(deftest inspect-vector
  (testing "inspect vector"
    (with-fresh-registry
     (lambda ()
       (let* ((obj #(a b c))
              (id (register-object obj))
              (result (inspect-object-by-id id)))
         (ok (string= "array" (ht-get result "kind")))
         (ok (equal '(3) (ht-get result "dimensions")))
         (ok (= 3 (length (ht-get result "elements")))))))))

;;; Test hash-table inspection

(deftest inspect-hash-table
  (testing "inspect hash-table"
    (with-fresh-registry
     (lambda ()
       (let ((obj (make-hash-table :test 'equal)))
         (setf (gethash "key1" obj) "value1")
         (setf (gethash "key2" obj) 42)
         (let* ((id (register-object obj))
                (result (inspect-object-by-id id)))
           (ok (string= "hash-table" (ht-get result "kind")))
           (ok (string= "EQUAL" (ht-get result "test")))
           (ok (= 2 (length (ht-get result "entries"))))))))))

;;; Test function inspection

(deftest inspect-function
  (testing "inspect function"
    (with-fresh-registry
     (lambda ()
       (let* ((obj (lambda (x y) (+ x y)))
              (id (register-object obj))
              (result (inspect-object-by-id id)))
         (ok (string= "function" (ht-get result "kind"))))))))

(deftest inspect-named-function
  (testing "inspect named function shows name"
    (with-fresh-registry
     (lambda ()
       (let* ((id (register-object #'car))
              (result (inspect-object-by-id id)))
         (ok (string= "function" (ht-get result "kind")))
         (ok (ht-get result "name")))))))

;;; Test CLOS instance inspection

#+sbcl
(deftest inspect-clos-instance
  (testing "inspect CLOS instance"
    (with-fresh-registry
     (lambda ()
       (let* ((obj (make-instance 'test-person :name "Alice" :age 30))
              (id (register-object obj))
              (result (inspect-object-by-id id)))
         (ok (string= "instance" (ht-get result "kind")))
         (ok (string= "TEST-PERSON" (ht-get result "class")))
         (let ((slots (ht-get result "slots")))
           (ok (>= (length slots) 2))))))))

#+sbcl
(deftest inspect-clos-unbound-slot
  (testing "inspect CLOS instance with unbound slot"
    (with-fresh-registry
     (lambda ()
       (let* ((obj (make-instance 'test-person :name "Bob" :age 25))
              (id (register-object obj))
              (result (inspect-object-by-id id)))
         ;; Find the unbound-slot
         (let ((unbound-slot (find-if (lambda (s)
                                        (string= "UNBOUND-SLOT" (ht-get s "name")))
                                      (ht-get result "slots"))))
           (when unbound-slot
             (ok (string= "unbound" (ht-get (ht-get unbound-slot "value") "kind"))))))))))

#+sbcl
(deftest inspect-distinguishes-an-unbound-slot-from-the-keyword
  (with-fresh-registry
   (lambda ()
     (let* ((*print-case* :upcase)
            (obj (make-instance 'test-person :name :unbound))
            (inspection (inspect-object-by-id (register-object obj)))
            (slots (gethash "slots" inspection))
            (text (cl-mcp/src/inspect:format-inspect-elements inspection)))
       (flet ((slot-repr (name)
                (gethash "value" (find name slots :test #'string=
                                       :key (lambda (slot) (gethash "name" slot))))))
         (let ((bound (slot-repr "NAME"))
               (unset (slot-repr "UNBOUND-SLOT")))
           (ok (equal "SYMBOL" (gethash "type" bound)))
           (ok (equal "KEYWORD" (gethash "package" bound)))
           (ok (equal "UNBOUND" (gethash "value" bound)))
           (ok (equal "unbound" (gethash "kind" unset)))
           (ok (search "NAME: :UNBOUND" text))
           (ok (search "UNBOUND-SLOT: #<unbound-slot>" text))))))))

;;; Test structure inspection

#+sbcl
(deftest inspect-structure
  (testing "inspect structure"
    (with-fresh-registry
     (lambda ()
       (let* ((obj (make-test-point :x 10 :y 20))
              (id (register-object obj))
              (result (inspect-object-by-id id)))
         (ok (string= "structure" (ht-get result "kind")))
         (ok (string= "TEST-POINT" (ht-get result "class"))))))))

#+sbcl
(deftest inspect-structure-slot-containing-unbound-keyword
  (with-fresh-registry
   (lambda ()
     (let* ((*print-case* :upcase)
            (point (make-test-point :x :unbound :y 42))
            (inspection (inspect-object-by-id (register-object point)))
            (slot (find "X" (gethash "slots" inspection) :test #'string=
                        :key (lambda (slot) (gethash "name" slot))))
            (value (and slot (gethash "value" slot))))
       (ok (and value (equal "KEYWORD" (gethash "package" value))))
       (ok (and value (equal "UNBOUND" (gethash "value" value))))
       (ok (search "X: :UNBOUND" (cl-mcp/src/inspect:format-inspect-elements inspection)))))))

(defstruct accessor-values
  first middle last)

(deftest structure-accessors-contribute-their-primary-value
  (let* ((*object-registry* (make-object-registry))
         (id (register-object (make-accessor-values :first 1 :last 3)))
         (original (symbol-function 'accessor-values-middle)))
    (unwind-protect
         (dolist (values '((2 :extra) ()))
           (setf (symbol-function 'accessor-values-middle)
                 (lambda (object) (declare (ignore object)) (values-list values)))
           (let ((slots (gethash "slots" (inspect-object-by-id id))))
             (ok (= 3 (length slots)))
             (when (= 3 (length slots))
               (ok (equal (if values 2 "NIL")
                          (gethash "value" (gethash "value" (second slots)))))
               (ok (= 3 (gethash "value" (gethash "value" (third slots))))))))
      (setf (symbol-function 'accessor-values-middle) original))))

;;; Test circular reference detection

(defun inspection-responses (object limit)
  "Read back both JSON responses, keeping false, null and empty arrays distinct."
  (let* ((*object-registry* (make-object-registry))
         (reply (build-eval-response "value" object "" "" nil
                                     :include-result-preview t :preview-max-elements limit))
         (evaluation (parse-response (response-json reply)))
         (id (json-at evaluation "result_object_id"))
         (inspection (inspect-object-by-id id :max-elements limit)))
    (list (json-at evaluation "result_preview")
          (parse-response (response-json (build-inspect-response inspection))))))

(defun check-list-responses (object size limit &key cycle-start dotted)
  "Check both views of SIZE conses. A repeat at the limit is already known."
  (let ((clipped (< limit size)))
    (dolist (node (inspection-responses object limit))
      (let ((meta (json-at node "meta"))
            (rows (json-at node "elements")))
        (ok (json-array-p rows))
        (ok (eql (cond (clipped limit) (dotted (1+ size)) (t size)) (length rows)))
        (ok (if clipped
                (json-true-p (json-at meta "truncated"))
                (json-false-p (json-at meta "truncated"))))
        (ok (equal (cond (clipped (format nil ">~D" limit))
                         (cycle-start "circular")
                         (t size))
                   (json-at meta "length")))
        (if (and cycle-start (not clipped))
            (progn
              (ok (eql cycle-start (json-at meta "cycle_start")))
              (ok (eql (- size cycle-start) (json-at meta "cycle_length"))))
            (progn
              (ok (not (nth-value 1 (json-at meta "cycle_start"))))
              (ok (not (nth-value 1 (json-at meta "cycle_length"))))))
        (when (and dotted (not clipped))
          (ok (equal "dotted-tail" (json-at (aref rows size) "kind")))
          (ok (eql 43 (json-at (aref rows size) "value" "value"))))))))

(deftest list-termination-in-both-responses
  (let ((one (list 41))
        (two (list 41 42))
        (three (list 41 42 43)))
    (setf (cdr one) one (cddr two) two (cdddr three) (cdr three))
    (dolist (limit '(0 1 2 50))
      (check-list-responses (list 41 42) 2 limit)
      (check-list-responses (list* 41 42 43) 2 limit :dotted t)
      (check-list-responses one 1 limit :cycle-start 0)
      (check-list-responses two 2 limit :cycle-start 0)
      (check-list-responses three 3 limit :cycle-start 1))))

(deftest cycle-indices-are-absolute-across-pages
  (let* ((*object-registry* (make-object-registry))
         (list (list 41 42 43))
         (id (register-object list)))
    (setf (cdddr list) (cdr list))
    (dolist (offset '(1 2 99))
      (let* ((page (inspect-object-by-id id :offset offset :max-elements 2))
             (text (cl-mcp/src/inspect:format-inspect-elements page)))
        (ok (eql 1 (json-at page "meta" "cycle_start")))
        (ok (eql 2 (json-at page "meta" "cycle_length")))
        (ok (eql (max 0 (- 3 offset)) (length (json-at page "elements"))))
        (ok (search "CDR of [2] points to [1]" text))
        (ok (not (search "truncated" text)))))))

(deftest vector-capacity-and-active-length-in-both-responses
  (dolist (pointer '(0 2 9 nil))
    (let* ((vector (make-array 9 :initial-element :unused :fill-pointer pointer))
           (active (length vector)))
      (fill vector 42)
      (dolist (limit '(0 1 50))
        (destructuring-bind (preview inspection) (inspection-responses vector limit)
          (dolist (node (list preview inspection))
            (let ((rows (json-at node "elements"))
                  (meta (json-at node "meta")))
              (ok (equalp #(9) (json-at node "dimensions")))
              (ok (eql 9 (json-at meta "total_elements")))
              (ok (eql pointer (json-at meta "active_length")))
              (ok (if (< limit active)
                      (json-true-p (json-at meta "truncated"))
                      (json-false-p (json-at meta "truncated"))))
              (ok (json-array-p rows))
              (ok (eql (min active limit) (length rows)))
              (ok (every (lambda (row) (eql 42 (json-at row "value"))) rows))))
          (let ((text (json-text inspection)))
            (when pointer
              (ok (search (format nil "Active length ~D, capacity 9" pointer) text)))
            (ok (not (search "UNUSED" text :test #'char-equal)))
            (ok (eq (< limit active) (not (null (search "truncated" text)))))))))))

(deftest array-storage-and-page-boundaries
  (dolist (node (inspection-responses (make-array nil :initial-element 42) 1))
    (ok (equalp #() (json-at node "dimensions")))
    (ok (eql 1 (json-at node "meta" "total_elements")))
    (ok (eql 42 (json-at (aref (json-at node "elements") 0) "value"))))
  (let* ((*object-registry* (make-object-registry))
         (vector (make-array 9 :fill-pointer 2 :initial-element :unused))
         (id (register-object vector)))
    (fill vector 42)
    (dolist (offset '(1 2 8))
      (let* ((raw (inspect-object-by-id id :offset offset :max-elements 1))
             (page (parse-response (response-json (build-inspect-response raw)))))
        (ok (eql 2 (json-at page "meta" "active_length")))
        (ok (json-false-p (json-at page "meta" "truncated")))
        (ok (json-array-p (json-at page "elements")))
        (ok (eql (if (= offset 1) 1 0) (length (json-at page "elements"))))
        (ok (not (search "UNUSED" (json-text page) :test #'char-equal)))))))

(deftest inspection-json-keeps-lisp-booleans-and-empty-lists
  (let* ((*object-registry* (make-object-registry))
         (empty (make-array 9 :fill-pointer 0))
         (table (make-hash-table))
         (obj (list (make-test-point :x table) (cons 1 empty))))
    (setf (gethash :a table) (make-array 0))
    (let* ((raw (inspect-object-by-id (register-object obj) :max-depth 5))
           (response (build-inspect-response raw))
           (json (parse-response (response-json response)))
           (children (json-at json "elements"))
           (slot (aref (json-at (aref children 0) "slots") 0))
           (entry (aref (json-at slot "value" "entries") 0))
           (tail (aref (json-at (aref children 1) "elements") 1)))
      (ok (json-false-p (json-at json "meta" "truncated")))
      (dolist (node (list (json-at entry "value") (json-at tail "value")))
        (ok (json-false-p (json-at node "meta" "truncated")))
        (ok (equalp #() (json-at node "elements"))))
      (ok (equal '(nil t) (multiple-value-list (json-at raw "meta" "truncated"))))
      (let ((array (json-at (second (json-at (second (json-at raw "elements")) "elements"))
                            "value")))
        (ok (equal '(nil t) (multiple-value-list (json-at array "elements"))))
        (ok (equal '(nil t) (multiple-value-list (json-at array "meta" "truncated"))))))))

(deftest child-references-are-independent-of-tail-cycles
  (let* ((child (list 42))
         (shared (list child child))
         (self (list nil)))
    (setf (car self) self)
    (dolist (limit '(0 1 50))
      (dolist (node (inspection-responses shared limit))
        (let ((rows (json-at node "elements")))
          (ok (json-array-p rows))
          (ok (not (json-at node "meta" "cycle_start")))
          (ok (every (lambda (row) (equal "object-ref" (json-at row "kind"))) rows))
          (when (> limit 1)
            (ok (stringp (json-at (aref rows 0) "id")))
            (ok (equal (json-at (aref rows 0) "id") (json-at (aref rows 1) "id"))))))
      (dolist (node (inspection-responses self limit))
        (ok (not (json-at node "meta" "cycle_start")))
        (when (plusp limit)
          (let ((row (aref (json-at node "elements") 0)))
            (ok (equal "circular-ref" (json-at row "kind")))
            (ok (equal (json-at node "id") (json-at row "ref_id")))))))))

(deftest inspect-circular-reference
  (with-fresh-registry
   (lambda ()
     (let ((obj (list 1 2 3)))
       (setf (cdr (last obj)) obj)
       (let* ((id (register-object obj))
              (result (inspect-object-by-id id :max-elements 10))
              (meta (ht-get result "meta")))
         (ok (equal "list" (ht-get result "kind")))
         (ok (eql 3 (length (ht-get result "elements"))))
         (ok (equal "circular" (ht-get meta "length")))
         (ok (eql 0 (ht-get meta "cycle_start")))
         (ok (eql 3 (ht-get meta "cycle_length")))
         (ok (equal '(nil t) (multiple-value-list (ht-get meta "truncated")))))))))

;;; Test max_depth behavior

(deftest inspect-depth-zero
  (testing "max_depth=0 returns summary only"
    (with-fresh-registry
     (lambda ()
       (let* ((inner (list :inner :data))
              (obj (list inner))
              (id (register-object obj))
              (result (inspect-object-by-id id :max-depth 0)))
         (ok (string= "list" (ht-get result "kind")))
         ;; Inner list should be object-ref, not expanded
         (let ((first-elem (first (ht-get result "elements"))))
           (ok (string= "object-ref" (ht-get first-elem "kind")))))))))

(deftest inspect-depth-shared-reference-not-circular
  (testing "shared nested object is not treated as circular at max_depth boundary"
    (with-fresh-registry
     (lambda ()
       (let* ((shared (list :x))
              (obj (list shared shared))
              (id (register-object obj))
              (result (inspect-object-by-id id :max-depth 1))
              (elements (ht-get result "elements"))
              (first (first elements))
              (second (second elements)))
         (ok (string= "object-ref" (ht-get first "kind")))
         (ok (string= "object-ref" (ht-get second "kind")))
         (ok (equal (ht-get first "id") (ht-get second "id")))
         (ok (null (ht-get second "ref_id"))))))))

(deftest inspect-depth-expands-nested
  (testing "max_depth > 0 expands nested objects"
    (with-fresh-registry
     (lambda ()
       (let* ((inner (list 1 2))
              (obj (list inner 3))
              (id (register-object obj))
              (result (inspect-object-by-id id :max-depth 2)))
         (ok (string= "list" (ht-get result "kind")))
         ;; Inner list should be expanded at depth 2
         (let ((first-elem (first (ht-get result "elements"))))
           (ok (string= "list" (ht-get first-elem "kind"))
               "max_depth=2 should expand first nested list")
           (ok (= 2 (length (ht-get first-elem "elements"))))))))))

(deftest inspect-multi-dimensional-array
  (testing "inspect 2D array"
    (with-fresh-registry
     (lambda ()
       (let* ((obj (make-array '(2 3) :initial-contents '((1 2 3) (4 5 6))))
              (id (register-object obj))
              (result (inspect-object-by-id id)))
         (ok (string= "array" (ht-get result "kind")))
         (ok (equal '(2 3) (ht-get result "dimensions")))
         (ok (= 6 (length (ht-get result "elements"))))
         (let ((meta (ht-get result "meta")))
           (ok (= 6 (ht-get meta "total_elements")))))))))

(deftest inspect-3d-array
  (testing "inspect 3D array"
    (with-fresh-registry
     (lambda ()
       (let* ((obj (make-array '(2 2 2) :initial-element 0))
              (id (register-object obj))
              (result (inspect-object-by-id id)))
         (ok (string= "array" (ht-get result "kind")))
         (ok (equal '(2 2 2) (ht-get result "dimensions")))
         (ok (= 8 (length (ht-get result "elements")))))))))

(deftest inspect-dotted-list
  (testing "inspect dotted pair"
    (with-fresh-registry
     (lambda ()
       (let* ((obj (cons 1 2))
              (id (register-object obj))
              (result (inspect-object-by-id id)))
         (ok (string= "list" (ht-get result "kind")))
         (let ((elements (ht-get result "elements")))
           (ok (>= (length elements) 1))
           (let ((last-elem (car (last elements))))
             (ok (string= "dotted-tail" (ht-get last-elem "kind"))))))))))

(deftest inspect-dotted-tail-rows-show-values-and-handles
  (with-fresh-registry
   (lambda ()
     (let* ((id (register-object (cons 1 (vector 2 3))))
            (shallow (inspect-object-by-id id :max-depth 1))
            (tail (elt (gethash "elements" shallow) 1))
            (child (gethash "value" tail))
            (handle (gethash "id" child))
            (shallow-text (cl-mcp/src/inspect:format-inspect-elements shallow))
            (deep-text (cl-mcp/src/inspect:format-inspect-elements
                        (inspect-object-by-id id :max-depth 2)))
            (pair-text (cl-mcp/src/inspect:format-inspect-elements
                        (inspect-object-by-id (register-object (cons 1 "tail"))))))
       (ok (equal "dotted-tail" (gethash "kind" tail)))
       (ok (equal "object-ref" (gethash "kind" child)))
       (ok (stringp handle))
       (ok (search (format nil "[1] . #(2 3) [object-id: ~A]" handle) shallow-text))
       (ok (not (search "[0] 2" shallow-text)))
       (ok (search "[0] 2" deep-text))
       (ok (search "[1] . \"tail\"" pair-text))))))

(deftest inspect-improper-list
  (testing "inspect improper list (a b . c)"
    (with-fresh-registry
     (lambda ()
       (let* ((obj (cons 'a (cons 'b 'c)))
              (id (register-object obj))
              (result (inspect-object-by-id id)))
         (ok (string= "list" (ht-get result "kind")))
         (let ((elements (ht-get result "elements")))
           (ok (= 3 (length elements)))
           (let ((last-elem (car (last elements))))
             (ok (string= "dotted-tail" (ht-get last-elem "kind"))))))))))

(defclass self-ref-node ()
  ((name :initarg :name :accessor node-name)
   (self :initarg :self :accessor node-self)))

#+sbcl
(deftest inspect-self-referential-instance
  (testing "inspect CLOS instance that references itself"
    (with-fresh-registry
     (lambda ()
       (let ((obj (make-instance 'self-ref-node :name "root")))
         (setf (node-self obj) obj)
         (let* ((id (register-object obj))
                (result (inspect-object-by-id id :max-depth 2)))
           (ok (string= "instance" (ht-get result "kind")))
           (let ((self-slot (find-if (lambda (s)
                                       (string= "SELF" (ht-get s "name")))
                                     (ht-get result "slots"))))
             (ok self-slot)
             (let ((self-value (ht-get self-slot "value")))
               (ok (string= "circular-ref" (ht-get self-value "kind")))
               (ok (equal id (ht-get self-value "ref_id")))))))))))


(deftest inspect-hash-table-complex-keys
  (testing "inspect hash-table with list keys"
    (with-fresh-registry
     (lambda ()
       (let ((obj (make-hash-table :test 'equal)))
         (setf (gethash '(a b) obj) "first")
         (setf (gethash '(c d) obj) "second")
         (let* ((id (register-object obj))
                (result (inspect-object-by-id id)))
           (ok (string= "hash-table" (ht-get result "kind")))
           (ok (= 2 (length (ht-get result "entries"))))
           ;; Keys should be object-refs (lists are inspectable)
           (let ((entry (first (ht-get result "entries"))))
             (ok (ht-get entry "key"))
             (ok (ht-get entry "value")))))))))


(deftest inspect-hash-table-nested-values
  (testing "inspect hash-table with nested hash-table value"
    (with-fresh-registry
     (lambda ()
       (let ((inner (make-hash-table))
              (outer (make-hash-table)))
         (setf (gethash :x inner) 10)
         (setf (gethash :nested outer) inner)
         (let* ((id (register-object outer))
                (result (inspect-object-by-id id :max-depth 1)))
           (ok (string= "hash-table" (ht-get result "kind")))
           ;; The nested entry value should be object-ref
           (let* ((entry (first (ht-get result "entries")))
                  (value (ht-get entry "value")))
             (ok (string= "object-ref" (ht-get value "kind")))
             ;; Can drill down into nested hash-table
             (let* ((inner-id (ht-get value "id"))
                    (inner-result (inspect-object-by-id inner-id)))
               (ok (string= "hash-table" (ht-get inner-result "kind")))))))))))

(deftest inspect-content-text-includes-elements
 (testing "inspect-object content text includes formatted elements for lists"
  (with-fresh-registry
   (lambda ()
     (let* ((obj (list 10 20 30))
            (id (register-object obj))
            (result (build-inspect-response (inspect-object-by-id id))))
       (let ((content (ht-get result "content")))
         (ok (vectorp content) "content should be MCP format vector")
         (when (and (vectorp content) (> (length content) 0))
           (let ((text (gethash "text" (aref content 0))))
             (ok (search "list" text) "content text should mention kind")
             (ok (search "Elements:" text)
              "content text should include Elements section")
             (ok (search "[0]" text)
              "content text should show element indices")))))))))

(deftest inspect-primitive-rows-retain-lisp-notation
  (with-fresh-registry
   (lambda ()
     (let* ((*package* (find-package :cl-user))
            (*print-case* :upcase)
            (object (list "A" 'cl-user::a :a #\A (make-symbol "A") 'test-person 42))
            (inspection (inspect-object-by-id (register-object object)))
            (elements (gethash "elements" inspection))
            (text (cl-mcp/src/inspect:format-inspect-elements inspection))
            (printed '("\"A\"" "A" ":A" "#\\A" "#:A"
                       "CL-MCP/TESTS/INSPECT-TEST::TEST-PERSON" "42")))
       (ok (equal printed (map 'list (lambda (el) (gethash "printed" el)) elements)))
       (ok (equal '("A" "A" "A" "A" "A" "TEST-PERSON" 42)
                  (map 'list (lambda (el) (gethash "value" el)) elements)))
       (loop for spelling in printed
             for index from 0
             do (ok (search (format nil "[~D] ~A" index spelling) text)))
       (ok (equal "KEYWORD" (gethash "package" (elt elements 2))))
       (ok (null (gethash "package" (elt elements 4))))))))

(deftest inspect-gives-numbers-json-cannot-carry-as-their-text
  ;; yason has no method for a complex, writes an infinity or a NaN in Lisp
  ;; syntax, and signals on a ratio past double range, so a value holding one
  ;; ended the worker or lost its answer (#417).
  (with-fresh-registry
   (lambda ()
     ;; The infinity is read through SYMBOL-VALUE so the compiler cannot fold
     ;; the NaN made from it, and warn.
     (let* ((infinity (symbol-value 'sb-ext:double-float-positive-infinity))
            (nan (sb-int:with-float-traps-masked (:invalid) (- infinity infinity)))
            (huge (/ (expt 10 400) 3))
            (object (list #c(1 2) infinity nan huge 1/4 1.5d0 7))
            (inspection (inspect-object-by-id (register-object object)))
            (values (map 'list (lambda (el) (gethash "value" el))
                         (gethash "elements" inspection))))
       (ok (equal "#C(1 2)" (first values)) "a complex is given as its text")
       (ok (every #'stringp (subseq values 1 4))
           "so are an infinity, a NaN and a ratio past double range")
       (ok (equal '(1/4 1.5d0 7) (subseq values 4)) "a number JSON can carry keeps its value")
       (let ((json (yason:parse (cl-mcp/src/utils/sanitize:encode-json-line inspection))))
         (ok (equal "#C(1 2)" (gethash "value" (elt (gethash "elements" json) 0)))
             "and the inspection encodes"))
       (ok (cl-mcp/src/utils/sanitize:encode-json-line (generate-result-preview object))
           "so does the result preview")
       (let ((preview (cl-mcp/src/debugger-preview:generate-debugger-preview object)))
         (ok (equal "#C(1 2)" (gethash "value" (elt (gethash "elements" preview) 0)))
             "and the debugger's preview of a local, which has its own copy")
         (ok (yason:parse (cl-mcp/src/utils/sanitize:encode-json-line preview))
             "which encodes too"))))))

(deftest inspect-content-text-includes-entries
 (testing
  "inspect-object content text includes formatted entries for hash-tables"
  (with-fresh-registry
   (lambda ()
     (let ((obj (make-hash-table :test 'equal)))
       (setf (gethash "name" obj) "Alice")
       (let* ((id (register-object obj))
              (result (build-inspect-response (inspect-object-by-id id))))
         (let ((content (ht-get result "content")))
           (ok (vectorp content))
           (when (and (vectorp content) (> (length content) 0))
             (let ((text (gethash "text" (aref content 0))))
               (ok (search "hash-table" text)
                "content text should mention hash-table kind")
               (ok (search "Entries" text)
                "content text should include Entries section")
               (ok (search "name" text) "content text should show hash key")
               (ok (search "Alice" text)
                "content text should show hash value (not #<HASH-TABLE>)"))))))))))

(deftest inspect-content-text-includes-slots
 (testing
  "inspect-object content text includes formatted slots for CLOS instances"
  (with-fresh-registry
   (lambda ()
     (let* ((obj (make-instance 'test-person :name "Bob" :age 25))
            (id (register-object obj))
            (result (build-inspect-response (inspect-object-by-id id))))
       (let ((content (ht-get result "content")))
         (ok (vectorp content))
         (when (and (vectorp content) (> (length content) 0))
           (let ((text (gethash "text" (aref content 0))))
             (ok (search "instance" text)
              "content text should mention instance kind")
             (ok (search "Slots:" text)
              "content text should include Slots section")
             (ok (search "NAME" text) "content text should show slot names")
             (ok (search "Bob" text)
              "content text should show slot value (not #<HASH-TABLE>)")))))))))

(deftest inspect-content-text-truncation-does-not-error
 (testing "truncation marker works for lists (meta.length, not total_elements)"
  (with-fresh-registry
   (lambda ()
     (let* ((obj
             (loop for i from 1 to 20
                   collect i))
            (id (register-object obj))
            (result (build-inspect-response
                     (inspect-object-by-id id :max-elements 3))))
       (let ((content (ht-get result "content")))
         (ok (vectorp content) "content should be MCP format vector")
         (when (and (vectorp content) (> (length content) 0))
           (let ((text (gethash "text" (aref content 0))))
             (ok (search "truncated" text)
              "content text should show truncation marker")
             (ok (search "total" text)
              "content text should show total count"))))))))
 (testing
  "truncation marker works for hash-tables (meta.count, not total_elements)"
  (with-fresh-registry
   (lambda ()
     (let ((obj (make-hash-table)))
       (loop for i from 1 to 10
             do (setf (gethash i obj) (* i 10)))
       (let* ((id (register-object obj))
              (result (build-inspect-response
                       (inspect-object-by-id id :max-elements 3))))
         (let ((content (ht-get result "content")))
           (ok (vectorp content))
           (when (and (vectorp content) (> (length content) 0))
             (let ((text (gethash "text" (aref content 0))))
               (ok (search "truncated" text)
                "content text should show truncation marker for hash-tables")
               (ok (search "total" text)
                "content text should show total count for hash-tables"))))))))))

(defun %hint-of (object)
  "Inspect OBJECT in a fresh registry and return its hint, or NIL."
  (let ((*object-registry* (make-object-registry)))
    (ht-get (inspect-object-by-id (register-object object)) "hint")))

(deftest inspect-hints-clos-describe-for-classes-and-generic-functions
  (testing "a class its symbol names"
    (let ((hint (%hint-of (find-class 'test-person))))
      (ok (search "This is the class CL-MCP/TESTS/INSPECT-TEST::TEST-PERSON" hint))
      (ok (search "clos-describe CL-MCP/TESTS/INSPECT-TEST::TEST-PERSON shows its slots" hint))))
  (testing "a generic function, and a SETF one named by its symbol"
    (ok (search "clos-describe CL-MCP/TESTS/INSPECT-TEST::INSPECT-TEST-DESCRIBE lists its methods"
                (%hint-of #'inspect-test-describe)))
    (let ((hint (%hint-of (fdefinition '(setf inspect-test-label)))))
      (ok (search "(SETF CL-MCP/TESTS/INSPECT-TEST::INSPECT-TEST-LABEL)" hint))
      (ok (search "clos-describe CL-MCP/TESTS/INSPECT-TEST::INSPECT-TEST-LABEL " hint))))
  (testing "the hint is in the content text"
    (with-fresh-registry
     (lambda ()
       (let ((response (build-inspect-response
                        (inspect-object-by-id (register-object (find-class 'test-person))))))
         (ok (search "Hint: This is the class"
                     (gethash "text" (aref (ht-get response "content") 0)))))))))

(deftest inspect-gives-no-clos-hint-for-other-objects
  (testing "instances, anonymous classes and plain functions get none"
    (ok (null (%hint-of (make-instance 'test-person :name "Ann" :age 3))))
    (ok (null (%hint-of (make-instance 'standard-class))))
    (ok (null (%hint-of #'car))))
  (testing "nor does a list holding a class, or its elements"
    (with-fresh-registry
     (lambda ()
       (let ((result (inspect-object-by-id (register-object (list (find-class 'test-person))))))
         (ok (not (nth-value 1 (gethash "hint" result))))
         (ok (notany (lambda (element)
                       (and (hash-table-p element) (nth-value 1 (gethash "hint" element))))
                     (coerce (ht-get result "elements") 'list)))))))
  (testing "nor a repl-eval result preview"
    (ok (not (nth-value 1 (gethash "hint" (generate-result-preview (find-class 'test-person))))))))

;;; The tool's own refusals, as a client meets them

(defun %inspect-tool-message (id)
  "Call the inspect-object tool inline with ID and return what it said: the
text of a tool error, or a JSON-RPC error's message."
  (let* ((*use-worker-pool* nil)
         (args (let ((ht (make-hash-table :test 'equal)))
                 (setf (gethash "id" ht) id)
                 ht))
         (response (funcall (get-tool-handler "inspect-object") (make-state) 1 args))
         (result (gethash "result" response))
         (error (gethash "error" response)))
    (cond (error (gethash "message" error))
          (result (gethash "text" (aref (gethash "content" result) 0))))))

(deftest inspect-object-refuses-what-is-not-an-id
  (testing "an integer, as an older client sends, is refused by the argument check"
    (ok (search "id must be a string" (%inspect-tool-message 5))))
  (testing "a string that is not an id reaches the lookup and is refused there"
    (ok (search "is not an object id" (%inspect-tool-message "5")))))

(deftest inspect-object-publishes-refusal-codes
  (let* ((*object-registry* (make-object-registry))
         (*use-worker-pool* nil)
         (handler (get-tool-handler "inspect-object"))
         (state (make-state))
         (first (register-object (list :first)))
         (foreign (register-object (list :foreign) (make-object-registry)))
         (future (concatenate 'string first "99999")))
    (labels ((request (id &optional offset)
               (let ((args (make-hash-table :test #'equal)))
                 (setf (gethash "id" args) id)
                 (when offset (setf (gethash "offset" args) offset))
                 (json-at (parse-response (response-json (funcall handler state 11 args)))
                          "result")))
             (refusal (id code phrase &optional reason offset)
               (dolist (version '("2024-11-05" "2025-06-18" "2025-11-25"))
                 (setf (cl-mcp/src/state:protocol-version state) version)
                 (let ((result (request id offset)))
                   (ok (json-true-p (json-at result "isError")))
                   (ok (equal code (json-at result "code")))
                   (ok (eql 0 (search (concatenate 'string code ": ") (json-text result))))
                   (ok (search phrase (json-text result)))
                   (ok (equal reason (json-at result "reason")))
                   (if (string>= version "2025-06-18")
                       (progn
                         (ok (equal code (json-at result "structuredContent" "code")))
                         (ok (equal reason (json-at result "structuredContent" "reason"))))
                       (ok (not (nth-value 1 (json-at result "structuredContent")))))))))
      (refusal "not-an-id" "INVALID_OBJECT_ID" "is not an object id")
      (refusal first "INVALID_OFFSET" "non-negative integer" nil -1)
      (refusal foreign "OBJECT_STALE" "another session")
      (refusal future "OBJECT_NOT_FOUND" "never issued" "unissued")
      (let ((success (request first)))
        (ok (equal first (json-at success "id")))
        (ok (not (nth-value 1 (json-at success "code")))))
      (dotimes (i +max-registry-size+) (register-object (list i)))
      (refusal first "OBJECT_NOT_FOUND" "evicted" "evicted")
      (cl-mcp/src/object-registry:clear-registry)
      (refusal first "OBJECT_STALE" "cleared"))))
