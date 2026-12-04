(defpackage #:cl-mcp/tests/coalton-reader-test
  (:use #:cl #:rove)
  (:import-from #:cl-mcp/ext/coalton/reader #:analyze-source))

(in-package #:cl-mcp/tests/coalton-reader-test)

(defvar *read-sentinel* nil)

(deftest indexes-only-direct-definitions
  (let* ((child "(define (twice x) [ƒy.(f y) #| ) |# (g x) \"é)]\"])")
         (guarded (concatenate 'string "#+(and) " child))
         (container (format nil "(coalton-toplevel~C~%(declare twice T)~C~%~A)"
                            #\Return #\Return guarded))
         (source (format nil "(defpackage #:demo (:use #:coalton))~%~
(in-package #:demo)~%(defun regular () '[abc)~%~A~%(defun after () 4)" container))
         (result (analyze-source source))
         (forms (gethash "forms" result)))
    (ok (equal "ok" (gethash "status" result)))
    (ok (= 2 (length forms)))
    (when (= 2 (length forms))
      (let ((form (aref forms 1)))
        (ok (equal "declare" (gethash "type" (aref forms 0))))
        (ok (equal "twice" (gethash "name" form)))
        (ok (equal "DEMO" (gethash "package" form)))
        (ok (= 6 (gethash "line" form)))
        (ok (equal guarded (gethash "text" form)))
        (ok (equal guarded (subseq source (gethash "start" form) (gethash "end" form))))
        (ok (equal container (subseq source (gethash "container_start" form)
                                    (gethash "container_end" form))))))))

(deftest source-package-resolution
  (let* ((source "(cl:defpackage #:other (:use #:cl) (:shadow #:coalton-toplevel))
(cl:in-package #:other)
(coalton-toplevel (define bogus 1))
(cl:defpackage #:mine (:use #:cl) (:import-from #:coalton #:coalton-toplevel #:define))
(cl:in-package #:mine)
(coalton-toplevel (define value 4) (coalton:define-type (Pair :a) (MakePair :a :a))
  (coalton:define-class (Eq :a => Ord :a)) (coalton:define-struct Point (x Integer)))
(coalton:coalton-toplevel (coalton:define (outer n) (define inner 3) n))")
         (result (analyze-source source)))
    (ok (equal "ok" (gethash "status" result)))
    (ok (equal '("value" "pair" "ord" "point" "outer")
               (map 'list (lambda (form) (gethash "name" form)) (gethash "forms" result))))))

(deftest direct-calls-and-bindings
  (let* ((result (analyze-source "(defpackage #:demo (:use #:coalton))
(in-package #:demo)
(coalton-toplevel (define (outer f) (if t (f (walk 1)) (fn (walk) (walk 2)))))"))
         (refs (gethash "references" result))
         (hits (remove-if-not (lambda (r) (equal "walk" (gethash "name" r))) refs)))
    (ok (= 1 (length hits)))
    (ok (not (find "f" refs :test #'equal :key (lambda (r) (gethash "name" r)))))
    (when (plusp (length hits))
      (ok (equal "DEMO" (gethash "package" (elt hits 0))))
      (ok (equal "outer" (gethash "form_name" (elt hits 0)))))))

(deftest unsafe-or-incomplete-source
  (let ((*read-sentinel* nil))
    (dolist (source '("(coalton:coalton-toplevel (coalton:define v [1 2))"
                      "(coalton:coalton-toplevel (coalton:define v ƒxx.x))"
                      "(coalton:coalton-toplevel (coalton:define))"
                      "#.(setf cl-mcp/tests/coalton-reader-test::*read-sentinel* t)"
                      "(named-readtables:in-readtable :some-project-syntax)"))
      (let ((result (analyze-source source)))
        (ok (member (gethash "status" result) '("invalid" "unsupported") :test #'equal))
        (ok (stringp (gethash "message" result)))
        (ok (zerop (length (gethash "forms" result))))))
    (ok (null *read-sentinel*))))

(deftest guarded-source-and-lexical-references
  (let* ((source "(cl:defpackage #:p (:use #:coalton) (:local-nicknames (#:ct #:coalton)))
(cl:in-package #:p)
(cl:defparameter v #(1 2 3))
(ct:coalton-toplevel #-(and) (ct:define absent 0)
  (ct:define (go a)
    (let walk = (direct a))
    (walk (direct a)))
  (ct:define f (let* ((walk g)) (walk 2))))")
         (result (analyze-source source))
         (refs (gethash "references" result)))
    (ok (equal "ok" (gethash "status" result)))
    (ok (equal '("go" "f") (map 'list (lambda (r) (gethash "name" r)) (gethash "forms" result))))
    (ok (equal '("direct" "direct") (map 'list (lambda (r) (gethash "name" r)) refs)))
    (ok (every (lambda (r) (equal "direct" (subseq source (gethash "start" r)
                                                  (gethash "end" r)))) refs)))
  (let ((result (analyze-source "(coalton:coalton-toplevel (coalton:define |lowerCase| 3))")))
    (ok (equal "unsupported" (gethash "status" result)))))

(deftest qualified-lexical-binding-and-unknown-macro
  (let* ((source "(defpackage #:x (:use #:coalton))
(in-package #:x)
(coalton-toplevel (define (f walk)
  (x::walk (p:walk 1))
  (p:unknown-binding-macro (walk 1) (garbage 2))))")
         (refs (gethash "references" (analyze-source source))))
    (ok (equal '(("P" "walk") ("P" "unknown-binding-macro"))
               (map 'list (lambda (r) (list (gethash "package" r) (gethash "name" r))) refs)))))

(deftest prelude-functions-have-traversable-arguments
  (let* ((source "(defpackage #:demo (:use #:coalton #:coalton-prelude))
(in-package #:demo)
(coalton-toplevel (define (outer x)
  (+ 1 (walk x))
  (coalton/classes:+ 2 (walk x))
  (coalton:assert (opaque x))
  (foreign:+ 2 (opaque x))))
(defpackage #:other (:use #:coalton) (:import-from #:coalton/classes #:+))
(in-package #:other)
(coalton-toplevel (define (outer x) (+ 3 (walk x))))")
         (result (analyze-source source))
         (refs (gethash "references" result)))
    (ok (equal "ok" (gethash "status" result)))
    (ok (= 3 (count "walk" refs :test #'equal :key (lambda (r) (gethash "name" r)))))
    (ok (not (find "opaque" refs :test #'equal :key (lambda (r) (gethash "name" r)))))))

(deftest malformed-child-shapes-have-original-offsets
  (dolist (child '("(coalton:define f . 4)" "(coalton:declare f Integer extra)"
                   "(coalton:define (f . bad) 1)" "(coalton:define-class Thing)"
                   "(coalton:define-struct S broken)" "(coalton:declare f 42)"
                   "(coalton:define-class (C :a) (m Integer extra))"
                   "(coalton:define-class (C :a) (m \"only a docstring\"))"
                   "(coalton:define-struct S (a 123))"
                   "(coalton:define f (g . 4))" "invalid"))
    (let* ((source (format nil "(coalton:coalton-toplevel  ~A  (coalton:define x 0))" child))
           (result (analyze-source source)))
      (ok (equal "invalid" (gethash "status" result)))
      (ok (= (search child source) (gethash "offset" result)))
      (ok (zerop (length (gethash "forms" result))))))
  (let ((result (analyze-source "(coalton:coalton-toplevel (coalton:define x 0) . tail)")))
    (ok (equal "invalid" (gethash "status" result)))
    (ok (eql 0 (gethash "offset" result)))))

(deftest static-package-and-readtable-provenance
  (dolist (source '("(named-readtables:in-readtable foreign:standard)"
                    "(foreign:in-readtable :standard)"
                    "(named-readtables:in-readtable :standard extra)"
                    "(defpackage #:app (:use #:unknown)) (cl:in-package #:app)
(coalton-toplevel (define f 1))"
                    "(defpackage #:app (:use #:unknown)) (cl:in-package #:app)
(coalton:coalton-toplevel (coalton:define f 1))"
                    "(in-package #:elsewhere) (coalton-toplevel (define f 1))"))
    (ok (equal "unsupported" (gethash "status" (analyze-source source)))))
  (let* ((source "(named-readtables:in-readtable :standard)
(defpackage #:demo (:use #:coalton #:coalton-prelude)) (in-package #:demo)
(coalton-toplevel (define (hello x) (head x)))")
         (result (analyze-source source)))
    (ok (equal "ok" (gethash "status" result)))
    (ok (equal '("COALTON/LIST")
               (map 'list (lambda (r) (gethash "package" r)) (gethash "references" result)))))
  (let ((result (analyze-source "(in-package #:elsewhere)
(coalton:coalton-toplevel (coalton:define elsewhere::f 2))")))
    (ok (equal "ok" (gethash "status" result)))
    (ok (equal "ELSEWHERE" (gethash "package" (aref (gethash "forms" result) 0))))))

(deftest suppressed-read-eval-and-forward-references
  (let* ((*read-sentinel* nil)
         (source "(defpackage #:app (:use #:coalton)) (in-package #:app)
#-(and) #.(setf cl-mcp/tests/coalton-reader-test::*read-sentinel* t)
(coalton-toplevel (define x (later (#+(and) called 1)))
                  (define (later x) x) (define (called x) x))")
         (result (analyze-source source)))
    (ok (equal "ok" (gethash "status" result)))
    (ok (null *read-sentinel*))
    (ok (equal '("later" "called")
               (map 'list (lambda (r) (gethash "name" r)) (gethash "references" result))))
    (ok (every (lambda (r) (equal (gethash "name" r)
                                  (subseq source (gethash "start" r) (gethash "end" r))))
               (gethash "references" result)))))

(deftest mixed-top-level-outline
  (let* ((source "(cl:defun before () 1)
(coalton:coalton-toplevel (coalton:define f 1))
(cl:defvar after t)")
         (outline (gethash "common_lisp_forms" (analyze-source source))))
    (ok (equal '("before" "after") (map 'list (lambda (r) (gethash "name" r)) outline)))
    (ok (equal '("(cl:defun before () 1)" "(cl:defvar after t)")
               (map 'list (lambda (r) (subseq source (gethash "start" r) (gethash "end" r)))
                    outline)))))

(deftest refuses-invalid-operators-types-and-classes
  (dolist (child '("((a b))" "(coalton:declare x (1 2))" "(coalton:declare x (T (1 2)))"
                   "(coalton:define-class (Example 42))" "(coalton:define-class (C :a (:a -> 4)))"))
    (let* ((source (format nil "(coalton:coalton-toplevel ~A (coalton:define ok 0))" child))
           (result (analyze-source source)))
      (ok (equal "invalid" (gethash "status" result)))
      (ok (zerop (length (gethash "forms" result)))))))

(deftest preserves-source-declared-package-ambiguity
  (let ((result (analyze-source "(defpackage #:p (:use #:unknown))
(coalton:coalton-toplevel (coalton:define p::x 1))")))
    (ok (equal "unsupported" (gethash "status" result))))
  (let* ((result (analyze-source "(defpackage #:syntax (:use #:coalton)
  (:export #:coalton-toplevel) (:export #:define))
(defpackage #:app (:use #:syntax)) (in-package #:app)
(coalton-toplevel (define x 1))"))
         (forms (gethash "forms" result)))
    (ok (equal "ok" (gethash "status" result)))
    (ok (= 1 (length forms)))
    (when (plusp (length forms))
      (ok (equal "APP" (gethash "package" (aref forms 0)))))))
