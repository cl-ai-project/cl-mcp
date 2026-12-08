;;;; src/test-runner/selection.lisp
;;;;
;;;; Resolving TEST and TESTS names against a framework's registered tests.

(defpackage #:cl-mcp/src/test-runner/selection
  (:use #:cl)
  (:import-from #:cl-mcp/src/test-runner/protocol
                #:backend-registered-tests)
  (:import-from #:cl-mcp/src/test-runner/result
                #:test-resolution-error)
  (:export #:%qualified-test-name
           #:%selected-test-symbols))

(in-package #:cl-mcp/src/test-runner/selection)

(defun %registered-test-names (framework)
  "Index the test names FRAMEWORK can run, including FiveAM suite names."
  (ecase framework
    ((:rove :fiveam) (backend-registered-tests framework))))

(defun %resolve-registered-test (name package framework registered)
  "Find NAME accessible in PACKAGE and registered with FRAMEWORK, without interning."
  (flet ((look-up (package)
           (multiple-value-bind (symbol status) (find-symbol name package)
             (when (and status (gethash symbol registered))
               (return-from %resolve-registered-test symbol)))))
    (look-up package)
    ;; FiveAM also accepts the same name registered in its own package.
    (when (eq framework :fiveam)
      (look-up (find-package :fiveam))))
  (let ((available (loop for test being the hash-keys of registered
                         when (eq package (symbol-package test))
                           collect (symbol-name test))))
    (error 'test-resolution-error
           :detail (format nil "Test ~A::~A not found in the ~A registry."
                           (package-name package) name framework)
           :hint (format nil "The system was already reloaded. ~
                              ~:[No registered tests in ~A.~;Available in ~A: ~{~A~^, ~}.~]"
                         available (package-name package) (sort available #'string<)))))

(defun %coerce-test-symbol (test-name framework registered)
  "Resolve a qualified TEST-NAME against FRAMEWORK's REGISTERED names."
  (cond
    ((null test-name)
     (error 'test-resolution-error :detail "Test name must not be NIL"))
    ((symbolp test-name)
     (unless (symbol-package test-name)
       (error 'test-resolution-error
              :detail (format nil "Test symbol must be package-qualified: ~S" test-name)))
     (%resolve-registered-test (symbol-name test-name) (symbol-package test-name)
                               framework registered))
    ((stringp test-name)
     (let* ((name (string-upcase test-name))
            (colon-pos (search "::" name)))
       (unless colon-pos
         (error 'test-resolution-error
                :detail (format nil "Test name must be fully qualified (pkg::name): ~A"
                                test-name)
                :hint "Use the form \"package::test-name\"."))
       (let* ((pkg-name (subseq name 0 colon-pos))
              (pkg (find-package pkg-name)))
         (unless pkg
           (error 'test-resolution-error
                  :detail (format nil "Test package not found: ~A (selected ~A)."
                                pkg-name test-name)
                  :hint "The system was already reloaded. Check the system and package names."))
         (%resolve-registered-test (subseq name (+ colon-pos 2)) pkg framework registered))))
    (t
     (error 'test-resolution-error
            :detail (format nil "Test name must be a string or symbol: ~S" test-name)))))

(defun %selected-test-symbols (test tests framework)
  "Resolve the complete TEST or TESTS selection before running any of its tests."
  (let ((items (cond
                 (test (list test))
                 ((vectorp tests) (coerce tests 'list))
                 ((listp tests) tests)
                 (t (error 'test-resolution-error
                           :detail "tests must be an array of test names"))))
        (registered (%registered-test-names framework)))
    (when (null items)
      (error 'test-resolution-error :detail "tests must contain at least one test name"))
    (mapcar (lambda (name) (%coerce-test-symbol name framework registered)) items)))

(defun %qualified-test-name (symbol)
  "Return SYMBOL written PACKAGE::NAME, or :NAME for a keyword."
  (if (keywordp symbol)
      (format nil ":~A" (symbol-name symbol))
      (format nil "~A::~A" (package-name (symbol-package symbol)) (symbol-name symbol))))
