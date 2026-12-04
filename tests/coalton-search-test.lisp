(defpackage #:cl-mcp/tests/coalton-search-test
  (:use #:cl #:rove)
  (:import-from #:cl-mcp/ext/coalton/parent #:dispatch-tool)
  (:import-from #:cl-mcp/src/clgrep)
  (:import-from #:cl-mcp/src/state #:make-state)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:import-from #:cl-mcp/tests/coalton-provider-test #:with-project #:%put-file))

(in-package #:cl-mcp/tests/coalton-search-test)

(defun search-source (pattern &rest options)
  (gethash "result"
           (dispatch-tool #'cl-mcp/src/clgrep::clgrep-search-handler
                          (make-state) 81 "clgrep-search"
                          (apply #'make-ht "pattern" pattern options))))

(defun matched-names (reply)
  (map 'list (lambda (match) (gethash "form-name" match)) (gethash "matches" reply)))

(deftest mixed-source-search-counts-semantic-children
  (with-project (root)
    (%put-file root ".cl-mcp/coalton.json"
               "{\"version\":1,\"additional_sources\":[\"mixed.lisp\"]}")
    (let ((source "; café
(coalton:coalton-toplevel
  (coalton:define needle-one 1))
(defun needle-two () 2)"))
      (%put-file root "mixed.lisp" source)
      (let* ((single (search-source "needle-one" "limit" 1 "include_form" t))
             (both (search-source "needle-" "path" "mixed.lisp" "include_form" t))
             (matches (gethash "matches" both)))
        (ok (equal '("needle-one") (matched-names single)))
        (ok (equal "(coalton:define needle-one 1)"
                   (gethash "form" (aref (gethash "matches" single) 0))))
        (ok (equal '("needle-one" "needle-two") (matched-names both)))
        (ok (= 2 (gethash "count" both)))
        (ok (equal '(3 4) (map 'list (lambda (m) (gethash "line" m)) matches)))
        (loop for match across matches
              do (ok (equal (gethash "form" match)
                            (subseq source (gethash "form-start-byte" match)
                                    (gethash "form-end-byte" match)))))))))

(deftest search-respects-directory-and-named-file-scopes
  (with-project (root)
    (%put-file root ".cl-mcp/coalton.json"
               "{\"version\":1,\"additional_sources\":[\"src/nested.ct\",\"excluded.ct\",\"root.ct\"]}")
    (%put-file root ".git/info/exclude" "excluded.ct")
    (%put-file root ".gitignore" "root.ct")
    (%put-file root "src/.gitignore" "nested.ct")
    (dolist (file '("src/nested.ct" "excluded.ct" "root.ct"))
      (%put-file root file "(coalton:coalton-toplevel (coalton:define needle 1))"))
    (ok (equal nil (matched-names (search-source "needle"))))
    (ok (equal '("needle") (matched-names (search-source "needle" "path" "root.ct"))))))

(deftest search-returns-partial-diagnostics-and-timeouts
  (with-project (root)
    (%put-file root ".cl-mcp/coalton.json"
               "{\"version\":1,\"additional_sources\":[\"broken.ct\"]}")
    (%put-file root "broken.ct" "(coalton:coalton-toplevel (")
    (%put-file root "ordinary.lisp" "(defun needle () 1)")
    (let ((partial (search-source "needle"))
           (timed (search-source "needle" "path" "broken.ct" "timeout_seconds" 0.001)))
      (ok (equal '("needle") (matched-names partial)))
      (ok (search "broken.ct" (gethash "text" (aref (gethash "content" partial) 0))))
      (ok (eq t (gethash "timed_out" timed))))))

(deftest coalton-search-matches-complete-source-lines
  (with-project (root)
    (%put-file root ".cl-mcp/coalton.json"
               "{\"version\":1,\"additional_sources\":[\"sample.ct\"]}")
    (%put-file root "sample.ct"
               "(coalton:coalton-toplevel
  (coalton:define alpha 1) ; marker
  (coalton:define beta 2) (coalton:define gamma 3))")
    (let ((indented (search-source "^  \\(coalton:define alpha 1\\) ; marker$"))
          (unindented (search-source "^\\(coalton:define alpha"))
          (neighbor (search-source "gamma")))
      (ok (equal '("alpha") (matched-names indented)))
      (when (plusp (gethash "count" indented))
        (ok (equal "  (coalton:define alpha 1) ; marker"
                   (gethash "match" (aref (gethash "matches" indented) 0)))))
      (ok (null (matched-names unindented)))
      (ok (equal '("gamma") (matched-names neighbor))))))

(deftest coalton-search-keeps-ordinary-hits-out-of-neighboring-children
  (with-project (root)
    (%put-file root ".cl-mcp/coalton.json"
               "{\"version\":1,\"additional_sources\":[\"mixed.lisp\"]}")
    (%put-file root "mixed.lisp"
               "(cl:defun ordinary () :unique-marker) (coalton:coalton-toplevel
  (coalton:define first 1))
(coalton:coalton-toplevel (coalton:define inner 2)) (cl:defun after () :last-marker)
(cl:defun beside () :beside-marker) (coalton:coalton-toplevel (coalton:define next 3))")
    (ok (equal '("after") (matched-names (search-source "last-marker"))))
    (ok (equal '("beside") (matched-names (search-source "beside-marker"))))
    (ok (equal '("next") (matched-names (search-source "next" "form_types" #("define")))))))

(deftest coalton-references-find-an-explicit-cross-file-import
  (with-project (root)
    (%put-file root ".cl-mcp/coalton.json"
               "{\"version\":1,\"additional_sources\":[\"pricing.ct\",\"checkout.ct\"]}")
    (%put-file root "pricing.ct"
               "(cl:defpackage #:pricing (:use #:coalton) (:export #:quote-total))
(cl:in-package #:pricing)
(coalton-toplevel (define (quote-total amount) amount))")
    (%put-file root "checkout.ct"
               "(cl:defpackage #:checkout (:use #:coalton #:coalton-prelude)
  (:import-from #:pricing #:quote-total))
(cl:in-package #:checkout)
(coalton-toplevel
  (define (checkout amount) (quote-total amount))
  (define (checkout-with-fee amount) (+ 2 (quote-total amount)))
  (define (checkout-qualified-import amount) (checkout::quote-total amount))
  (define (shadowed quote-total) (+ 2 (quote-total 1)))
  (define (shadowed-with-qualified-call quote-total) (+ 2 (pricing:quote-total 1)))
  (define (shadowed-with-qualified-argument pricing:quote-total) (+ 2 (quote-total 1)))
  (define (shadowed-with-qualified-import checkout::quote-total) (pricing:quote-total 1)))")
    (let* ((reply (dispatch-tool (lambda (&rest ignored)
                                   (declare (ignore ignored))
                                   (error "The Coalton definition was missed."))
                                 (make-state) 82 "code-find-references"
                                 (make-ht "symbol" "pricing:quote-total")))
           (payload (gethash "result" reply))
           (references (gethash "refs" payload)))
      (ok (eql 3 (gethash "count" payload)))
      (ok (equal '("checkout" "checkout-with-fee" "checkout-qualified-import")
                 (map 'list (lambda (ref) (gethash "form_name" ref)) references))))))

(deftest expanded-coalton-source-publishes-a-usable-guard-token
  (with-project (root)
    (%put-file root ".cl-mcp/coalton.json"
               "{\"version\":1,\"additional_sources\":[\"mixed.lisp\"]}")
    (%put-file root "mixed.lisp"
               "(cl:defun ordinary () 1)
(coalton:coalton-toplevel
  (coalton:declare probe (Integer -> Integer))
  (coalton:define (probe value) value))")
    (flet ((dispatch (tool args)
             (dispatch-tool (lambda (&rest ignored)
                              (declare (ignore ignored))
                              (error "The Coalton profile did not handle the request."))
                            (make-state) 83 tool args)))
      (let* ((ordinary (dispatch "lisp-read-file"
                                 (make-ht "path" "mixed.lisp" "name_pattern" "^ordinary$")))
             (selected (dispatch "lisp-read-file"
                                 (make-ht "path" "mixed.lisp" "name_pattern" "^probe$")))
             (result (gethash "result" selected))
             (text (gethash "text" result))
             (marker "define probe [guard: ")
             (start (search marker text))
             (end (and start (position #\] text :start start))))
        (ok (not (search "[guard: " (gethash "text" (gethash "result" ordinary)))))
        (ok (search "declare probe [guard: " text))
        (ok (gethash "edit_guard" (aref (gethash "forms" result) 0)))
        (ok (and start end))
        (when (and start end)
          (let ((edited (dispatch "lisp-edit-form"
                                  (make-ht "file_path" "mixed.lisp" "form_type" "define"
                                           "form_name" "probe" "operation" "replace"
                                           "content" "(coalton:define (probe value) (+ value 1))"
                                           "guard_token" (subseq text (+ start (length marker))
                                                                 end)))))
            (ok (gethash "would_change" (gethash "result" edited)))
            (ok (search "(+ value 1)"
                        (uiop:read-file-string (merge-pathnames "mixed.lisp" root))))))))))
