;;;; JSON decoding for test clients that index arrays by position.

(defpackage #:cl-mcp/tests/client-json
  (:use #:cl)
  (:import-from #:yason)
  (:export #:parse))

(in-package #:cl-mcp/tests/client-json)

(defun parse (input &rest options)
  "Read INPUT with Yason, using vectors for the test client's JSON arrays."
  (let ((yason:*parse-json-arrays-as-vectors* t))
    (apply #'yason:parse input options)))
