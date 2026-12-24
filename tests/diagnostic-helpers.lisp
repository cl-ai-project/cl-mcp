;;;; Shared checks for inline and pooled repl-eval responses.

(defpackage #:cl-mcp/tests/diagnostic-helpers
  (:use #:cl)
  (:import-from #:cl-ppcre #:regex-replace)
  (:import-from #:rove #:ok)
  (:export #:stable-reader-message #:check-diagnostic-limits))

(in-package #:cl-mcp/tests/diagnostic-helpers)

(declaim (optimize (safety 3) (debug 3)))

(defun stable-reader-message (message)
  "Mask only the printed SBCL input stream address. Keep all reader positions."
  (regex-replace "(?<=Stream: #<SB-IMPL::STRING-INPUT-STREAM )[{][0-9A-Fa-f]+[}](?=>)"
                 message "{id}"))

(defun check-diagnostic-limits (evaluate)
  "Call EVALUATE with code, package and display limit. Only the text may be clipped."
  (dolist (example '(("1" "CL-MCP-NO-SUCH-DIAGNOSTIC-PACKAGE"
                      "CL-MCP-NO-SUCH-DIAGNOSTIC-PACKAGE" "P")
                     (")" "CL-USER" "unmatched close parenthesis" "R")
                     ("(error \"runtime control\")" "CL-USER" "runtime control" "r")))
    (destructuring-bind (code package diagnostic prefix) example
      (let ((normalize (if (equal code ")") #'stable-reader-message #'identity))
            (message nil)
            (condition-type nil))
        ;; Repeating every limit distinguishes request-specific data from clipping.
        (dolist (limit '(500 0 1 500 0 1))
          (let* ((result (funcall evaluate code package limit))
                 (context (gethash "error_context" result))
                 (current (gethash "message" context))
                 (type (gethash "condition_type" context))
                 (text (gethash "text" (aref (gethash "content" result) 0))))
            (ok (and (stringp current) (search diagnostic current)
                     (not (search "...(truncated)" current))))
            (ok (and (stringp type) (plusp (length type))))
            (unless message
              (setf message (funcall normalize current)
                    condition-type type))
            (ok (equal message (funcall normalize current)))
            (ok (equal condition-type type))
            (if (= limit 500)
                (ok (search diagnostic text))
                (ok (equal (concatenate 'string (if (zerop limit) "" prefix)
                                        "...(truncated)")
                           text)))))))))
