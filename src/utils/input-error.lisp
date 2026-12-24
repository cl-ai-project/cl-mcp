(defpackage #:cl-mcp/src/utils/input-error
  (:use #:cl)
  (:export #:input-error #:reject-input))

(in-package #:cl-mcp/src/utils/input-error)

(define-condition input-error (simple-error)
  ()
  (:documentation "An expected refusal of caller input, such as a path outside the project.
The tool boundary can report it to the caller without treating an unexpected
SIMPLE-ERROR from the same operation as a validation failure."))

(defun reject-input (control &rest arguments)
  "Signal INPUT-ERROR with the supplied format control and arguments."
  (error 'input-error :format-control control :format-arguments arguments))
