(defpackage #:cl-mcp/tests/fixtures/extension-parent
  (:use #:cl)
  (:import-from #:cl-mcp/server #:define-tool #:register-tool-group-instructions
                #:with-proxy-dispatch)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht #:result #:text-content))

(in-package #:cl-mcp/tests/fixtures/extension-parent)

(register-tool-group-instructions :fixture-extension "Use fixture-greet to greet this session.")

(define-tool "fixture-greet"
  :group :fixture-extension
  :description "Greet the session running this extension."
  :args ()
  :body
  (with-proxy-dispatch (id "worker/fixture-greet" (or args (make-ht)))
    (result id (make-ht "content" (text-content "hello from attached Lisp")))))
