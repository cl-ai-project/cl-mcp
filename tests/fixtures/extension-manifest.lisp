(defpackage #:cl-mcp/tests/fixtures/extension-manifest
  (:use #:cl)
  (:import-from #:cl-mcp/extensions #:register-extension))

(in-package #:cl-mcp/tests/fixtures/extension-manifest)

(register-extension :fixture-extension
                    :parent-system "cl-mcp/tests/fixtures/extension-parent"
                    :tools '("fixture-greet")
                    :worker-system "cl-mcp/tests/fixtures/extension-worker"
                    :worker-methods '("worker/fixture-greet"))
