;;;; scripts/v4-baseline/rpc-count.lisp
;;;;
;;;; Count the worker RPCs, and time each tools/call, through the real stdio
;;;; loop with the worker pool on.  The project root is the checkout of
;;;; cl-mcp itself, so the fixtures under tests/fixtures/ are inside it.
;;;; BASELINE_OUT names a directory for the raw replies and the fixture FASLs.
;;;;
;;;; The proxy caches WORKER-RPC's function object, and SBCL's FDEFINITION
;;;; returns a function without its encapsulations, so the counter wraps the
;;;; cached object itself once the proxy has filled it in.
;;;;
;;;; The fixtures are compiled under WITH-COMPILATION-UNIT :SOURCE-NAMESTRING:
;;;; COMPILE-FILE run from repl-eval otherwise records "repl-eval" as their
;;;; source, and every clos-describe entry would read as unverified.

(defpackage #:cl-mcp/scripts/v4-baseline/rpc-count
  (:use #:cl))

(in-package #:cl-mcp/scripts/v4-baseline/rpc-count)

(asdf:load-system "cl-mcp")

(defvar *current* nil "The id of the tools/call being handled.")

(defvar *rpcs* (make-hash-table) "Call id -> worker methods, newest first.")

(defvar *elapsed* (make-hash-table) "Call id -> seconds spent in the handler.")

(defun now ()
  "Wall-clock seconds as a double-float."
  (/ (get-internal-real-time) (float internal-time-units-per-second 1d0)))

(defun install-counters ()
  "Time each tools/call and record the worker methods it sends."
  (sb-int:encapsulate 'cl-mcp/src/protocol::handle-tools-call 'v4-baseline
                      (lambda (function state id params)
                        (let ((*current* id) (start (now)))
                          (prog1 (funcall function state id params)
                            (setf (gethash id *elapsed*) (- (now) start))))))
  (sb-int:encapsulate 'cl-mcp/src/proxy::%ensure-cached-bindings 'v4-baseline
                      (lambda (function)
                        (prog1 (funcall function)
                          (let ((original cl-mcp/src/proxy::%cached-worker-rpc%))
                            (unless (get 'v4-baseline 'wrapped)
                              (setf (get 'v4-baseline 'wrapped) t
                                    cl-mcp/src/proxy::%cached-worker-rpc%
                                    (lambda (worker method &rest rest)
                                      (when *current*
                                        (push method (gethash *current* *rpcs*)))
                                      (apply original worker method rest)))))))))

(defparameter *root* (asdf:system-source-directory "cl-mcp"))

(defparameter *out*
  (uiop:ensure-directory-pathname
   (or (uiop:getenv "BASELINE_OUT") (error "Set BASELINE_OUT to a directory."))))

(defun obj (&rest plist)
  "A JSON object from alternating string keys and values."
  (let ((table (make-hash-table :test #'equal)))
    (loop for (key value) on plist by #'cddr
          do (setf (gethash key table) value))
    table))

(defun fixture (relative)
  "The native namestring of RELATIVE under tests/fixtures/ of the checkout."
  (uiop:native-namestring (merge-pathnames relative (merge-pathnames "tests/fixtures/" *root*))))

(defun compile-form (relative fasl)
  "Source text that compiles and loads a fixture with its real source namestring."
  (format nil "(with-compilation-unit (:override t :source-namestring ~S) ~
               (load (compile-file ~S :output-file ~S)))"
          (fixture relative) (fixture relative)
          (uiop:native-namestring (merge-pathnames fasl *out*))))

(defun measured-calls ()
  "(id tool arguments expected) for each measured call, in order.
EXPECTED is how the reply text of a successful call starts.  Several tools
answer a failure (a package that does not exist, an error in repl-eval)
without isError, so the opening is what tells a measurement from a failure;
a revision that rewords these openings makes the script fail, not mismeasure."
  (list
   (list 10 "fs-set-project-root" (obj "path" (uiop:native-namestring *root*))
         "Project root set to")
   (list 11 "repl-eval" (obj "code" "(+ 1 2)") "3")
   (list 12 "repl-eval"
         (obj "code" (format nil "(progn ~A ~A :ok)"
                             (compile-form "clos-fixture.lisp" "clos-fixture.fasl")
                             (compile-form "xref-via-macro/fixture.lisp" "xref-fixture.fasl"))
              "timeout_seconds" 300)
         ":ok")
   (list 13 "load-system" (obj "system" "local-time" "timeout_seconds" 300)
         "System local-time loaded successfully")
   (list 20 "clos-describe" (obj "symbol" "cl-mcp-clos-fixture::shape")
         "Class CL-MCP-CLOS-FIXTURE:SHAPE")
   (list 21 "clos-describe" (obj "symbol" "cl-mcp-clos-fixture::area")
         "Generic function CL-MCP-CLOS-FIXTURE:AREA")
   (list 22 "clos-describe" (obj "symbol" "local-time:timestamp")
         "Class LOCAL-TIME:TIMESTAMP")
   (list 30 "code-find-references" (obj "symbol" "cl-mcp-via-macro-fixture::probe-target")
         "CL-MCP-VIA-MACRO-FIXTURE::PROBE-TARGET (function)")
   (list 31 "code-find-references" (obj "symbol" "cl-mcp-via-macro-fixture::with-probe")
         "CL-MCP-VIA-MACRO-FIXTURE::WITH-PROBE (macro)")
   (list 32 "code-find-references" (obj "symbol" "cl-mcp-clos-fixture::area")
         "CL-MCP-CLOS-FIXTURE:AREA (generic-function)")
   (list 33 "code-find-references"
         (obj "symbol" "local-time:timestamp-to-unix" "project_only" yason:false)
         "LOCAL-TIME:TIMESTAMP-TO-UNIX (function)")
   (list 40 "lisp-macroexpand"
         (obj "path" "tests/fixtures/xref-via-macro/fixture.lisp" "form_type" "defun"
              "form_name" "probe-macro-caller" "sub_form" "with-probe")
         "lisp-macroexpand (")))

(defun request-line (object)
  "OBJECT encoded as one JSON line."
  (with-output-to-string (stream)
    (yason:encode object stream)))

(defun call-label (arguments)
  "A short label for a call's arguments."
  (let ((label (or (gethash "symbol" arguments) (gethash "code" arguments)
                   (gethash "system" arguments) (gethash "path" arguments) "")))
    (subseq label 0 (min 60 (length label)))))

(defun count-substring (needle haystack)
  "How many times NEEDLE occurs in HAYSTACK."
  (loop for start = 0 then (+ found (length needle))
        for found = (search needle haystack :start2 start)
        while found count t))

(defun scanned-files (text)
  "The N of code-find-references' \"source scan: N files\" in TEXT, or - when absent."
  (let* ((marker "source scan: ")
         (start (search marker text)))
    (if start
        (let ((digits-start (+ start (length marker))))
          (subseq text digits-start
                  (or (position-if-not #'digit-char-p text :start digits-start)
                      (length text))))
        "-")))

(defun reply-texts (replies)
  "A table from each reply id in REPLIES, one JSON object per line, to (TEXT . ERROR-P).
ERROR-P is true for a JSON-RPC error and for a tool result with isError true."
  (let ((texts (make-hash-table)))
    (with-input-from-string (stream replies)
      (loop for line = (read-line stream nil)
            while line
            for reply = (and (plusp (length line)) (char= (char line 0) #\{)
                             (ignore-errors (yason:parse line)))
            for result = (and reply (gethash "result" reply))
            for content = (and (hash-table-p result) (gethash "content" result))
            when (and reply (gethash "error" reply))
              do (setf (gethash (gethash "id" reply) texts)
                       (cons (princ-to-string (gethash "message" (gethash "error" reply) ""))
                             t))
            when (and content (plusp (length content)))
              do (setf (gethash (gethash "id" reply) texts)
                       (cons (gethash "text" (elt content 0) "")
                             (eq (gethash "isError" result) t)))))
    texts))

(defun main ()
  "Run the measured calls through one stdio session and print one RPC line each.
Exit with status 1 when any call failed or went uncounted, 0 otherwise."
  (install-counters)
  (let* ((calls (measured-calls))
         (lines (append
                 (list (request-line
                        (obj "jsonrpc" "2.0" "id" 0 "method" "initialize"
                             "params" (obj "protocolVersion" "2025-11-25"
                                           "capabilities" (obj)
                                           "clientInfo" (obj "name" "v4-baseline"
                                                             "version" "0"))))
                       (request-line (obj "jsonrpc" "2.0" "method" "notifications/initialized")))
                 (loop for (id tool arguments nil) in calls
                       collect (request-line
                                (obj "jsonrpc" "2.0" "id" id "method" "tools/call"
                                     "params" (obj "name" tool "arguments" arguments))))))
         (output (make-string-output-stream)))
    (cl-mcp:run :transport :stdio
                :in (make-string-input-stream (format nil "~{~A~%~}" lines))
                :out output
                :worker-pool t)
    (let ((replies (get-output-stream-string output)))
      (with-open-file (stream (merge-pathnames "rpc-replies.jsonl" *out*)
                              :direction :output :if-exists :supersede)
        (write-string replies stream))
      (let ((texts (reply-texts replies))
            (ok t))
        (loop for (id tool arguments expected) in calls
              for (text . error-p) = (gethash id texts (cons nil t))
              for rpcs = (reverse (gethash id *rpcs*))
              do (format t "~&RPC ~D ~A ~A rpcs=~D~{ ~A~} ~,2Fs guard=~D unverified=~D ~
                            mismatched=~D scanned=~A~%"
                         id tool (call-label arguments)
                         (length rpcs) rpcs
                         (gethash id *elapsed* -1)
                         (count-substring "[guard:" (or text ""))
                         (count-substring "[unverified" (or text ""))
                         (count-substring "[mismatched" (or text ""))
                         (scanned-files (or text "")))
                 ;; A failed call must not pass for a measurement: its RPC count
                 ;; and time describe the failure, not the tool.  Every call but
                 ;; fs-set-project-root runs in the worker, so zero RPCs there
                 ;; means the counter missed it.
                 (cond (error-p
                        (setf ok nil)
                        (format t "~&RPC_ERROR ~D ~A: ~A~%" id tool
                                (if text
                                    (subseq text 0 (min 200 (length text)))
                                    "no reply")))
                       ((not (and text (eql 0 (search expected text))))
                        (setf ok nil)
                        (format t "~&RPC_ERROR ~D ~A: expected a reply starting ~S, got ~S~%"
                                id tool expected
                                (subseq text 0 (min 200 (length text)))))
                       ((and (null rpcs) (string/= tool "fs-set-project-root"))
                        (setf ok nil)
                        (format t "~&RPC_ERROR ~D ~A: no worker RPC was counted~%"
                                id tool))))
        (uiop:quit (if ok 0 1))))))

(main)

(uiop:quit)
