;;;; tests/session-sources-test.lisp
;;;; Registered in tests.lisp via *process-tier-suites* because this starts real workers.

(defpackage #:cl-mcp/tests/session-sources-test
  (:use #:cl)
  (:import-from #:rove #:deftest #:ok #:ng #:skip)
  (:import-from #:cl-mcp/tests/test-helpers #:with-pool #:spawn-available-p)
  (:import-from #:cl-mcp/tests/client-json #:parse)
  (:import-from #:cl-mcp/src/protocol #:process-json-line #:make-state)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:import-from #:cl-mcp/src/tools/repl-session #:close-repl-sessions)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/state #:*current-session-id*)
  (:import-from #:cl-mcp/src/pool #:find-session-worker #:get-or-assign-worker)
  (:import-from #:cl-mcp/src/proxy #:*use-worker-pool*))

(in-package #:cl-mcp/tests/session-sources-test)

(defun %call (state name &rest args)
  (let* ((params (make-ht "name" name "arguments" (apply #'make-ht args)))
         (request (make-ht "jsonrpc" "2.0" "id" 1 "method" "tools/call" "params" params))
         (line (with-output-to-string (out) (yason:encode request out)))
         (reply (parse (process-json-line line state))))
    (or (gethash "result" reply)
        (error "Tool ~A failed: ~A" name (gethash "message" (gethash "error" reply))))))

(defun %text (reply)
  (gethash "text" (aref (gethash "content" reply) 0)))

(defun %call-with-dependency (thunk)
  ;; A subdirectory of the checkout would already be readable through
  ;; cl-mcp's own ASDF registration. Use fresh sibling directories instead.
  (uiop:with-temporary-file (:pathname marker)
    (let ((root (merge-pathnames (format nil "~A-sources/" (pathname-name marker))
                                 (uiop:temporary-directory))))
      (when (probe-file root) (error "Fixture directory already exists: ~A" root))
      (flet ((write-source (name text)
               (let ((path (merge-pathnames name root)))
                 (ensure-directories-exist path)
                 (with-open-file (out path :direction :output :if-exists :error)
                   (write-line text out))
                 (truename path))))
        (unwind-protect
             (let ((definition (write-source "dependency/cl-mcp-fixture-276.asd"
                                 "(asdf:defsystem \"cl-mcp-fixture-276\"
                                    :components ((:file \"dep\")))"))
                   (failing (write-source "dependency-other/fails-276.asd"
                              "(asdf:defsystem \"fails-276\"
                                 :depends-on (\"cl-mcp-missing-276\"))"))
                   (source (write-source "dependency/dep.lisp"
                             "(in-package #:cl-user)
(defun fixture-276-probe () :loaded)"))
                   (private (write-source "dependency-other/private.lisp"
                              "(defun fixture-276-private () :private)"))
                   (link (merge-pathnames "dependency/out.lisp" root))
                   (*project-root* (truename (ensure-directories-exist
                                              (merge-pathnames "app/" root)))))
               (sb-posix:symlink (uiop:native-namestring private) (uiop:native-namestring link))
               (funcall thunk definition failing (uiop:native-namestring source)
                        (uiop:native-namestring link) (uiop:native-namestring private)))
          (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))))

(deftest dependency-reads-follow-the-session-worker
  (if (not (spawn-available-p))
      (skip "worker process unavailable")
      (%call-with-dependency
       (lambda (asd failing source link private)
         (let* ((*use-worker-pool* t)
                (*current-session-id* "source-owner")
                (state (make-state))
                (directory (uiop:native-namestring (uiop:pathname-directory-pathname asd)))
                (system "cl-mcp-fixture-276"))
           (setf (cl-mcp/src/state:protocol-version state) "2025-11-25")
           (flet ((read-source (&rest args)
                    (apply #'%call state "lisp-read-file" "path" source args))
                  (grep ()
                    (%call state "clgrep-search" "path" directory "pattern" "fixture-276-"))
                  (denied (reply)
                    (ok (gethash "isError" reply) (%text reply))))
             (with-pool ()
               (unwind-protect
                    (progn
                      (dolist (denial (list (read-source) (grep)
                                            (%call state "fs-list-directory" "path" directory)))
                        (denied denial)
                        (ok (search "load-system" (%text denial)) (%text denial)))
                      (denied (%call state "lisp-check-parens" "path" source))
                      (ng (find-session-worker *current-session-id*))
                      (ng (gethash "isError"
                                   (%call state "repl-eval" "code"
                                          (format nil "(progn (asdf:load-asd ~S) ~
                                                       (asdf:load-asd ~S))" asd failing))))
                      (denied (read-source))
                      (let ((load (%call state "load-system" "system" system)))
                        (ok (equal "loaded" (gethash "status" load)) (%text load))
                        (ng (gethash "_registered_source_directory" load))
                        (ok (equal (uiop:native-namestring asd) (gethash "resolved_asd" load))))
                      (ok (search "fixture-276-probe" (%text (read-source))))
                      (ok (search "fixture-276-probe"
                                  (%text (%call state "fs-read-file" "path" source))))
                      (ok (gethash "ok" (%call state "lisp-check-parens" "path" source)))
                      (let ((entries (%call state "fs-list-directory" "path" directory)))
                        (flet ((listed (name)
                                 (find name (gethash "entries" entries)
                                       :key (lambda (entry) (gethash "name" entry))
                                       :test #'equal)))
                          (ok (listed "dep.lisp") (%text entries))
                          (ok (listed "out.lisp") (%text entries))
                          (ng (listed "private.lisp") (%text entries))))
                      (let ((result (grep)))
                        (ok (eql 1 (gethash "count" result)) (%text result))
                        (ok (search "fixture-276-probe" (%text result)))
                        (ng (search "fixture-276-private" (%text result))))
                      (let ((failed (%call state "load-system" "system" "fails-276")))
                        (ok (equal "error" (gethash "status" failed)) (%text failed)))
                      (denied (%call state "fs-read-file" "path" private))
                      (denied (%call state "fs-read-file" "path" link))
                      (denied (%call state "fs-write-file" "path" "../dependency/new.txt"
                                     "content" "unwanted"))
                      (ng (probe-file (merge-pathnames "new.txt" asd)))
                      (denied (%call state "lisp-patch-form" "file_path" source
                                     "form_type" "defun" "form_name" "fixture-276-probe"
                                     "old_text" ":loaded" "new_text" ":changed"))
                      (ok (search ":loaded" (uiop:read-file-string source)))
                      (ng (asdf:registered-system system))
                      ;; LOAD-SYSTEM canonicalizes names. A differently cased
                      ;; failure must revoke the same entry, and a success must
                      ;; grant it again.
                      (ng (gethash "isError"
                                   (%call state "repl-eval" "code"
                                          (format nil "(asdf:clear-system ~S)" system))))
                      (let ((failed (%call state "load-system" "system" (string-upcase system))))
                        (ok (equal "error" (gethash "status" failed)) (%text failed)))
                      (denied (read-source))
                      (ng (gethash "isError"
                                   (%call state "repl-eval" "code"
                                          (format nil "(asdf:load-asd ~S)" asd))))
                      (let ((again (%call state "load-system" "system"
                                          (string-capitalize system))))
                        (ok (equal "loaded" (gethash "status" again)) (%text again))
                        (ok (equal system (gethash "system" again))))
                      (ok (search "fixture-276-probe" (%text (read-source))))
                      (let ((*current-session-id* "source-neighbor"))
                        (denied (read-source))
                        (denied (grep))
                        (denied (%call state "fs-list-directory" "path" directory))
                        (denied (%call state "lisp-check-parens" "path" source))
                        (ng (find-session-worker *current-session-id*)))
                      (denied (read-source "agent_id" "source-agent"))
                      (let ((first (find-session-worker *current-session-id*)))
                        (ng (gethash "isError" (%call state "pool-kill-worker")))
                        (denied (read-source))
                        (ng (find-session-worker *current-session-id*))
                        (ng (eq first (get-or-assign-worker *current-session-id*)))
                        (denied (read-source))
                        (denied (grep))))
                 (close-repl-sessions state)))))))))
