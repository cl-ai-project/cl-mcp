(defpackage #:cl-mcp/tests/coalton-edit-test
  (:use #:cl #:rove)
  (:import-from #:cl-mcp/ext/coalton/edit #:edit-source #:%commit)
  (:import-from #:cl-mcp/ext/coalton/process #:analyze-snapshot #:*source-deadline* #:deadline-after)
  (:import-from #:cl-mcp/ext/coalton/parent #:dispatch-tool)
  (:import-from #:cl-mcp/src/tools/registry #:get-tool-handler)
  (:import-from #:cl-mcp/src/state #:*current-session-id* #:make-state)
  (:import-from #:cl-mcp/src/inline-cancel #:cancel-inline-request #:inline-request-cancelled)
  (:import-from #:cl-mcp/src/lisp-edit-form-core #:edit-guard-conflict-error)
  (:import-from #:cl-mcp/src/source-snapshot #:read-source-snapshot)
  (:import-from #:cl-mcp/src/project-root #:*project-root*)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht))

(in-package #:cl-mcp/tests/coalton-edit-test)

(defun %example (function)
  (let* ((root (uiop:ensure-directory-pathname
                (sb-posix:mkdtemp
                 (uiop:native-namestring
                  (merge-pathnames "cl-mcp-coalton-test-XXXXXX"
                                   (uiop:temporary-directory))))))
         (*project-root* root)
         (path (merge-pathnames "sample.ct" root))
         (source (format nil
                         "(defpackage #:sample (:use #:cl #:coalton))~%~
                          (in-package #:sample)~%~
                          (coalton:coalton-toplevel~%~
                          ~2T(coalton:define one [1]) ; keep this~%~
                          ~2T(coalton:define two [2]))~%")))
    (unwind-protect
         (progn
           (with-open-file (stream path :direction :output)
             (write-string source stream))
           (funcall function path source))
      (uiop:delete-directory-tree root :validate t))))

(deftest coalton-edit-forbids-multiple-replacements
  (%example
   (lambda (path source)
     (ok (signals
          (edit-source "lisp-edit-form" path 101
                       (make-ht "file_path" "sample.ct" "form_type" "define"
                                "form_name" "one" "operation" "replace"
                                "content" "(coalton:define one [3]) (coalton:define three [4])"))))
     (ok (equal source (uiop:read-file-string path))))))

(deftest coalton-patches-are-transactional
  (%example
   (lambda (path source)
     (ok (signals
          (edit-source "lisp-patch-form" path 102
                       (make-ht "file_path" "sample.ct"
                                "patches"
                                (vector (make-ht "form_type" "define" "form_name" "one"
                                                 "old_text" "[1]" "new_text" "[3]")
                                        (make-ht "form_type" "define" "form_name" "two"
                                                 "old_text" "[42]" "new_text" "[4]"))))))
     (ok (equal source (uiop:read-file-string path)))
     (ok (hash-table-p
          (edit-source "lisp-patch-form" path 103
                       (make-ht "file_path" "sample.ct" "form_type" "define"
                                "form_name" "one" "old_text" "[1]" "new_text" "[3]"))))
     (ok (search "(coalton:define one [3]) ; keep this" (uiop:read-file-string path))))))

(deftest coalton-edit-preserves-crlf-and-reader-conditional
  (%example
   (lambda (path source)
     (declare (ignore source))
     (let* ((newline (coerce '(#\Return #\Newline) 'string))
            (opening "(coalton:define one")
            (text (format nil "(defpackage #:sample (:use #:cl #:coalton))~A~
                               (in-package #:sample)~A~
                               (coalton:coalton-toplevel~A~
                               ~2T#+(and) ~A [ƒx.x #|é|#]) ; keep this~A~
                               ~2T(coalton:define two [2]))~A"
                          newline newline newline opening newline newline)))
       (with-open-file (stream path :direction :output :external-format :utf-8
                                    :if-exists :supersede)
         (write-string text stream))
       (edit-source "lisp-edit-form" path 104
                    (make-ht "file_path" "sample.ct" "form_type" "define"
                             "form_name" "#+(and) one" "operation" "replace"
                             "content" (format nil "~A~%    [ƒx.x #|東京|#])" opening)))
       (let ((saved (uiop:read-file-string path :external-format :utf-8)))
         (ok (= (count #\Newline saved) (count #\Return saved)))
         (ok (search (format nil "#+(and) ~A~A    [ƒx.x #|東京|#]) ; keep this"
                             opening newline)
                     saved))
         (ok (search (format nil "~A  (coalton:define two [2]))~A" newline newline) saved)))))))

(deftest coalton-concurrent-publication-checks-snapshot
  (%example
   (lambda (path source)
     (let ((snapshot (read-source-snapshot path))
           (root *project-root*))
       (flet ((attempt (suffix)
                (let ((*project-root* root))
                  (handler-case
                      (%commit path "sample.ct" snapshot (concatenate 'string source suffix))
                    (edit-guard-conflict-error () :conflict)))))
         (let* ((left (sb-thread:make-thread (lambda () (attempt "; left"))))
                (right (sb-thread:make-thread (lambda () (attempt "; right"))))
                (outcomes (list (sb-thread:join-thread left) (sb-thread:join-thread right)))
                (saved (uiop:read-file-string path)))
           (ok (= 1 (count :conflict outcomes)))
           (ok (or (equal saved (concatenate 'string source "; left"))
                   (equal saved (concatenate 'string source "; right"))))))))))

(deftest coalton-replacement-cannot-comment-out-a-sibling
  (%example
   (lambda (path source)
     (declare (ignore source))
     (let ((text (format nil "(defpackage #:sample (:use #:cl #:coalton))~%~
                              (in-package #:sample)~%~
                              (coalton:coalton-toplevel~%~
                              ~2T(define one 1) (define-instance (Eq Demo) (define (== a b) True))~%~
                              )~%")))
       (with-open-file (stream path :direction :output :if-exists :supersede)
         (write-string text stream))
       (ok (signals (edit-source "lisp-edit-form" path 107
                                 (make-ht "file_path" "sample.ct" "form_type" "define"
                                          "form_name" "one" "operation" "replace"
                                          "content" "(define one 2) ;"))))
       (ok (equal text (uiop:read-file-string path)))))))

(deftest coalton-analysis-cancellation-keeps-the-caller-running
  (%example
   (lambda (path source)
     (declare (ignore source))
     (let* ((snapshot (read-source-snapshot path))
            (root *project-root*)
            (session (symbol-name (gensym "COALTON-CANCEL-")))
            (id 108)
            (request
              (sb-thread:make-thread
               (lambda ()
                 (let ((*project-root* root)
                       (*current-session-id* session)
                       (*source-deadline* (deadline-after 3)))
                   (handler-case (analyze-snapshot snapshot id)
                     (inline-request-cancelled () :cancelled)))))))
       (unwind-protect
            (progn
              (ok (loop repeat 100
                        when (cancel-inline-request session id) return t
                        do (sleep 0.01)))
              (ok (eq :cancelled (sb-thread:join-thread request :timeout 4 :default :timed-out))))
         (when (sb-thread:thread-alive-p request)
           (cancel-inline-request session id)
           (sb-thread:join-thread request :default :aborted)))))))

(deftest mixed-edits-keep-common-lisp-and-coalton-targets-distinct
  (%example
   (lambda (path source)
     (declare (ignore path source))
     (let ((mixed (merge-pathnames "mixed.lisp" *project-root*))
            (config (merge-pathnames ".cl-mcp/coalton.json" *project-root*))
            (original
              (format nil "(defpackage #:mixed (:use #:cl))~%(in-package #:mixed)~%~
                           (mixed::define value 11)~%~
                           (progn (mixed::define wrapped 88))~%~
                           (coalton:coalton-toplevel (coalton:define value 22)~%~
                           ~2T(coalton:define wrapped 99))~%"))
            (state (make-state)))
       (ensure-directories-exist config)
       (with-open-file (stream config :direction :output)
         (write-string "{\"version\":1,\"additional_sources\":[\"mixed.lisp\"]}" stream))
       (with-open-file (stream mixed :direction :output)
         (write-string original stream))
       (flet ((edit (type content &optional (name "value"))
                (dispatch-tool (get-tool-handler "lisp-edit-form") state 109 "lisp-edit-form"
                               (make-ht "file_path" "mixed.lisp" "form_type" type
                                        "form_name" name "operation" "replace"
                                        "content" content))))
         (ok (gethash "error" (edit "define" "(coalton:define value 33)")))
         (ok (gethash "error" (edit "define" "(coalton:define wrapped 33)" "wrapped")))
         (ok (equal original (uiop:read-file-string mixed)))
         (ok (gethash "result" (edit "mixed::define" "(mixed::define value 44)")))
         (ok (search "(mixed::define value 44)" (uiop:read-file-string mixed)))
         (ok (search "(coalton:define value 22)" (uiop:read-file-string mixed)))
         (ok (gethash "result" (edit "coalton:define" "(coalton:define value 55)"))))
       (let* ((before (uiop:read-file-string mixed))
              (patches
                (vector (make-ht "form_type" "coalton:define" "form_name" "value"
                                 "old_text" "55" "new_text" "66")
                        (make-ht "form_type" "mixed::define" "form_name" "value"
                                 "old_text" "66" "new_text" "77")))
              (response
                (dispatch-tool (get-tool-handler "lisp-patch-form") state 110 "lisp-patch-form"
                               (make-ht "file_path" "mixed.lisp" "patches" patches))))
         (ok (gethash "error" response))
         (ok (equal before (uiop:read-file-string mixed))))))))
