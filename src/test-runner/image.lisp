;;;; src/test-runner/image.lisp
;;;; Compare names, never function objects, across two different Lisp images.

(defpackage #:cl-mcp/src/test-runner/image
  (:use #:cl)
  (:import-from #:cl-mcp/src/code-core #:%ensure-sb-introspect)
  (:import-from #:cl-mcp/src/test-runner/detection #:%transitive-dependency-names)
  (:import-from #:cl-mcp/src/tools/helpers #:make-ht)
  (:import-from #:cl-mcp/src/utils/fasls #:registered-source-owners)
  (:import-from #:cl-mcp/src/utils/project-files #:registered-system-source)
  (:export #:test-image #:compare-test-image #:unavailable-drift #:write-drift))

(in-package #:cl-mcp/src/test-runner/image)

(declaim (optimize (safety 3) (debug 2)))

(defun unavailable-drift (reason)
  "Say why there is no comparison. An absent baseline is not a clean bill of health."
  (make-ht "status" "unavailable" "reason" reason))

(defun %project-packages (system)
  ;; Observe the image, including a package whose defining file has been
  ;; edited or removed. Reading the files here could intern symbols in it.
  (let ((owners (registered-source-owners system))
        (introspect (%ensure-sb-introspect)))
    (unless introspect (error "Package source information is unavailable."))
    (loop for package in (list-all-packages)
          for name = (package-name package)
          when (and name
                    (some (lambda (source)
                            (let ((path (uiop:symbol-call introspect
                                                          "DEFINITION-SOURCE-PATHNAME" source)))
                              (and path (eq :project (gethash (namestring path) owners)))))
                          (uiop:symbol-call introspect "FIND-DEFINITION-SOURCES-BY-NAME"
                                            (make-symbol name) :package)))
            collect name)))

(defun %name (string)
  ;; Quote literal case, whitespace and colons independently of the current
  ;; package's nicknames and of the symbol's export status.
  (write-to-string (make-symbol string) :gensym nil))

(defun %qualified (symbol)
  (let ((home (symbol-package symbol)))
    (format nil "~A::~A" (if home (%name (package-name home)) "#")
            (%name (symbol-name symbol)))))

(defun %specializer (specializer)
  (if (typep specializer 'sb-mop:eql-specializer)
      (let ((value (sb-mop:eql-specializer-object specializer)))
        (format nil "(EQL ~A)"
                (typecase value
                  (symbol (%qualified value))
                  ((or character number) (prin1-to-string value))
                  ;; Never invoke a user's printer to identify an opaque object.
                  (t "<object>"))))
      (let ((name (class-name specializer)))
        (if name (%qualified name) "<anonymous>"))))

(defun %signatures (names)
  (let ((functions nil) (macros nil) (methods nil) (exports nil) (uses nil))
    (with-standard-io-syntax
      (let ((*print-readably* nil))
        (flet ((note (name key)
                 (when (fboundp key)
                   (push name functions)
                   (let ((fn (fdefinition key)))
                     (when (typep fn 'generic-function)
                       (dolist (method (sb-mop:generic-function-methods fn))
                         (push (format nil "~A ~{~A ~}(~{~A~^ ~})" name
                                       (mapcar #'%qualified (method-qualifiers method))
                                       (mapcar #'%specializer
                                               (sb-mop:method-specializers method)))
                               methods)))))))
          (map nil
               (lambda (name)
                 (let ((package (find-package name)))
                   (when package
                     (dolist (used (package-use-list package))
                       (push (format nil "~A uses ~A" (%name name) (%name (package-name used)))
                             uses))
                     (do-external-symbols (s package)
                       (push (format nil "~A::~A" (%name name) (%name (symbol-name s))) exports))
                     (do-symbols (s package)
                       (when (eq (symbol-package s) package)
                         (let ((key (%qualified s)))
                           (if (macro-function s) (push key macros) (note key s))
                           (note (format nil "(SETF ~A)" key) (list 'setf s))))))))
               names))))
    (make-ht "functions" (coerce functions 'vector) "macros" (coerce macros 'vector)
             "methods" (coerce methods 'vector) "exports" (coerce exports 'vector)
             "uses" (coerce uses 'vector))))

(defun %source (system)
  (let ((asd (or (registered-system-source system)
                 (registered-system-source (asdf:primary-system-name system)))))
    (and asd (uiop:native-namestring asd))))

(defun test-image (system)
  "Snapshot the live project's packages under the load lock, without loading SYSTEM."
  (let* ((names (%project-packages system))
         (image (%signatures names)))
    (setf (gethash "packages" image) (coerce names 'vector)
          (gethash "systems" image) (coerce (asdf:already-loaded-systems) 'vector)
          (gethash "source" image) (%source system))
    image))

(defparameter *fields* '("functions" "macros" "methods" "exports" "uses" "systems"))

(defun %only-in-image (live saved)
  (let ((seen (make-hash-table :test 'equal)))
    (map nil (lambda (name) (setf (gethash name seen) t)) saved)
    (sort (remove-if (lambda (name) (gethash name seen)) (coerce live 'list)) #'string<)))

(defun compare-test-image (system image bootstrap)
  "Compare IMAGE with this worker immediately after loading SYSTEM, before running tests.
BOOTSTRAP lists systems the unbound worker started with, outside the user's control."
  (when (gethash "reason" image) (return-from compare-test-image image))
  (when (and (gethash "source" image)
             (not (equal (%source system) (gethash "source" image))))
    (return-from compare-test-image (unavailable-drift "Different ASDF definitions.")))
  (let* ((names (gethash "packages" image))
         (saved (%signatures names))
         (report (make-ht "status" "compared" "packages_checked" (length names))))
    (setf (gethash "systems" saved)
          (list* system (asdf:primary-system-name system)
                 (append bootstrap (%transitive-dependency-names system :max-systems nil))))
    (dolist (field *fields* report)
      (let* ((extra (%only-in-image (gethash field image) (gethash field saved)))
             (count (length extra)))
        (setf (gethash field report)
              (map 'vector (lambda (s) (if (> (length s) 500)
                                           (concatenate 'string (subseq s 0 497) "...") s))
                   (subseq extra 0 (min 20 count))))
        (when (> count 20)
          (setf (gethash (concatenate 'string field "_omitted") report) (- count 20)))))))

(defun write-drift (stream report)
  "Write the bounded comparison to STREAM for clients showing only text."
  (if (gethash "reason" report)
      (format stream "~&Image comparison unavailable. ~A~%" (gethash "reason" report))
      (progn
        (format stream "~&Image-only names (~D project package~:P checked) and extra systems:~%"
                (gethash "packages_checked" report))
        (dolist (field *fields*)
          (let ((entries (gethash field report)))
            (when (plusp (length entries))
              (format stream "  ~A: ~{~A~^, ~}~@[ (~D more)~]~%" field
                      (coerce entries 'list)
                      (gethash (concatenate 'string field "_omitted") report))))))))
