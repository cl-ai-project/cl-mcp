;;;; src/utils/file-discovery.lisp

(defpackage #:cl-mcp/src/utils/file-discovery
  (:use #:cl)
  (:import-from #:cl-ppcre #:create-scanner)
  (:export #:collect-target-files
           #:target-file-p
           #:path-ignored-p
           #:root-ignore-patterns
           #:glob-to-regex))

(in-package #:cl-mcp/src/utils/file-discovery)

(defun posix-class-members (name)
  "Return the regex class members a gitignore [:NAME:] stands for, as git's
wildmatch reads them in the C locale, or NIL for a name it does not know."
  (let ((tab (string #\Tab)) (newline (string #\Newline)))
    (cond ((string= name "alpha") "a-zA-Z")
          ((string= name "digit") "0-9")
          ((string= name "alnum") "a-zA-Z0-9")
          ((string= name "upper") "A-Z")
          ((string= name "lower") "a-z")
          ((string= name "xdigit") "0-9A-Fa-f")
          ((string= name "blank") (concatenate 'string " " tab))
          ;; git's own isspace: no vertical tab or form feed.
          ((string= name "space") (concatenate 'string " " tab newline (string #\Return)))
          ((string= name "punct") "!-/:-@\\[-`{-~")
          ((string= name "graph") "!-~")
          ((string= name "print") " -~")
          ((string= name "cntrl") "\\x00-\\x1f\\x7f"))))

(defun glob-to-regex (pattern)
  "Convert a gitignore glob PATTERN to a regular expression string, matched with
SCAN against a path relative to the root.  Handles *, ?, **, [...] classes ([!...]
and [^...] negated, [:name:] inside one, POSIX-CLASS-MEMBERS; an unknown name
makes the pattern match nothing, as in git) and a backslash that makes the next
character literal.
As git does, the pattern matches a path whole -- the path itself, a directory's
ending in a slash, not what is under it (PATH-IGNORED-P judges that by its
directories) -- with whole components: a slash at its start or in its middle
anchors it to the root, otherwise it matches at any depth, and a trailing slash
matches a directory only.  Matching the bare text anywhere would leave out
src/catalog.lisp for the pattern log.  A component that is a lone * matches a
non-empty one, as every component is, and a trailing /** at least one character:
gen/* and gen/** match what is in gen/, not gen/ itself."
  (let* ((len (length pattern))
         (directory-p (and (> len 0) (char= (char pattern (1- len)) #\/)))
         (body (string-left-trim "/" (if directory-p (subseq pattern 0 (1- len)) pattern)))
         (anchored-p (or (and (> len 0) (char= (char pattern 0) #\/))
                         (find #\/ body)))
         (result (make-array 0 :element-type 'character :fill-pointer 0 :adjustable t))
         (i 0)
         (never nil)
         (body-len (length body)))
    (labels ((emit (string)
               (loop for c across string do (vector-push-extend c result)))
             (emit-literal (char)
               (when (find char ".+*?^$(){}[]|\\")
                 (vector-push-extend #\\ result))
               (vector-push-extend char result))
             (class-end (start)
               ;; The index of the ] closing a class whose [ is at START, or NIL.
               ;; A ] first in the class, after any !/^, is one of its members.
               (let ((j (1+ start)))
                 (when (and (< j body-len) (find (char body j) "!^"))
                   (incf j))
                 (when (and (< j body-len) (char= (char body j) #\]))
                   (incf j))
                 ;; A \ escapes the member after it, a ] included, and the ]
                 ;; of a [:name:] inside closes only that.
                 (loop while (< j body-len)
                       do (cond ((char= (char body j) #\\) (incf j 2))
                                ((posix-class-end j) (setf j (posix-class-end j)))
                                ((char= (char body j) #\]) (return j))
                                (t (incf j))))))
             (posix-class-end (j)
               ;; The index after the ] of a [:name:] starting at J, or NIL.
               ;; As git reads it: the first ] after the [: ends it, and only
               ;; when a : comes right before; otherwise the [ is a member.
               (when (and (< (1+ j) body-len)
                          (char= (char body j) #\[)
                          (char= (char body (1+ j)) #\:))
                 (let ((close (position #\] body :start (+ j 2))))
                   (and close
                        (>= close (+ j 3))
                        (char= (char body (1- close)) #\:)
                        (1+ close))))))
      (emit (if anchored-p "^" "(?:^|/)"))
      (loop while (< i body-len)
            do (let ((char (char body i)))
                 (cond
                   ;; **/ matches any directory depth, none included
                   ((and (< (+ i 2) body-len)
                         (char= char #\*)
                         (char= (char body (+ i 1)) #\*)
                         (char= (char body (+ i 2)) #\/))
                    (emit "(?:.*/|)")
                    (incf i 3))
                   ;; /** at the end matches everything under the directory,
                   ;; not the directory itself
                   ;; Only a whole last component: file.lisp** is two plain
                   ;; stars, which match nothing too.
                   ((and (< (+ i 1) body-len)
                         (char= char #\*)
                         (char= (char body (+ i 1)) #\*)
                         (= (+ i 2) body-len)
                         (or (zerop i) (char= (char body (1- i)) #\/)))
                    (emit ".+")
                    (incf i 2))
                   ;; A lone * as a whole component matches a non-empty one
                   ((and (char= char #\*)
                         (or (zerop i) (char= (char body (1- i)) #\/))
                         (or (= (1+ i) body-len) (char= (char body (1+ i)) #\/)))
                    (emit "[^/]+")
                    (incf i))
                   ;; A single * matches anything except /
                   ((char= char #\*)
                    (emit "[^/]*")
                    (incf i))
                   ;; ? matches a single character except /
                   ((char= char #\?)
                    (emit "[^/]")
                    (incf i))
                   ;; \x is x, whatever x is
                   ((and (char= char #\\) (< (1+ i) body-len))
                    (emit-literal (char body (1+ i)))
                    (incf i 2))
                   ;; [...] is a class of characters, never including /
                   ((and (char= char #\[) (class-end i))
                    (let* ((end (class-end i))
                           (start (1+ i))
                           (negated (find (char body start) "!^")))
                      ;; Never the slash, whatever the class holds -- / itself,
                      ;; [:punct:], a range across it --, as in git.
                      (emit (if negated "[^/" "(?!/)["))
                      (loop with first = (if negated (1+ start) start)
                            with k = first
                            while (< k end)
                            do (if (posix-class-end k)
                                   ;; [:name:] is its characters; a name git
                                   ;; does not know makes the pattern match
                                   ;; nothing, as in git.
                                   (let ((members (posix-class-members
                                                   (subseq body (+ k 2)
                                                           (- (posix-class-end k) 2)))))
                                     (if members
                                         (emit members)
                                         (setf never t))
                                     (setf k (posix-class-end k)))
                                   (let ((member (char body k))
                                         (escaped nil))
                                     ;; \x is the member x, - included: never a
                                     ;; range.
                                     (when (and (char= member #\\) (< (1+ k) end))
                                       (setf member (char body (1+ k))
                                             escaped t)
                                       (incf k))
                                     ;; A - first is a member too: after the /
                                     ;; of a negated class it would be a range.
                                     (when (or (find member "\\[]^")
                                               (and (char= member #\-)
                                                    (or escaped (= k first))))
                                       (vector-push-extend #\\ result))
                                     (vector-push-extend member result)
                                     (incf k))))
                      (emit "]")
                      (setf i (1+ end))))
                   (t
                    (emit-literal char)
                    (incf i)))))
      ;; The pattern matches the path itself -- a directory's path ends in
      ;; a slash -- and never what is under it: as in git, that is left out
      ;; because its directory is (PATH-IGNORED-P), so a later ! line that
      ;; takes a directory back in takes nothing else with it.
      (emit (if directory-p "/$" "/?$")))
    (if never "(?!)" result)))

(defun parse-gitignore (gitignore-path)
  "Parse a .gitignore file and return its patterns in file order, each a regex
string (GLOB-TO-REGEX) that leaves a path out, or (:NEGATE . regex) for a line
starting with !, which takes a path back in.  A line that is only ! matches
nothing, as in git, and is dropped.  Returns NIL if the file doesn't exist."
  (when (probe-file gitignore-path)
    (with-open-file (stream gitignore-path :direction :input)
      (loop for line = (read-line stream nil nil)
            while line
            for trimmed = (string-trim '(#\Space #\Tab #\Return) line)
            for negated = (and (plusp (length trimmed)) (char= (char trimmed 0) #\!))
            for body = (if negated (subseq trimmed 1) trimmed)
            unless (or (zerop (length body))                ; Empty line, or a bare !
                       (and (not negated)
                            (char= (char trimmed 0) #\#)))  ; Comment
              collect (if negated
                          (cons :negate (glob-to-regex body))
                          (glob-to-regex body))))))

(defun %last-match-ignores-p (relative-path patterns)
  "True when the last of PATTERNS that matches RELATIVE-PATH leaves it out: a
pattern is a regex or scanner that does, or (:NEGATE . regex-or-scanner) that
takes the path back in.  NIL when none matches."
  (let ((ignored nil)
        (matched nil))
    (dolist (pattern patterns (values ignored matched))
      (let ((negated (and (consp pattern) (eq (car pattern) :negate))))
        (when (cl-ppcre:scan (if negated (cdr pattern) pattern) relative-path)
          (setf ignored (not negated) matched t))))))

(defun path-ignored-p (path root-dir ignore-patterns &key (parents t))
  "True when PATH, made relative to ROOT-DIR, is left out by IGNORE-PATTERNS,
patterns as PARSE-GITIGNORE returns them, as git decides: the last pattern that
matches says, and a path under a directory left out stays out, as no pattern can
take back what is inside an excluded directory.  PARENTS NIL skips that check of
the directories above PATH, for a walk that has made it on the way down."
  (let* ((path-string (or (ignore-errors (uiop:native-namestring path))
                          ;; A wild pathname has no native namestring.
                          (namestring path)))
         (root-string (uiop:native-namestring (uiop:ensure-directory-pathname root-dir)))
         ;; Native namestrings: ENOUGH-NAMESTRING escapes * [ and ? in a name.
         (relative (substitute #\/ #\\
                               (if (uiop:string-prefix-p root-string path-string)
                                   (subseq path-string (length root-string))
                                   path-string))))
    (or (and parents
             (loop for slash = (position #\/ relative)
                     then (position #\/ relative :start (1+ slash))
                   while (and slash (< (1+ slash) (length relative)))
                   thereis (%last-match-ignores-p (subseq relative 0 (1+ slash))
                                                  ignore-patterns)))
        (%last-match-ignores-p relative ignore-patterns))))

(defun %compile-ignore-patterns (patterns)
  (loop for pattern in patterns
        for scanner = (ignore-errors (create-scanner (if (consp pattern) (cdr pattern) pattern)))
        when scanner collect (if (consp pattern) (cons :negate scanner) scanner)))

(defun %local-ignore-patterns (file root &key follow-links)
  ;; Git skips symlinked working-tree .gitignore files. Repository-local excludes
  ;; may be linked, but must still resolve to a regular file inside this walk.
  (when (and (eq :file (ignore-errors
                         (sb-impl::native-file-kind (sb-ext:native-namestring file) follow-links)))
             (uiop:subpathp (truename file) root))
    (parse-gitignore file)))

(defun root-ignore-patterns (root-dir)
  "Return the project's root ignore patterns, compiled once for the walk."
  (%compile-ignore-patterns (append (parse-gitignore (merge-pathnames ".gitignore" root-dir))
                                   (list (glob-to-regex ".git/")))))

(defun target-file-p (pathname)
  "Check if PATHNAME has a target extension (.lisp, .asd, or .ros)."
  (let ((type (pathname-type pathname)))
    (and type
         (member type '("lisp" "asd" "ros") :test #'string-equal))))

(defun %searchable-file-p (pathname additional-file-p)
  "True when PATHNAME is a target file (TARGET-FILE-P) that is a regular file,
symbolic links followed.  A FIFO or a device named like a Lisp file -- pipe.lisp,
a link to /dev/zero -- would block the read in open, or never end it, and the
search reads with interrupts disabled, so no deadline could stop it there."
  (and (or (target-file-p pathname)
           (and additional-file-p (funcall additional-file-p pathname)))
       (eq :file (ignore-errors
                  (sb-impl::native-file-kind (sb-ext:native-namestring pathname) t)))))

(defun collect-target-files (root-directory &key (recursive t) additional-file-p resolve-path)
  "Collect regular Lisp source files under ROOT-DIRECTORY, or the named file.
Also accept files selected by ADDITIONAL-FILE-P. Apply each directory's ignore rules
relative to it. Prune excluded directories. Walk ordinary directories before links
so an alias cannot choose the ignore rules for a directly reachable directory.
RESOLVE-PATH takes a candidate and its resolved parent, returning a readable target
or NIL. Check directories before reading ignore files. Visit each resolved path once."
  (let ((root (truename root-directory))
        (visited (make-hash-table :test #'equal))
        (links nil)
        (result nil))
    (when (uiop:file-pathname-p root)
      (return-from collect-target-files
        (when (%searchable-file-p root additional-file-p) (list root))))
    (labels ((resolve (entry dir)
               (if resolve-path (funcall resolve-path entry dir) entry))
             ;; Keep link names in the path matched against inherited ignore rules.
             ;; Only the resolved path is used for I/O and cycle detection.
             (logical-entry (entry dir logical)
               (if (equal dir logical)
                   entry
                   (merge-pathnames (uiop:subpathp entry dir) logical)))
             (ignored-p (entry scopes)
               (loop for (dir . patterns) in scopes
                     do (multiple-value-bind (ignored matched)
                            (path-ignored-p entry dir patterns :parents nil)
                          (when matched (return ignored)))))
             (walk (dir logical inherited)
               (when (gethash dir visited) (return-from walk))
               (setf (gethash dir visited) t)
               (let* ((patterns (%compile-ignore-patterns
                                 (%local-ignore-patterns (merge-pathnames ".gitignore" dir) root)))
                      (scopes (if patterns (acons logical patterns inherited) inherited)))
                 (dolist (entry (uiop:directory* (merge-pathnames uiop:*wild-file* dir)))
                   (when (and (%searchable-file-p entry additional-file-p)
                               (not (ignored-p (logical-entry entry dir logical) scopes)))
                     (let ((target (resolve entry dir)))
                       (when (and target (not (gethash target visited)))
                         (setf (gethash target visited) t)
                         (push target result)))))
                 (when recursive
                   (dolist (child (uiop:subdirectories dir))
                     (let ((name (logical-entry child dir logical)))
                       (unless (or (equal ".git" (car (last (pathname-directory child))))
                                   (ignored-p name scopes))
                         (let ((target (resolve child dir)))
                           (cond ((equal target child) (walk target name scopes))
                                 (target (push (list target name scopes) links)))))))))))
      (let* ((exclude (merge-pathnames ".git/info/exclude" root))
             (patterns (%local-ignore-patterns exclude root :follow-links t)))
        (walk root root (list (cons root (%compile-ignore-patterns patterns)))))
      ;; Drain one batch at a time. Each linked subtree also gets to visit its
      ;; regular directories before any further aliases discovered inside it.
      (loop while links
            do (dolist (link (nreverse (shiftf links nil)))
                 (apply #'walk link))))
    (nreverse result)))
