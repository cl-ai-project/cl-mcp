;;;; src/utils/paths.lisp
;;;;
;;;; Unified path utilities for cl-mcp.
;;;; Provides project root management, path normalization, and access control.

(defpackage #:cl-mcp/src/utils/paths
  (:use #:cl)
  (:import-from #:cl-mcp/src/utils/input-error #:input-error #:reject-input)
  (:import-from #:cl-mcp/src/project-root
                #:*project-root*)
  (:export #:ensure-project-root
           #:path-inside-p
           #:canonical-path
           #:allowed-read-path
           #:registered-source-namestring
           #:worker-asd-directory #:*session-source-directories*
           #:ensure-write-path
           #:write-path-refused
           #:write-path-refused-path
           #:write-path-refused-reason
           #:resolve-path-in-project
           #:resolve-readable-path
           #:resolve-readable-tree
           #:native-path-namestring
           #:normalize-path-for-display
           #:broad-root-p
           #:discover-asd-in-project))

(in-package #:cl-mcp/src/utils/paths)

(declaim (ftype (function () null) ensure-project-root))

(defun ensure-project-root ()
  "Ensure *project-root* is set. Signal an error with instructions if not.
This guard function should be called at the beginning of all file operations.

The message is kept short: an error reaching the client is cut at 500
characters (SANITIZE-ERROR-MESSAGE). Keep the advice that the root belongs
to the session within that limit."
  (unless *project-root*
    (reject-input "Project root is not set for this session. Call fs-set-project-root ~
with your current working directory: {\"path\": \"/absolute/path/to/your/project\"}. ~
The root belongs to the session, so set it again after a reconnect unless the ~
server was started with MCP_PROJECT_ROOT. (Server process working directory, ~
shared by every session and not this session's root: ~A)"
           (or (ignore-errors (namestring (uiop/os:getcwd))) "(unknown)"))))

(defun %project-asd-file (dir name root)
  "Return the regular definition file in DIR if its truename is under ROOT."
  (let ((file (uiop:truename* (make-pathname :name name :type "asd" :defaults dir))))
    ;; On SBCL even a dangling symlink can be its own TRUENAME.
    (and (path-inside-p file root)
         (ignore-errors
           (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:stat (uiop:native-namestring file)))))
         file)))

(defun %prefer-asd-p (file best)
  "Prefer a shallower definition, breaking ties in DIRECTORY order."
  (or (null best)
      (let ((depth (length (pathname-directory file)))
            (other (length (pathname-directory best))))
        (or (< depth other)
            (and (= depth other)
                 (string< (uiop:native-namestring file) (uiop:native-namestring best)))))))

(defun discover-asd-in-project (system-name)
  "Find the shallowest regular .asd for SYSTEM-NAME inside the real project root.
For a subsystem such as \"foo/tests\", look for foo.asd. Return its truename
or NIL. LOAD-SYSTEM and RUN-TESTS use this only after ASDF lookup fails.

Check a directory before descending into it. A recursive DIRECTORY wildcard
can follow a link into an unrelated tree. Check the file too, because it
can itself be a link. Other registered ASDF roots are deliberately irrelevant
to this fallback."
  (when (and *project-root* (stringp system-name))
    (let* ((root (uiop:truename* (uiop:ensure-directory-pathname *project-root*)))
           (name (string-downcase (subseq system-name 0 (position #\/ system-name))))
           (seen (make-hash-table :test #'equal))
           (pending (when root (list root)))
           (best nil))
      (loop while pending
            for dir = (pop pending)
            unless (gethash dir seen)
              do (setf (gethash dir seen) t)
                 (let ((file (%project-asd-file dir name root)))
                   (when (and file (%prefer-asd-p file best))
                     (setf best file)))
                 (dolist (child (ignore-errors (uiop:subdirectories dir)))
                   (let ((real (uiop:truename* child)))
                     (when (path-inside-p real root)
                       (push real pending)))))
      best)))

(declaim (ftype (function ((or null string pathname) (or null string pathname))
                           boolean)
                path-inside-p))
(defun path-inside-p (child parent)
  "Return T when CHILD pathname is a subpath of directory PARENT.
Handles NIL and relative paths gracefully."
  (and child parent
       (uiop/pathname:subpathp child parent)
       t))

(declaim (ftype (function ((or string pathname)
                           &key (:relative-to (or null string pathname)))
                           pathname)
                canonical-path))
(defun canonical-path (path &key relative-to)
  "Turn PATH designator into a physical absolute pathname.
If RELATIVE-TO is provided and PATH is relative, merge it with RELATIVE-TO.
If RELATIVE-TO is NIL, uses *project-root* as the base."
  (ensure-project-root)
  (let* ((pn (uiop/pathname:ensure-pathname path
                                            :want-relative nil
                                            :ensure-directory nil
                                            :ensure-absolute nil))
         (abs (if (uiop/pathname:absolute-pathname-p pn)
                  pn
                  (uiop/pathname:merge-pathnames* pn
                                                  (or relative-to *project-root*)))))
    (uiop/pathname:ensure-pathname abs :want-relative nil)))

(declaim (ftype (function ((or string pathname)) (or null pathname))
                allowed-read-path))

(defun %resolved-project-directory ()
  "Resolve the project root alias, leaving missing-path diagnostics to the caller."
  (let ((dir (uiop:ensure-directory-pathname *project-root*)))
    (handler-case (uiop:ensure-directory-pathname (truename dir))
      (file-error () dir))))

(defun %registered-source-directory (name)
  "Return the source directory of NAME if it is still registered.
Passing a name to SYSTEM-SOURCE-DIRECTORY can run FIND-SYSTEM and reload
definitions during a read check, even for a path we end up refusing."
  (let ((system (asdf:registered-system name)))
    (and system (ignore-errors (asdf:system-source-directory system)))))

(defvar *session-source-directories* nil
  "Physical source directories loaded by this tool call's live session worker.
A read-only snapshot. The write policy and automatic ASDF discovery never use it.")

(defun allowed-read-path (pn)
  "Return PN (as absolute pathname) if readable per policy, else NIL.
Allows the project, registered ASDF sources and this session's loaded sources.
Resolves symlinks via TRUENAME before containment checks to prevent
symlink-based path traversal."
  (ensure-project-root)
  (let* ((abs (canonical-path pn))
         ;; Resolve symlinks to get real filesystem path
         (physical (handler-case (truename abs) (file-error () nil)))
         (resolved (or physical abs))
         (normalized-abs (if (uiop/filesystem:directory-exists-p resolved)
                             (uiop/pathname:ensure-directory-pathname resolved)
                             resolved))
         (project-ok (path-inside-p normalized-abs (%resolved-project-directory))))
    (when (or project-ok
              (and physical
                   (some (lambda (root) (path-inside-p normalized-abs root))
                         *session-source-directories*)))
      (return-from allowed-read-path normalized-abs))
    ;; Check ASDF system directories (also resolve symlinks)
    (let ((systems (asdf:registered-systems)))
      (dolist (name systems)
        (let* ((dir (%registered-source-directory name))
               (resolved-dir (when dir
                               (or (handler-case (truename dir) (file-error () nil)) dir))))
          (when (and resolved-dir (path-inside-p normalized-abs resolved-dir))
            (return-from allowed-read-path normalized-abs)))))
    nil))

(declaim (ftype (function ((or string pathname)) pathname) ensure-write-path))

(define-condition write-path-refused (input-error)
  ((path :initarg :path :reader write-path-refused-path
         :documentation "The argument ENSURE-WRITE-PATH was given, a string or a
pathname, exactly as the caller passed it.  WRITE-PATH-REFUSED-PATH reads it.")
   (reason :initarg :reason :reader write-path-refused-reason
           :documentation "A keyword saying why the path was refused; the
condition's documentation lists them.  WRITE-PATH-REFUSED-REASON reads it, so a
caller can tell the reasons apart without parsing the message."))
  (:documentation "ENSURE-WRITE-PATH declined PATH before anything was written.
REASON is a keyword naming why: :ABSOLUTE, :OUTSIDE-PROJECT, :DIRECTORY-TARGET
for an existing directory or a link to one, and for a path it cannot check
safely :NO-FILE-NAME, :UNRESOLVABLE-ROOT, :NON-DIRECTORY-ANCESTOR,
:UNRESOLVABLE-ANCESTOR, :PARENT-AFTER-LINK, :PARENT-AFTER-MISSING or
:UNRESOLVABLE-TARGET.  A SIMPLE-ERROR, so handlers written for the plain errors
this function used to signal still see it."))

(defun %refuse-write (path reason control &rest arguments)
  "Signal WRITE-PATH-REFUSED for PATH with REASON and the message CONTROL."
  (error 'write-path-refused :path path :reason reason
                             :format-control control :format-arguments arguments))

(defun %entry-kind (native)
  "Return what the directory entry NATIVE is, without following it: :DIRECTORY,
:LINK or :FILE (anything else that exists), :MISSING when nothing is there, or
NIL when it cannot be examined."
  (handler-case
      (let ((type (logand (sb-posix:stat-mode (sb-posix:lstat native)) sb-posix:s-ifmt)))
        (cond ((= type sb-posix:s-ifdir) :directory)
              ((= type sb-posix:s-iflnk) :link)
              (t :file)))
    (sb-posix:syscall-error (condition)
      (if (= (sb-posix:syscall-errno condition) sb-posix:enoent) :missing nil))))

(defun %link-destination (native)
  "Return the truename of what the symlink NATIVE leads to, and :DIRECTORY or
:FILE as a second value; NIL when it leads nowhere.  Checked with stat first,
because SBCL's TRUENAME returns a dangling link as itself."
  (handler-case
      (let ((type (logand (sb-posix:stat-mode (sb-posix:stat native)) sb-posix:s-ifmt)))
        (values (truename (uiop:parse-native-namestring native))
                (if (= type sb-posix:s-ifdir) :directory :file)))
    ((or sb-posix:syscall-error file-error) () nil)))

(defun %parent-native (directory)
  "Return the parent of DIRECTORY, a native directory path ending in /."
  (let ((trimmed (string-right-trim "/" directory)))
    (if (string= trimmed "")
        "/"
        (subseq trimmed 0 (1+ (position #\/ trimmed :from-end t))))))

(defun %write-parent (path directory segments)
  "Walk SEGMENTS, the directory names of PATH, from DIRECTORY, the resolved
project root as a native path ending in /.  Return the deepest real directory
reached, as a native path ending in /, and the names below it that do not
exist yet.  Each existing name is examined as it is: a directory is entered, a
symlink is replaced by the real directory it leads to, and .. leaves the real
directory reached so far, as the OS resolves it.  Refuses what it cannot
check: an ancestor that is not a directory or does not resolve, and a .. right
after a symlink or after a name that does not exist, where a lexical reading
and the OS disagree."
  (let ((after-link nil)
        (new '()))
    (dolist (segment segments)
      (cond ((member segment '("" ".") :test #'string=))
            ((string= segment "..")
             (cond (new
                    (%refuse-write path :parent-after-missing
                                   "Write path ~A cannot be checked: .. follows ~A, ~
                                    which does not exist"
                                   path (car (last new))))
                   (after-link
                    (%refuse-write path :parent-after-link
                                   "Write path ~A cannot be checked: .. follows a symlink"
                                   path))
                   (t (setf directory (%parent-native directory)))))
            (new (setf new (append new (list segment))))
            (t
             (let ((native (concatenate 'string directory segment)))
               (ecase (%entry-kind native)
                 (:directory
                  (setf directory (concatenate 'string native "/")
                        after-link nil))
                 (:link
                  (multiple-value-bind (destination kind) (%link-destination native)
                    (case kind
                      (:directory
                       (setf directory (uiop:native-namestring
                                        (uiop/pathname:ensure-directory-pathname destination))
                             after-link t))
                      (:file
                       (%refuse-write path :non-directory-ancestor
                                      "Write path ~A cannot be checked: ~A is not a directory"
                                      path segment))
                      (t
                       (%refuse-write path :unresolvable-ancestor
                                      "Write path ~A cannot be checked: ~A leads nowhere"
                                      path segment)))))
                 (:file
                  (%refuse-write path :non-directory-ancestor
                                 "Write path ~A cannot be checked: ~A is not a directory"
                                 path segment))
                 (:missing (setf new (list segment)))
                 ((nil)
                  (%refuse-write path :unresolvable-ancestor
                                 "Write path ~A cannot be checked: ~A cannot be examined"
                                 path segment)))))))
    (values directory new)))

(defun %write-leaf (path directory new leaf)
  "Return the pathname PATH writes: LEAF below the real DIRECTORY and the NEW
names under it.  An existing file comes back as its truename, and a symlink to
one as the truename of what it leads to.  A LEAF that is a directory, or a
symlink to one, is refused: no file can be written there, and a writer handed
the directory would have to invent a name inside it.  A symlink that leads
nowhere is refused too."
  (if new
      (uiop:parse-native-namestring (format nil "~A~{~A/~}~A" directory new leaf))
      (let ((native (concatenate 'string directory leaf)))
        (case (%entry-kind native)
          ((:missing :file) (uiop:parse-native-namestring native))
          (:directory
           (%refuse-write path :directory-target
                          "Write path ~A names a directory, not a file" path))
          (:link
           (multiple-value-bind (destination kind) (%link-destination native)
             (case kind
               (:file destination)
               (:directory
                (%refuse-write path :directory-target
                               "Write path ~A names a directory, not a file" path))
               (t (%refuse-write path :unresolvable-target
                                 "Write path ~A cannot be checked: ~A leads nowhere"
                                 path leaf)))))
          (t (%refuse-write path :unresolvable-target
                            "Write path ~A cannot be checked: ~A cannot be examined"
                            path leaf))))))

(defun ensure-write-path (path)
  "Return the absolute pathname a write to PATH lands on, or signal
WRITE-PATH-REFUSED.  Creates nothing.

PATH must be relative to the project root, and is read natively: a bracket or
an asterisk is part of a name.  It is resolved the way the OS will resolve it
when the file is created, one name at a time from the project root's truename:
every existing directory and symlink on the way is followed to where it really
is, so the result is a real path, and only names that do not exist yet are
taken as written.  The write is allowed when that real path lies inside the
project root's truename, whatever the spelling or the links on the way, and
whether or not the target exists yet.  A registered ASDF system's directory
outside the project is never writable, though it is readable.

Refuses, with REASON (see WRITE-PATH-REFUSED): an absolute PATH (:ABSOLUTE);
a real path outside the project root (:OUTSIDE-PROJECT, with the message
\"... is outside project root\" this function has always used); an existing
directory, or a symlink to one, as the file to write (:DIRECTORY-TARGET); and a PATH it
cannot check: no file name (:NO-FILE-NAME, for \"\", \"dir/\", \".\" or
\"dir/..\"), a project root that does not resolve (:UNRESOLVABLE-ROOT), an
ancestor that is a file or a link to one (:NON-DIRECTORY-ANCESTOR) or that does
not resolve (:UNRESOLVABLE-ANCESTOR), a .. right after a symlink
\(:PARENT-AFTER-LINK) or after a name that does not exist (:PARENT-AFTER-MISSING),
and a final symlink that leads nowhere (:UNRESOLVABLE-TARGET).

Before 2026-09, PATH was resolved lexically and TRUENAME was applied only when
the whole path existed.  A new file or directory under a symlink to outside the
project was therefore allowed as the symlink's own spelling, and written
outside; a new file under a symlinked project root was refused.  Both now
follow the real path.  The refusals for what cannot be checked are new; before,
those paths were allowed and a write failed later, or wrote a file in place of a
dangling link.  An existing directory used to come back as itself, and
FS-WRITE-FILE then reported success without writing the file asked for.  The result can differ from the old one for an allowed path too:
it is the real path, not the spelling through a link.

Checks the filesystem as it is when called.  A directory swapped for a symlink
between this check and the write is not detected."
  (ensure-project-root)
  (let ((native (if (pathnamep path) (uiop:native-namestring path) path)))
    (when (or (and (pathnamep path) (uiop/pathname:absolute-pathname-p path))
              (uiop:string-prefix-p "/" native))
      (%refuse-write path :absolute "Write path ~A must be relative to the project root"
                     path))
    (let* ((segments (uiop:split-string native :separator "/"))
           ;; SPLIT-STRING returns no segment at all for "".
           (leaf (or (car (last segments)) ""))
           (root (handler-case (uiop/pathname:ensure-directory-pathname
                                (truename (uiop/pathname:ensure-directory-pathname
                                           *project-root*)))
                   (file-error () nil))))
      (when (member leaf '("" "." "..") :test #'string=)
        (%refuse-write path :no-file-name "Write path ~A names no file" path))
      (unless root
        (%refuse-write path :unresolvable-root
                       "Write path ~A cannot be checked: the project root does not resolve"
                       path))
      (multiple-value-bind (directory new)
          (%write-parent path (uiop:native-namestring root) (butlast segments))
        (let ((result (%write-leaf path directory new leaf)))
          (unless (path-inside-p result root)
            (%refuse-write path :outside-project "Write path ~A is outside project root" path))
          result)))))

(declaim (ftype (function ((or null string pathname) &key (:must-exist boolean))
                           pathname)
                resolve-path-in-project))
(defun resolve-path-in-project (path &key (must-exist nil))
  "Resolve PATH to an absolute pathname within project root.
If PATH is NIL or empty, returns *project-root*.
If MUST-EXIST is T, signals an error if the path does not exist.
Signals an error if PATH is outside project root."
  (ensure-project-root)
  (let* ((base *project-root*)
         (target (if (or (null path) (string= path ""))
                     base
                     (let ((pn (uiop/pathname:ensure-pathname path
                                                             :want-pathname t
                                                             :defaults base)))
                       (if (uiop/pathname:absolute-pathname-p pn)
                           pn
                           (uiop/pathname:merge-pathnames* pn base))))))
    (let ((canonical (if must-exist
                         (or (handler-case (truename target) (file-error () nil))
                             (error "Path does not exist: ~A" target))
                         (or (handler-case (truename target) (file-error () nil))
                             target))))
      (unless (path-inside-p canonical base)
        (error "Path ~A is outside project root ~A" target base))
      canonical)))

(declaim (ftype (function ((or null string pathname) &key (:must-exist boolean))
                           pathname)
                resolve-readable-path))

(defun %resolve-readable-path (path must-exist check)
  (ensure-project-root)
  (let* ((base *project-root*)
         (target (if (or (null path) (and (stringp path) (string= path "")))
                     (uiop/pathname:ensure-directory-pathname base)
                     (canonical-path path))))
    (when (and must-exist
               (null (handler-case (truename target) (file-error () nil))))
      (reject-input "Path does not exist: ~A" target))
    (or (funcall check target)
        (reject-input "Path ~A is outside project root ~A and the ASDF source directories ~
                       readable here. For a dependency, call load-system on that system ~
                       in the same session and agent_id."
                      target base))))

(defun resolve-readable-tree (path)
  "Return the existing search path and the physical read roots for this walk.
Read registered system objects directly. Looking up each name through FIND-SYSTEM
can reload definitions. Never retain these roots across searches."
  (ensure-project-root)
  (let ((seen (make-hash-table :test #'equal)))
    (setf (gethash (%resolved-project-directory) seen) t)
    ;; Do not resolve an old root again. A replacement symlink must not
    ;; redirect the allowance to a different physical directory.
    (dolist (root *session-source-directories*)
      (setf (gethash root seen) t))
    (dolist (name (asdf:registered-systems))
      (let* ((dir (%registered-source-directory name))
             (root (when dir (handler-case (truename dir) (file-error () nil)))))
        (when root (setf (gethash root seen) t))))
    (let ((roots (loop for dir being the hash-keys of seen collect dir)))
      (flet ((check (path)
               (let ((target (truename path)))
                 (when (some (lambda (root) (path-inside-p target root)) roots)
                   target))))
        (values (%resolve-readable-path path t #'check) roots)))))

(defun resolve-readable-path (path &key (must-exist nil))
  "Resolve PATH to an absolute pathname that is readable per the read policy.
Shares RESOLVE-PATH-IN-PROJECT's calling contract: a NIL or empty PATH resolves
to *project-root*, a relative PATH is merged against it, MUST-EXIST signals when
the target does not exist, and a disallowed PATH signals rather than returning
NIL. ALLOWED-READ-PATH accepts the project, registered ASDF source trees
and existing sources of dependencies loaded by the session's live worker.
Use this for read-only tools."
  (%resolve-readable-path path must-exist #'allowed-read-path))

(declaim (ftype (function ((or null string pathname)) (or null string))
                normalize-path-for-display))

(defparameter *broad-root-deny-list*
  '("/" "/tmp/" "/home/" "/etc/" "/usr/" "/var/" "/root/" "/proc/")
  "Directories too broad to be a client-supplied project root.
Match the directories themselves and aliases, leaving projects below them usable.")

(declaim (ftype (function ((or string pathname)) boolean) broad-root-p))

(defun %home-ancestor-p (dir resolved home)
  "Whether DIR or its truename RESOLVED contains HOME, including HOME itself."
  (when (and home (uiop:absolute-pathname-p home))
    (flet ((contains-p (path)
             (or (path-inside-p path dir)
                 (path-inside-p path resolved))))
      ;; If HOME crosses two links, the resolved parent of the first
      ;; spelling can be in a different tree from the final home directory.
      (or (contains-p home)
          (loop for parent = home then (uiop:pathname-parent-directory-pathname parent)
                while (rest (pathname-directory parent))
                thereis (contains-p (uiop:truename* parent)))))))

(defun broad-root-p (dir-path)
  "Reject system directories, HOME itself and every ancestor of HOME.
Check both spellings and truenames. A system directory can itself be a
link, e.g. /tmp on macOS."
  (let* ((dir (uiop:ensure-directory-pathname dir-path))
         (resolved (uiop:truename* dir))
         (env (uiop:getenvp "HOME"))
         (home (and env (uiop:parse-unix-namestring env :ensure-directory t))))
    (or (%home-ancestor-p dir resolved home)
        (some (lambda (name)
                (let ((blocked (pathname name)))
                  (or (equal dir blocked)
                      (and resolved
                           (or (equal resolved blocked)
                               (equal resolved (uiop:truename* blocked)))))))
              *broad-root-deny-list*))))

(defun worker-asd-directory (path registered-directory)
  "Check a worker's resolved_asd without reading or loading the definition.
Require a physical regular .asd whose directory is exactly the source
directory of the registered ASDF system captured in the loading worker.
A missing, redirected or mismatched definition must not widen read access."
  (when (and (stringp path) (stringp registered-directory))
    (ignore-errors
      (let* ((file (uiop:parse-unix-namestring path))
             (dir (uiop:pathname-directory-pathname file)))
        (and (uiop:absolute-pathname-p file)
             (not (wild-pathname-p file))
             (equalp "asd" (pathname-type file))
             (equal file (truename file))
             (equal registered-directory (native-path-namestring dir))
             ;; SB-POSIX expects a simple string. The wire can supply a
             ;; string with a fill pointer.
             (sb-posix:s-isreg (sb-posix:stat-mode (sb-posix:stat (coerce path 'simple-string))))
             (not (broad-root-p dir))
             dir)))))

(defun native-path-namestring (pathname)
  "Return PATHNAME as a filesystem path string, or NIL for NIL.

NAMESTRING is not one.  It escapes the characters this implementation's
pathname syntax treats as wild -- [ and ] among them on SBCL -- so what it
returns round-trips through the pathname READER, not through the filesystem:
a file under demo[old]/ comes back as demo\\[old]/, which names nothing on
disk.  Every path cl-mcp hands a caller is one the caller may hand back, and
uiop parses an incoming path natively, so the two only agree if what goes out
is native too.

Falls back to NAMESTRING for a genuinely wild pathname, which has no native
form at all -- better a path that cannot be opened than an error from a
function whose job is to describe one."
  (when pathname
    (handler-case (uiop:native-namestring pathname)
      (error () (namestring pathname)))))

(defun registered-source-namestring (system-name)
  "Snapshot a loaded system's physical ASDF source directory under the load lock.
Use the same registry lookup as file reads. A component's :pathname can
locate individual files elsewhere and grants no additional read access."
  (ignore-errors
    (let ((dir (%registered-source-directory (string-downcase system-name))))
      (and dir (native-path-namestring (truename dir))))))

(defun normalize-path-for-display (pathname)
  "Return a native path string for PATHNAME: relative to *project-root* when it
lies under the root, absolute otherwise.  Native (NATIVE-PATH-NAMESTRING)
because this is the path a caller reads and then passes back to another tool,
and those resolve a relative path against the project root only -- so a path
made relative to anything else (the server's working directory, cl-mcp's own
source directory) named a file under the root that does not exist.
The root is compared both as spelled and as its truename, as the read and write
policies compare it: a root set through a symlink still covers the truenames
the tools and the image record for its files.
Logical pathnames are translated to physical before processing.  Returns NIL,
without signaling, when PATHNAME is a logical pathname with no registered
translation for it -- SBCL build-internal pseudo-hosts such as SYS:OBJ;... can
appear this way in xref source locations."
  (when pathname
    (let ((pn (handler-case
                  (translate-logical-pathname (uiop/pathname:ensure-pathname pathname))
                (file-error () nil))))
      (when pn
        (let* ((root *project-root*)
               (base (and root
                          (or (and (uiop/pathname:subpathp pn root) root)
                              (let ((real (ignore-errors
                                           (uiop/pathname:ensure-directory-pathname
                                            (truename root)))))
                                (and real (uiop/pathname:subpathp pn real) real))))))
          (native-path-namestring
           (if base (uiop/pathname:enough-pathname pn base) pn)))))))
