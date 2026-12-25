;;;; src/fs.lisp

(defpackage #:cl-mcp/src/fs
  (:use #:cl)
  (:import-from #:cl-mcp/src/source-lexer #:mask-script-header)
  (:import-from #:cl-mcp/src/utils/input-error #:reject-input)
  (:import-from #:cl-mcp/src/log #:log-event)
  (:import-from #:cl-mcp/src/fs-read
                #:*fs-read-max-bytes*
                #:*lisp-file-unparseable-hook*
                #:*skip-external-format*
                #:%read-file-string
                #:fs-resolve-read-path
                #:fs-read-file
                #:fs-read-source-octets)
  (:import-from #:cl-mcp/src/project-root
                #:*project-root*
                #:set-project-root
                #:session-project-root #:project-root-guidance)
  (:import-from #:bordeaux-threads
                #:with-lock-held
                #:make-lock
                #:make-recursive-lock
                #:with-recursive-lock-held)
  (:import-from #:cl-mcp/src/tools/helpers
                #:make-ht #:result #:text-content #:rpc-error #:json-bool)
  (:import-from #:cl-mcp/src/tools/define-tool
                #:define-tool)
  (:import-from #:cl-mcp/src/utils/paths
                #:ensure-project-root
                #:allowed-read-path
                #:canonical-path
                #:ensure-write-path
                #:native-path-namestring
                #:broad-root-p)
  (:import-from #:cl-mcp/src/utils/system
                #:fd-count)
  (:import-from #:uiop
                #:ensure-directory-pathname
                #:getenv
                #:getcwd
                #:subpathp
                #:merge-pathnames*
                #:directory
                #:directory-exists-p
                #:absolute-pathname-p)
  (:import-from #:cl-mcp/src/proxy
                #:*use-worker-pool*
                #:*current-session-id*)
  (:import-from #:cl-mcp/src/pool
                #:pool-worker-info
                #:send-root-to-session-worker)
  (:import-from #:uiop/utility #:string-prefix-p)
  (:import-from #:uiop/filesystem #:ensure-directories-exist)
  ;; No cycle: paren-diagnostics depends on parinfer and uiop only.
  (:import-from #:cl-mcp/src/paren-diagnostics
                #:diagnose-delimiters
                #:format-delimiter-diagnosis
                #:unreadable-dispatch-position
                #:format-misplaced-comma
                #:format-unreadable-dispatch)
  (:export #:*lisp-file-unparseable-hook*
           #:*fs-read-max-bytes*
           #:with-file-lock
           #:fs-resolve-read-path
           #:fs-read-file
           #:fs-read-source-text
           #:fs-read-source-octets
           #:fs-window-start
           #:fs-write-file
           #:fs-list-directory
           #:fs-project-directory-names
           #:fs-get-project-info
           #:fs-set-project-root))

(in-package #:cl-mcp/src/fs)

;; *project-root* is imported from cl-mcp/src/project-root and re-exported

(defparameter *hidden-prefixes* '("." ".git" ".hg" ".svn" ".cache" ".fasl"))
(defparameter *skip-extensions* '("fasl" "ufasl" "x86f" "cfasl"))
(sb-alien:define-alien-routine ("openat" %open-directory-at) sb-alien:int
  (parent sb-alien:int) (name sb-alien:c-string) (flags sb-alien:int))

(sb-alien:define-alien-routine ("fdopendir" %directory-stream-from-fd) (* t)
  (descriptor sb-alien:int))

(defconstant +directory-search-open-mode+
  #+(and linux sparc) #x1000000 ; O_PATH on Linux/SPARC.
  #+(and linux (not sparc)) #x200000 ; O_PATH in the generic Linux ABI.
  #+darwin #x40000000 ; O_EXEC with O_DIRECTORY gives O_SEARCH.
  #+freebsd #x40000 ; O_SEARCH
  #-(or linux darwin freebsd) sb-posix:o-rdonly
  "Open an ancestor for path lookup without requiring permission to list it.")

(defun fs-project-directory-names (native-path)
  "List raw names in a physical directory under the project root, including dotfiles.
Open each component relative to the preceding directory descriptor without
following links. Signal FILE-ERROR if the physical path cannot be opened."
  (ensure-project-root)
  (let* ((path (ensure-directory-pathname (uiop:parse-native-namestring native-path)))
         (root (ensure-directory-pathname (truename *project-root*)))
         (components (pathname-directory path))
         (flags (logior sb-posix:o-directory sb-posix:o-nofollow))
         (search-flags (logior flags +directory-search-open-mode+))
         (read-flags (logior flags sb-posix:o-rdonly))
         (descriptor nil)
         (directory nil))
    (unless (and (eq (first components) :absolute)
                 (subpathp path root)
                 (every (lambda (part)
                          (and (stringp part)
                               (not (member part '("." "..") :test #'string=))
                               (not (position (code-char 0) part))
                               (not (position #\/ part))))
                        (rest components)))
      (error 'file-error :pathname path))
    ;; Keep ownership of each descriptor through the switch to a DIR stream.
    (sb-sys:without-interrupts
      (unwind-protect
           (progn
             (setf descriptor
                   (sb-posix:open "/" (if (rest components) search-flags read-flags)))
             (sb-posix:fcntl descriptor sb-posix:f-setfd 1) ; FD_CLOEXEC
             (loop for (component . remaining) on (rest components)
                   for next = (%open-directory-at descriptor component
                                                  (if remaining search-flags read-flags))
                   do (when (minusp next)
                        (error 'file-error :pathname path))
                      (let ((previous descriptor))
                        (setf descriptor next)
                        (sb-posix:close previous))
                      (sb-posix:fcntl descriptor sb-posix:f-setfd 1))
             (let ((stream (%directory-stream-from-fd descriptor)))
               (when (sb-alien:null-alien stream)
                 (error 'file-error :pathname path))
               (setf directory stream descriptor nil))
             (sb-sys:with-local-interrupts
               (loop with names = nil
                     for entry = (sb-posix:readdir directory)
                     until (sb-alien:null-alien entry)
                     do (let ((name (sb-posix:dirent-name entry)))
                          (unless (member name '("." "..") :test #'string=)
                            (push name names)))
                     finally (return names))))
        (cond (directory (sb-posix:closedir directory))
              (descriptor (sb-posix:close descriptor)))))))

(defun fs-read-source-text (path)
  "Return the whole text of the file PATH, decoded as UTF-8 with every invalid
byte replaced by #\\?.

Use this instead of FS-READ-FILE for source files that tooling scans whole,
such as code-find-references' source scan: FS-READ-FILE stops at
*FS-READ-MAX-BYTES*, silently cutting a large file short, and decodes without
replacement, so one stray invalid byte (in a comment, say) would make the
whole file unreadable.  The read policy is FS-READ-FILE's: an error is
signalled when ALLOWED-READ-PATH does not permit PATH.  A file that cannot be
opened or read signals as well."
  (let ((pn (allowed-read-path path)))
    (unless pn
      (error "Read not permitted for path ~A" path))
    (log-event :debug "fs.read-source.open"
               "path" (namestring pn)
               "fd" (fd-count))
    (unwind-protect
         (uiop:read-file-string pn :external-format '(:utf-8 :replacement #\?))
      (log-event :debug "fs.read-source.close"
                 "path" (namestring pn)
                 "fd" (fd-count)))))

(defun fs-window-start (path offset)
  "Return two values for the window of PATH that FS-READ-FILE opens at OFFSET:
the number of newlines before the window and the number of characters between
the last of those newlines (or the start of the file) and the window. A
failure reported at window line L, column C is therefore at file line
L + newlines and, on the first window line only, column C + that count.
OFFSET counts characters, as FS-READ-FILE's does, so the prefix is read one
character at a time for OFFSET characters and the count stops exactly where
the window starts even in a multibyte file; no buffer is built, so
*FS-READ-MAX-BYTES* does not apply. PATH is checked against the read policy like FS-READ-FILE.
Returns (VALUES 0 0) for a NIL or zero OFFSET."
  (when (and offset (not (integerp offset)))
    (error "offset must be an integer"))
  (when (and offset (< offset 0))
    (error "offset must be non-negative"))
  (if (or (null offset) (zerop offset))
      (values 0 0)
      (let ((pn (allowed-read-path path)))
        (unless pn
          (error "Read not permitted for path ~A" path))
        (with-open-file (in pn :direction :input :element-type 'character
                               :external-format *skip-external-format*)
          (let ((lines 0)
                (col 0))
            (loop repeat offset
                  for ch = (read-char in nil nil)
                  while ch
                  do (if (char= ch #\Newline)
                         (setf lines (1+ lines)
                               col 0)
                         (incf col)))
            (values lines col))))))

(defvar *file-lock-table* (make-hash-table :test #'equal)
  "Maps a file's lock key (FILE-LOCK-KEY) to the recursive lock that serialises
cl-mcp's own writes to that file. Read and written only under
*FILE-LOCK-TABLE-LOCK*.

Entries are never removed. An entry is one small lock object, and a key is one
distinct path this process has been asked to write: the three callers
(FS-WRITE-FILE, LISP-EDIT-FORM, LISP-PATCH-FORM) each resolve their argument to
a path under the project root before taking the lock. The bound is therefore
the number of distinct paths written over this image's lifetime, which is not
the same as the number of files the project has: PROJECT-SCAFFOLD's
%WRITE-FILES-TO-TEMP writes every generated file through FS-WRITE-FILE into a
fresh .tmp-project-scaffold-<random>/ directory, so each scaffold call leaves
one key per file behind permanently, keyed on a path renamed away moments
later. Reclaiming an entry would also have to prove that no thread is about to
take the lock being dropped, and getting that wrong hands two threads two
different locks for one file, which is exactly the bug the table exists to
prevent.")

(defvar *file-lock-table-lock* (make-lock "cl-mcp-file-lock-table")
  "Guards *FILE-LOCK-TABLE*. Held only around the table lookup and insert in
FILE-LOCK, never while a file is read or written.")

(defun file-lock-key (path)
  "Return the string that identifies PATH in *FILE-LOCK-TABLE*.

PATH is made absolute against *PROJECT-ROOT* with CANONICAL-PATH and then
resolved with TRUENAME -- the same two steps ALLOWED-READ-PATH and
ENSURE-WRITE-PATH already take, and therefore the same resolution
%NORMALIZE-PATHS gets for an edit. Two spellings of the same EXISTING file
(relative and absolute, through a symlink, or with a .. component) collapse to
one key and so take one lock.

A file that does not exist yet has no TRUENAME and keys on its unresolved
absolute namestring instead, so two acquisitions for one path can key
differently: once the file exists every caller resolves it the same way, but
a caller that took the unresolved key before it existed holds a different lock
from one arriving after. That is what WITH-FILE-LOCK's nesting note means by
the outer and inner keys not always agreeing; it costs mutual exclusion over
that one span and cannot deadlock.

Signals when *PROJECT-ROOT* is unset, as every write path already does."
  (let* ((abs (canonical-path path))
         (resolved (or (handler-case (truename abs) (file-error () nil)) abs)))
    (namestring resolved)))

(defun file-lock (path)
  "Return the recursive lock that serialises cl-mcp's writes to PATH, creating
it on first use. The lock is per file, keyed by FILE-LOCK-KEY.

Internal: the symbol is not exported, and mallet forbids the :: that would let
production code in another package name it, so WITH-FILE-LOCK -- which expands
into a call to this -- is the entry point everywhere outside this file. Only
CL-MCP/TESTS/FS-TEST reaches it directly, through an :IMPORT-FROM that needs no
export, to check the keying."
  (let ((key (file-lock-key path)))
    (with-lock-held (*file-lock-table-lock*)
      (or (gethash key *file-lock-table*)
          (setf (gethash key *file-lock-table*)
                (make-recursive-lock key))))))

(defmacro with-file-lock ((path) &body body)
  "Evaluate BODY holding the per-file lock for PATH, so that cl-mcp's own
read-verify-write sequences on one file cannot interleave and silently lose
each other's changes. PATH is evaluated once; every spelling of the same
existing file takes the same lock (FILE-LOCK-KEY).

The lock is recursive, so an outer holder nests with an inner one that keys
the same way: LISP-EDIT-FORM and LISP-PATCH-FORM hold it from before they read
the file until after they write it, and FS-WRITE-FILE takes it again
underneath. The two keys agree for every file that already exists. For a file
that does not (FILE-LOCK-KEY keys it on its unresolved absolute path), they
CAN differ -- if something outside these three tools creates the file between
the outer and the inner acquisition, TRUENAME then resolves and the inner one
takes a different lock, leaving the inner span outside the outer one's mutual
exclusion. That loses serialisation for that span, not safety: these locks are
only ever taken outer then inner, so no opposing order exists and nesting
cannot deadlock on it.

DEADLOCK DISCIPLINE -- while this lock is held, take no other cl-mcp lock
except CL-MCP/SRC/LOG's *LOG-LOCK*, and *FILE-LOCK-TABLE-LOCK* itself through
a nested WITH-FILE-LOCK's own call to FILE-LOCK (as FS-WRITE-FILE's does
underneath LISP-EDIT-FORM's, above): FILE-LOCK holds *FILE-LOCK-TABLE-LOCK*
only for one gethash/setf and always releases it before
WITH-RECURSIVE-LOCK-HELD can block, so it is never the far side of a wait on
a per-file lock and nesting cannot deadlock on it. Also read *PROJECT-ROOT*
rather than setting it, and never make a worker RPC
(CL-MCP/SRC/PROXY:PROXY-TO-WORKER) or any other call that blocks on another
process or on a reply. The three tools that hold it today run inline in the
parent and call no worker.

What it does NOT provide: the lock lives in this image and only the three
tools above take it, so those three writers are all it orders. A write made
from the worker process -- evaluation under REPL-EVAL, and whatever RUN-TESTS
and LOAD-SYSTEM write -- takes no lock at all and is not in this image anyway,
and a second cl-mcp server over the same checkout is coordinated no more than
an external editor is: its writes take their own, unrelated lock table. Within
this image, PROJECT-SCAFFOLD renames a whole prepared subtree into place
without taking these locks, so it can move a directory out from under a holder.
Nor is the lock a transaction or a crash-safety mechanism."
  (let ((lock (gensym "FILE-LOCK")))
    `(let ((,lock (file-lock ,path)))
       (with-recursive-lock-held (,lock)
         ,@body))))

(defvar *temp-name-serial* 0
  "Counter behind %NEXT-TEMP-SERIAL. Only that function reads or writes it,
and only under *TEMP-NAME-LOCK*.")

(defvar *temp-name-lock* (make-lock "cl-mcp-temp-name")
  "Guards *TEMP-NAME-SERIAL*. Independent of *FILE-LOCK-TABLE-LOCK* and of any
per-file lock, and held for one INCF only.")

(defun %next-temp-serial ()
  "Return a fresh integer, distinct for every call in this process.
Used to make a temp file name unique per write."
  (with-lock-held (*temp-name-lock*)
    (incf *temp-name-serial*)))

(defun %temp-pathname-for (pn)
  "Return the pathname %WRITE-STRING-TO-FILE writes before renaming it onto PN.

The name is \".<name>.<type>.<pid>.<serial>\" with the type \"tmp\", so it ends
in .tmp rather than in PN's own extension: a leftover temp beside a .lisp file
is not itself a .lisp file, and the tools that scan Lisp sources by extension
(clgrep-search, code-find-references' source scan) skip it. The leading dot
hides it from directory listings as the old fixed name did, and it stays in
PN's own directory so the rename remains a same-filesystem rename.

The process id and the per-process serial make the name unique to one call, so
two writers -- two threads, or two cl-mcp processes over the same checkout --
can never share one temp file, interleave their content into it, or delete one
out from under the other's RENAME-FILE.

What a crash leaves behind: only the call that created a temp ever deletes it,
so a process killed between the open and the rename leaves that one file on
disk, and nothing later cleans it up. It is inert -- a hidden .tmp file that no
cl-mcp tool reads -- but it does accumulate one file per hard crash, and each
has a different name, so they are removed by hand (or by the build's own
cleanup), not overwritten by the next write."
  (let ((name (pathname-name pn))
        (type (pathname-type pn)))
    (make-pathname :name (format nil ".~A~@[.~A~].~D.~D"
                                 (if (stringp name) name "file")
                                 (and (stringp type) type)
                                 (sb-posix:getpid)
                                 (%next-temp-serial))
                   :type "tmp"
                   :defaults pn)))

(defun %existing-file-status (pn)
  "Return the SB-POSIX:STAT of the file PN names, or NIL when there is none.
PN is the real path ENSURE-WRITE-PATH returned, and it is passed natively, so a
bracket or an asterisk stays part of the name."
  (handler-case (sb-posix:stat (uiop:native-namestring pn))
    (sb-posix:syscall-error () nil)))

(defun %carry-file-attributes (fd status pn)
  "Give the file open on FD the owner, group and permission bits in STATUS, the
SB-POSIX:STAT of PN, the file it is about to replace (issue #259).

Only root may give a file to another owner, and any other process only a group
it is in.  The temp file is already the process's own, so the owner is changed
only when PN belongs to someone else, and the group is set alone when the owner
cannot be (or need not be) changed; what could not be kept is logged as
fs.write.ownership-not-kept.  The permission bits go last, since changing the
owner clears them in part.  Only the read, write and execute bits are carried:
the kernel strips a setuid or setgid bit from a file a process without
CAP_FSETID writes, so keeping them would depend on who runs the server.
Nothing here stops the write -- a filesystem without POSIX permissions refuses
all of it -- so at worst the file ends up as a new file would, which is what
every write did before."
  (let* ((uid (sb-posix:stat-uid status))
         (gid (sb-posix:stat-gid status))
         (owner-kept (= uid (sb-posix:geteuid)))
         (group-kept nil))
    (unless owner-kept
      (handler-case (progn (sb-posix:fchown fd uid gid)
                           (setf owner-kept t
                                 group-kept t))
        (sb-posix:syscall-error () nil)))
    (unless group-kept
      (handler-case (progn
                      ;; (uid_t) -1 leaves the owner as it is.
                      (sb-posix:fchown fd (ldb (byte 32 0) -1) gid)
                      (setf group-kept t))
        (sb-posix:syscall-error () nil)))
    (unless (and owner-kept group-kept)
      (log-event :info "fs.write.ownership-not-kept"
                 "path" (namestring pn)
                 "uid" uid
                 "gid" gid
                 "owner_kept" (if owner-kept "true" "false")
                 "group_kept" (if group-kept "true" "false"))))
  (handler-case (sb-posix:fchmod fd (logand #o777 (sb-posix:stat-mode status)))
    (sb-posix:syscall-error ()
      (log-event :info "fs.write.mode-not-kept" "path" (namestring pn)))))

(defun %write-string-to-file (pn content)
  "Write CONTENT to PN atomically via write-to-temp-then-rename.
On failure the original file is preserved.

When PN already exists, the temp file takes its permission bits and, as far as
the process may set them, its owner and group (%CARRY-FILE-ATTRIBUTES) before
any content is written, so a write changes the content and not who may read,
write or run the file.  A new file gets what OPEN gives it, as before.

The temp file is unique to this call (%TEMP-PATHNAME-FOR) and the cleanup
deletes only that file, so concurrent writers in the same directory cannot
corrupt or delete each other's temp. The rename makes each write all-or-
nothing on its own; it does not order two writes. A caller that must not lose
another writer's change takes CL-MCP/SRC/FS:WITH-FILE-LOCK around its whole
read-modify-write, as FS-WRITE-FILE does."
  (ensure-directories-exist pn)
  (let ((tmp (%temp-pathname-for pn))
        (original (%existing-file-status pn)))
    (unwind-protect
         (progn
           (with-open-file (out tmp
                                :direction :output
                                :if-exists :supersede
                                :if-does-not-exist :create
                                :element-type 'character)
             (when original
               (%carry-file-attributes (sb-sys:fd-stream-fd out) original pn))
             (write-string content out)
             (finish-output out))
           ;; RENAME-FILE merges the new name with TMP, so a PN without a
           ;; type would take TMP's "tmp" and the write would land beside the
           ;; file as NAME.tmp.  :UNSPECIFIC is not merged over.
           (rename-file tmp (if (pathname-type pn)
                                pn
                                (make-pathname :type :unspecific :defaults pn)))
           t)
      ;; Clean up this call's temp file on failure
      (when (probe-file tmp)
        (handler-case (delete-file tmp) (file-error () nil))))))

(defun fs-write-file (path content)
  "Write CONTENT to PATH relative to project root.
Returns T on success.

The write is serialised against cl-mcp's other writes to the same file by
WITH-FILE-LOCK. A caller that already holds that lock over a wider span --
LISP-EDIT-FORM and LISP-PATCH-FORM hold it from before they read the file --
nests here, since the lock is recursive. Only this process's writes are
ordered: a second cl-mcp server over the same checkout, or an external editor,
is not coordinated by it."
  (let ((pn (ensure-write-path path)))
    (with-file-lock (pn)
      (log-event :debug "fs.write.open"
                 "path" (namestring pn)
                 "bytes" (length content)
                 "fd" (fd-count))
      (unwind-protect
           (%write-string-to-file pn content)
        (log-event :debug "fs.write.close"
                   "path" (namestring pn)
                   "fd" (fd-count))))))

(defun %lisp-source-pathname-p (pn)
  "Return T when PN has a Common Lisp source extension."
  (let ((type (pathname-type pn)))
    (and type
         (member (string-downcase type)
                 '("lisp" "asd")
                 :test #'string=))))

(defun %lisp-file-unparseable-p (pn)
  "True when a caller may explicitly replace the Lisp source at PN.
Use the structural editor's parser. Without its hook, on a truncated
read or on an I/O error, keep the guard. A decoding failure also prevents
structural editing. Since there is no character count then, require the
entire file to fit within the read cap even when counted in octets."
  (when *lisp-file-unparseable-hook*
    (multiple-value-bind (text truncated)
        (handler-case (%read-file-string pn nil nil)
          (sb-int:stream-decoding-error ()
            (return-from %lisp-file-unparseable-p
              (ignore-errors
               (with-open-file (in pn :element-type '(unsigned-byte 8))
                 (<= (file-length in) *fs-read-max-bytes*)))))
          (error () (values nil t)))
      (and (not truncated)
           (funcall *lisp-file-unparseable-hook* pn text)
           t))))

(defun %existing-lisp-overwrite-error (id path allow-unparseable)
  "Return a structured RPC error for a forbidden Lisp overwrite, or NIL.
New Lisp source file creation is always allowed. An existing .lisp/.asd file
may be overwritten only when the caller passed ALLOW-UNPARSEABLE, i.e.
explicitly judged that the breakage is real rather than custom reader syntax
the structural tools could handle with a readtable, AND the file is eligible
per %LISP-FILE-UNPARSEABLE-P. Only the opt-in pays for a read and parse."
  (let ((pn (ensure-write-path path)))
    (when (and (probe-file pn)
               (%lisp-source-pathname-p pn))
      (let ((unparseable (and allow-unparseable (%lisp-file-unparseable-p pn))))
        (unless unparseable
          (if allow-unparseable
              (rpc-error id -32602
                         (format nil "Cannot overwrite existing .lisp/.asd with fs-write-file: ~
the file is not eligible for allow_unparseable_overwrite. For readable source ~
use lisp-edit-form (with the readtable parameter for custom syntax). If the ~
file is too large or cannot be read, repair it outside cl-mcp.")
                         (make-ht "code" "existing_lisp_overwrite_forbidden"
                                  "path" path
                                  "next_tool" "lisp-edit-form"
                                  "required_args"
                                  (vector "file_path" "form_type" "form_name"
                                          "operation" "content")
                                  "new_file_creation_allowed" t))
              ;; The plain refusal keeps its historical wording; the opt-in
              ;; is advertised through the data field.
              (rpc-error id -32602
                         (format nil "Cannot overwrite existing .lisp/.asd with ~
fs-write-file; use lisp-edit-form.")
                         (make-ht "code" "existing_lisp_overwrite_forbidden"
                                  "path" path
                                  "next_tool" "lisp-edit-form"
                                  "required_args"
                                  (vector "file_path" "form_type" "form_name"
                                          "operation" "content")
                                  "new_file_creation_allowed" t
                                  "allow_unparseable_overwrite_available" t))))))))

(defun %post-write-parse-warning (pn path content)
  "Warn if CONTENT written to PN needs the guard's opt-in repair path.
An empty or comment-only file parses, so it needs no warning. A successful
write must stay successful if the hook or the diagnosis fails. Promise a
repair only if the guard can read the entire file on the next write."
  (when (and *lisp-file-unparseable-hook* (%lisp-source-pathname-p pn))
    (multiple-value-bind (repairable reason)
        (ignore-errors (funcall *lisp-file-unparseable-hook* pn content))
      (when (and repairable (not (eq reason :no-forms)))
        (format nil "WARNING: the file was written but does not parse.~%~A~%~A"
                (case reason
                  (:misplaced-comma
                   (format nil "~A Run lisp-check-parens for the position."
                           (format-misplaced-comma)))
                  (:nesting-limit
                   "The form is nested too deeply for the reader. Split or flatten it.")
                  (otherwise
                   (or (ignore-errors
                        (let* ((content (mask-script-header content))
                               (diagnosis (diagnose-delimiters content)))
                          (multiple-value-bind (line column sub-char)
                              (and (getf diagnosis :ok) (unreadable-dispatch-position content))
                            (if line
                                (format-unreadable-dispatch line column sub-char)
                                (format-delimiter-diagnosis diagnosis :target path)))))
                       (concatenate 'string
                                    "The editing tools' reader cannot parse the file as "
                                    "written; run lisp-check-parens for the position."))))
                (if (> (length content) *fs-read-max-bytes*)
                    (format nil "The file is also larger than the fs read cap (~D characters), ~
                                 so neither lisp-edit-form nor fs-write-file's overwrite path ~
                                 (allow_unparseable_overwrite) can repair it: split the file ~
                                 or fix it outside cl-mcp."
                            *fs-read-max-bytes*)
                    (format nil "Fix it and write it again with fs-write-file (path=~S, ~
                                 allow_unparseable_overwrite=true; the file now exists and ~
                                 does not parse, so the overwrite guard requires the flag)."
                            path)))))))

(defun %entry-name (path)
  "Return display name for PATH, trimming trailing slash on directories."
  (let* ((namestr (file-namestring path))
         (trimmed (and namestr (string-right-trim "/" namestr))))
    (if (and trimmed (plusp (length trimmed)))
        trimmed
        (let* ((dir (pathname-directory path))
               (leaf (car (last dir))))
          (and leaf (string leaf))))))

(defun %should-skip-entry-p (path &key show-hidden)
  "Return T when PATH should be omitted from a directory listing.
Build artifacts (fasl and related extensions) are always filtered.
Dotfiles and other entries matching *HIDDEN-PREFIXES* are filtered
unless SHOW-HIDDEN is non-nil."
  (let ((name (%entry-name path)) (type (pathname-type path)))
    (or (null name)
        (and (not show-hidden)
             (some (lambda (pref) (string-prefix-p pref name))
                   *hidden-prefixes*))
        (and type
             (member (string-downcase type) *skip-extensions* :test
                     #'string=)))))

(defun fs-list-directory (path &key show-hidden)
  "List directory entries at PATH respecting read allow-list.
Returns a vector of hash-tables with keys \"name\" and \"type\" (file|directory).
When SHOW-HIDDEN is nil (default), dotfiles and entries matching
*HIDDEN-PREFIXES* are omitted. When SHOW-HIDDEN is non-nil, those are
included, but build artifacts (fasl family) remain filtered so that
listings stay useful."
  (let ((pn (allowed-read-path path)))
    (unless pn (reject-input "Read not permitted for path ~A" path))
    (unless (directory-exists-p pn)
      (reject-input "Directory ~A (resolved to ~A) does not exist or is not readable"
                    path (native-path-namestring pn)))
    ;; SBCL's DIRECTORY can silently return NIL when the directory cannot be
    ;; opened. Listing names and their types needs both read and search access.
    (handler-case
        (sb-posix:access (uiop:native-namestring pn) (logior sb-posix:r-ok sb-posix:x-ok))
      (sb-posix:syscall-error (e)
        (reject-input "Cannot list directory ~A. ~A" path e)))
    (let* ((patterns (list #P"*" #P"*.*"))
           (entries
            ;; List the link here, never its target's name in another tree.
            (loop for pat in patterns
                  append (directory (merge-pathnames* pat pn) :resolve-symlinks nil)))
           (seen (make-hash-table :test #'equal))
           (results 'nil))
      (dolist (p entries)
        (unless (%should-skip-entry-p p :show-hidden show-hidden)
          (let ((key (namestring p)))
            (unless (gethash key seen)
              (setf (gethash key seen) t)
              (let ((h (make-hash-table :test #'equal)) (name (%entry-name p)))
                (setf (gethash "name" h) name
                      (gethash "type" h)
                        (if (uiop/pathname:directory-pathname-p p)
                            "directory"
                            "file"))
                (push h results))))))
      (coerce (nreverse results) 'vector))))

(defun fs-get-project-info ()
  "Return project root and working directory information.
Returns a hash-table with keys:
  - project_root: absolute path to project root
  - cwd: current working directory
  - project_root_source: how project root was determined: session (this
    session set its own), env (MCP_PROJECT_ROOT) or explicit (the server
    default, set outside any session)
  - relative_cwd: cwd relative to project_root (when inside project)"
  (ensure-project-root)
  (let ((cwd (ignore-errors (uiop:getcwd)))
        (env-root (uiop:getenv "MCP_PROJECT_ROOT"))
        (h (make-hash-table :test #'equal)))
    (let ((root-source (cond ((session-project-root *current-session-id*)
                              "session")
                             (env-root "env")
                             (t "explicit"))))
      (setf (gethash "project_root" h) (native-path-namestring *project-root*)
            (gethash "cwd" h) (native-path-namestring cwd)
            (gethash "project_root_source" h) root-source)
      (let ((root (uiop:ensure-directory-pathname *project-root*)))
        (when (and cwd (uiop:subpathp cwd root))
          (setf (gethash "relative_cwd" h)
                (uiop:native-namestring (uiop:enough-pathname cwd root)))))
      (when *use-worker-pool*
        (setf (gethash "workers" h) (pool-worker-info)))
      h)))

(defun %check-client-root (dir)
  (when (broad-root-p dir)
    (reject-input "Refusing to set project root to ~A — too broad. Check fs-get-project-info. ~
                   If this is already the active root, no change is needed. Otherwise ~
                   choose a project directory below it or start the server with ~
                   MCP_PROJECT_ROOT set to the intended root."
                  (native-path-namestring dir))))

(defun fs-set-project-root (path)
  "Set the project root to PATH and change the current working directory.
Returns a hash-table with updated path information:
  - project_root: the new absolute project root path
  - cwd: the new current working directory
  - previous_root: the previous project root path (or (not set) if was nil)
  - status: confirmation message"
  (unless (stringp path) (reject-input "path must be a string"))
  (when (string= (string-trim '(#\Space #\Tab) path) "")
    (reject-input "path must not be empty"))
  (let* ((prev-root *project-root*)
         ;; The wire carries POSIX paths, where brackets in a name are literal.
         (requested (uiop:parse-unix-namestring path :ensure-directory t))
         ;; Resolve relative paths against the session's root or, if unset,
         ;; the server's working directory.
         (base (or prev-root (ignore-errors (uiop/os:getcwd))))
         (temp-root
          (if (uiop/pathname:absolute-pathname-p requested)
              requested
              (uiop/pathname:merge-pathnames* requested base))))
    (unless (uiop/filesystem:directory-exists-p temp-root)
      (reject-input "Directory ~A does not exist" path))
    (%check-client-root temp-root)
    (let ((new-root (truename temp-root)))
      ;; Checked again on what the path resolves to: a link such as
      ;; /proc/self/cwd or ~/link-to-root passes the check above as spelled.
      (%check-client-root new-root)
      ;; Only the calling session's root changes.
      (set-project-root new-root)
      (log-event :info "fs.set-project-root" "previous"
       (if prev-root
           (native-path-namestring prev-root)
           "(not set)")
       "new" (native-path-namestring new-root))
      (when *use-worker-pool*
        (ignore-errors
         (send-root-to-session-worker *current-session-id* new-root)))
      (let ((h (make-hash-table :test #'equal)))
        (setf (gethash "project_root" h) (native-path-namestring new-root)
              (gethash "cwd" h) (native-path-namestring (uiop/os:getcwd))
              (gethash "previous_root" h)
                (if prev-root
                    (native-path-namestring prev-root)
                    "(not set)")
              (gethash "status" h)
                (format nil "Project root set to ~A"
                        (native-path-namestring new-root)))
        h))))

(define-tool "fs-read-file"
  :description "Read a text file with optional offset and limit.
Prefer absolute paths inside the project; offset and limit both count
characters, so a window can be paged through without loading the whole file.
At most 1048576 characters are read in one call. Whenever text is left past
the returned window -- because of limit or that cap -- the text ends with a
[TRUNCATED: ... Use offset=N to read more.] line and the result carries
truncated, next_offset, file_length (bytes) and read_length.  An empty answer
says why: [Nothing read: offset N is at or past the end of the file.], or that
the limit was 0, or that the file is empty.
Read from the project or a registered ASDF source tree. For an external
dependency, use load-system in the same session and agent_id first.

For .lisp and .asd files, prefer 'lisp-read-file' instead - it provides
collapsed signatures view that saves ~70% of context window tokens."
  :args ((path :type :string :required t
               :description "Project-relative path or an absolute path under a readable source root")
         (offset :type :integer
                 :description "0-based character offset to start reading")
         (limit :type :integer
                :description "Maximum characters to return, at most 1048576; omit to read to the end
(or to that cap)"))
  :body
  (multiple-value-bind (content-string capped file-length remaining)
      (handler-case (fs-read-file path :offset offset :limit limit)
        (file-error (e) (reject-input "~A" e)))
    ;; Mark a nonempty window when the cap or LIMIT leaves more text. For an
    ;; empty window, next_offset would equal the current offset.
    (let* ((more (and (plusp (length content-string)) (or capped remaining)))
           (next-offset (and more (+ (or offset 0) (length content-string))))
           (ht (make-ht "content"
                        (text-content
                         (cond
                           (more
                            (format nil "~A~%~%[TRUNCATED: showing ~:D character~:P from ~
                                         offset ~:D~@[ of a ~:D-byte file~]. Use ~
                                         offset=~D to read more.]"
                                    content-string (length content-string) (or offset 0)
                                    file-length next-offset))
                           ;; An empty answer says why: it otherwise reads as an
                           ;; empty file.
                           ((plusp (length content-string)) content-string)
                           ((eql limit 0) "[Nothing read: limit is 0.]")
                           ((and offset (plusp offset))
                            (format nil "[Nothing read: offset ~D is at or past the end of ~
                                         the file~@[ (a ~:D-byte file)~].]"
                                    offset file-length))
                           (t "[The file is empty.]")))
                        "text" content-string
                        "path" path
                        "offset" offset
                        "limit" limit)))
      (when more
        (setf (gethash "truncated" ht) t
              (gethash "next_offset" ht) next-offset
              (gethash "file_length" ht) file-length
              (gethash "read_length" ht) (length content-string)))
      (result id ht))))

(define-tool "fs-write-file"
  :description "Write text content to a file relative to project root.
Parent directories are automatically created if they do not exist.
Use this for creating NEW files or editing non-Lisp files (e.g., markdown, config files).
For existing .lisp/.asd files use lisp-edit-form to preserve structure and comments.
For a confirmed repair only, allow_unparseable_overwrite=true permits replacing a
file the editors cannot handle (a delimiter error, a comma outside backquote in
standard syntax, unreadable #<...>, excessive nesting or a bounded decoding error)
or seeding an empty or comment-only file. Preserve any comments in the new content.
After writing a .lisp/.asd file, the guard checks the new text. A parse warning
explains how to repair it. Custom reader syntax may need lisp-edit-form's readtable
parameter instead."
  :args ((path :type :string :required t
               :description "Relative path under the project root; absolute paths are rejected")
         (content :type :string :required t
                  :description "Text content to write")
         (allow-unparseable-overwrite
          :type :boolean :default nil
          :description "Opt in to repairing a broken .lisp/.asd file or adding its first form.
Only use with known source and a complete replacement. For custom syntax use
lisp-edit-form with the readtable parameter."))
  :body
  ;; The overwrite decision reads and parses the file, and the post-write check
  ;; parses it again, so all three steps run under one WITH-FILE-LOCK: without
  ;; it a concurrent lisp-edit-form could land between the decision and the
  ;; write, making the verdict (the allow_unparseable_overwrite judgement
  ;; included) describe bytes this write then destroys. The key is the one
  ;; FS-WRITE-FILE itself computes, so its own acquisition nests here.
  (with-file-lock ((ensure-write-path path))
    (or (%existing-lisp-overwrite-error id path allow-unparseable-overwrite)
        (progn
          (handler-case (fs-write-file path content)
            (file-error (e) (reject-input "Cannot write ~A. ~A" path e)))
          (let* ((warning (%post-write-parse-warning (ensure-write-path path) path content))
                 (payload (make-ht "success" t
                                   "content" (text-content
                                              (format nil "Wrote ~A (~D chars)~@[~%~A~]"
                                                      path (length content) warning))
                                   "path" path
                                   "bytes" (length content))))
            (when warning
              (setf (gethash "unparseable" payload) t))
            (result id payload))))))

(define-tool "fs-list-directory"
  :description "List entries in a directory, filtering hidden and build artifacts.
Use the same source roots as fs-read-file, including external dependencies
loaded with load-system in this session's live worker.

Dotfiles (names starting with '.' such as .gitignore) are omitted by
default. Pass show_hidden=true to include them. Build artifacts (fasl
family) are always filtered so listings stay useful."
  :args ((path :type :string :required t
               :description "Directory path under a readable source root")
         (show-hidden :type :boolean :default nil
                      :description "Include dotfiles and entries that would normally be hidden."))
  :body
  (let ((entries (fs-list-directory path :show-hidden show-hidden)))
    (result id
            (make-ht "content" (text-content
                                (with-output-to-string (s)
                                  (format s "~D entries in ~A~%" (length entries) path)
                                  (loop for e across entries
                                      do (if (hash-table-p e)
                                             (format s "~A ~A~%"
                                                     (if (equal (gethash "type" e) "directory")
                                                         "[dir] " "[file]")
                                                     (gethash "name" e))
                                             (format s "~A~%" e)))))
                     "entries" entries
                     "path" path
                     "show_hidden" (json-bool show-hidden)))))

(define-tool "fs-get-project-info"
  :description "Get this session's project root (relative paths resolve against it),
how it was set (project_root_source: session, env or explicit), and the server
process's working directory (cwd), which a session's root does not move.
Fails when no project root is set."
  :args ()
  :body
  (let* ((info (fs-get-project-info))
         (workers (gethash "workers" info))
         (summary (format nil "Project root: ~A~%CWD: ~A~%Source: ~A~@[~%Workers: ~A active~]"
                          (gethash "project_root" info)
                          (or (gethash "cwd" info) "(none)")
                          (gethash "project_root_source" info)
                          (when (and workers (arrayp workers) (plusp (length workers)))
                            (length workers)))))
    (result id
            (make-ht "content" (text-content summary)
                     "project_root" (gethash "project_root" info)
                     "cwd" (gethash "cwd" info)
                     "project_root_source" (gethash "project_root_source" info)
                     "relative_cwd" (gethash "relative_cwd" info)
                     "workers" (gethash "workers" info)))))

(define-tool "fs-set-project-root"
  :description (format nil "~A Set this session's project root to a server-visible checkout path.
The file tools and this session's worker use it until the session ends."
                       (project-root-guidance))
  :args ((path :type :string :required t
               :description "Absolute path to the project root directory (a relative one
resolves against the current root, or the server's working directory when none is set,
which is rarely what you want). Choose an existing project directory. The server
refuses its HOME and all ancestors, plus /, /tmp, /home, /etc, /usr, /var, /root and
/proc, including aliases, as too broad."))
  :body
  (let ((info (fs-set-project-root path)))
    (result id
            (make-ht "content" (text-content (gethash "status" info))
                     "info" info))))
