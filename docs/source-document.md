# Source documents

Load `cl-mcp/source` to work with a single version of a Lisp source string. Keep
the string and the nodes read-only. A new edit, even an unwritten batch step,
gets a new document. This keeps reader features, package bindings and offsets
local to the operation.

## Choosing a view

- `make-source-document` indexes lines without invoking a Lisp reader.
  `document-list-spans` walks standard syntax on demand. It returns outer list
  spans in source order, including an unfinished final list. Search saves these
  spans for the current file. It can search incomplete files and inactive branches.
- `parse-source-document` builds the index and CST together. It accepts the
  same `readtable`, `source-path`, `initial-package` and `recover` keywords as
  `parse-top-level-forms`. The latter still returns nodes and a partial read
  error as two values. The document keeps both through `document-nodes` and
  `document-read-error`. A signaled parse failure still reaches the caller.

For example, in the `cl-mcp/source` package the following returns the conditional
definition and its body as two strings.

```lisp
(let* ((doc (parse-source-document "#+(and) (progn #-(or) (defun f () 1))"))
       (wrapper (first (document-nodes doc)))
       (child (first (wrapper-definitions wrapper))))
  (values (document-slice doc (node-span child))
          (document-slice doc (node-span child :body t))))
;; => "#-(or) (defun f () 1)"
;;    "(defun f () 1)"
```

## Coordinates

Offsets count characters from zero in the original string. A span includes
`span-start` and excludes `span-end`. `document-position` returns a one-based
line and column, including at EOF. The index holds one start offset per line.
LF starts a new line and CR remains in the text. `document-line-bounds` excludes
the LF. A trailing LF gives EOF a new empty line, while an unfinished lexical
list ends on its last occupied line.

Legacy search fields named `start-byte` and `end-byte` also count characters.
Use the source snapshot for the original octets, digests and guarded writes.
Keep each span with the version that produced it.

## Conditional forms and limits

The CST keeps skipped forms and feature prefixes. For active conditionals,
`source-form-body` follows the child sharing the parent's value and end position.
This also handles stacked feature expressions. `wrapper-definitions` inspects
one level of that body and returns candidates with their own prefixes intact.
The read and edit tools apply their existing name and ambiguity rules to them.
Top-level inactive targets still use the edit selector's separate inactive read.
Inside a wrapper, an active conditional can consume a skipped sibling before
reaching its body. The edit selector rejects that combined range. Replacing it
could erase the sibling, and deleting just the body could leave the conditional
without an argument. Replacement also checks for inactive twins among direct
siblings of the target.

Lexical spans start at the opening parenthesis. A feature expression such as
`(and)` can have its own span. Search uses the match offset to distinguish
lists sharing a line, falling back to the line when the match lies between lists.
It never decides which feature is active.

The named-readtable fallback can return top-level nodes without child positions.
For opaque or skipped nodes, `node-span` with `:body t` keeps the available
outer range and wrapper discovery returns no children. Recovered listings remain
for display only. This change preserves existing repair and warning behavior.

See [document tests](../tests/source-document-test.lisp) for the boundaries and
[edit tests](../tests/lisp-edit-form-test.lisp) for byte-level guard checks.
