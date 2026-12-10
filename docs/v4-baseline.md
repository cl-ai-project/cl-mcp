# v4 baseline measurements

These are the numbers the remaining v4 work ([#489](https://github.com/cl-ai-project/cl-mcp/issues/489),
[#490](https://github.com/cl-ai-project/cl-mcp/issues/490)) will be compared against. They were
taken on `main` at `2bab96b` (v4.0.0 plus #507, #508 and #509) on 2026-12-10, with SBCL
2.5.0 (Roswell) on Linux x86_64.

To measure another revision the same way:

```bash
scripts/v4-baseline/run.sh <rev> <empty-directory>
```

The script exports `<rev>` with `git archive`, and every Lisp process it starts loads that
copy through `CL_SOURCE_REGISTRY`, with an empty FASL cache of its own. That includes the
servers under test and the workers they spawn. It never reads the working tree or the shared
FASL cache. It prints the lines quoted below to `results.txt` and keeps the raw replies. A
whole run takes about two minutes. Compare a revision only with numbers this script produced:
several of the counts below are text counts, not parses.

## Tool catalog (`tools/list`)

Each profile was measured in a fresh SBCL with no standby worker. The client sends
`initialize`, then `tools/list` with request id 1, through the public stdio entry point. Bytes
are the UTF-8 size of the reply line, including the JSON-RPC envelope and excluding the
newline.

| System | Groups | Mode | Tools | Bytes | Largest descriptors (bytes) |
|---|---|---|---:|---:|---|
| `cl-mcp` | — | pooled | 22 | 60,844 | run-tests 8,117 · repl-eval 5,966 · lisp-edit-form 5,965 · load-system 5,683 · lisp-macroexpand 4,246 |
| `cl-mcp` | cl-spec | pooled | 28 | 91,357 | spec-check 19,351 · run-tests 8,117 · … |
| `cl-mcp/compat` | — | pooled | 24 | 65,556 | as `cl-mcp` |
| `cl-mcp/compat` | cl-spec | pooled | 30 | 96,069 | spec-check 19,351 · … |
| `cl-mcp` | — | inline | 19 | 55,207 | run-tests 8,007 · repl-eval 5,856 · … |
| `cl-mcp` | cl-spec | inline | 25 | 85,060 | spec-check 19,241 · … |
| `cl-mcp/compat` | — | inline | 21 | 59,699 | |
| `cl-mcp/compat` | cl-spec | inline | 27 | 89,552 | |

The roadmap measured the 24-tool pooled catalog at 65,505 bytes at `e22cf9e`, and 30 tools at
96,018. The same catalogs are now 51 bytes larger. A pooled descriptor is 110 bytes larger
than its inline one, because it carries `agent_id`.

No descriptor declares MCP `annotations` or an `outputSchema`.

## Worker startup

`spawn-worker` was timed from launch to a completed handshake. The parent was already loaded.
The workers had a FASL cache of their own, empty before the first spawn.

| Cache | Seconds |
|---|---:|
| cold (first spawn) | 8.61 |
| warm (five spawns) | 2.46 – 2.52 |

The FASLs of the Quicklisp dependencies were compiled in that first spawn as well.

## What each image loads

These are the `cl-mcp/src/*` systems that loading one system brings into a fresh image, as
reported by `asdf:already-loaded-systems`. The line counts are those of their source files.

| Loaded system | `cl-mcp/src` systems | Their lines | Watched dependencies loaded |
|---|---:|---:|---|
| `cl-mcp` (standard parent) | 91 | 40,013 | eclector, hunchentoot |
| `cl-mcp/worker` (what a worker loads) | 60 | 24,265 | eclector |

Neither image loads the cl-spec adapter, scaffold, HyperSpec or Ironclad systems. The #488
comment counted 47 worker systems at `78ca020` by another method. Ten of today's 60 come from
#508, which split the single test-runner file into a facade and ten modules.

## Worker round trips per call

These calls went through one pooled stdio session, with the project root at the checkout and
the fixtures compiled with their real source namestrings. A call's round trips are the
`worker-rpc` calls the parent made while handling it. `guard`, `unverified` and `mismatched`
count those markers in the reply text.

| Call | Round trips | Methods | Time | Verification |
|---|---:|---|---:|---|
| `repl-eval` `(+ 1 2)`, the session's first call | 1 | eval | 3.45 s | |
| `clos-describe` fixture class `shape` | **2** | clos-describe, clos-verify-source | 0.12 s | 4 guards |
| `clos-describe` fixture generic function `area` | **2** | clos-describe, clos-verify-source | 0.09 s | 5 guards |
| `clos-describe` `local-time:timestamp` (loaded by `load-system` in the worker) | 1 | clos-describe | 0.14 s | **9 of 9 unverified**: "file is outside the readable paths" |
| `code-find-references` `probe-target` (reached through a macro) | **3** | code-find-references ×3 | 1.83 s | |
| `code-find-references` `with-probe` (a macro) | 1 | code-find-references | 0.59 s | |
| `code-find-references` `area` | 1 | code-find-references | 0.61 s | |
| `code-find-references` `local-time:timestamp-to-unix`, `project_only` false | 1 | code-find-references | 0.52 s | no references; only the project's 321 files were scanned |
| `lisp-macroexpand` file form with `sub_form` | 1 | macroexpand | 0.01 s | (already one round trip since #498) |

The first `repl-eval` includes spawning the session's worker, because the server started with
no standby.

## Source tools on inputs where readers disagree

Each fixture was given to `lisp-read-file` (collapsed), `lisp-check-parens`, `clgrep-search`
(`form_types: ["defun"]`) and a dry-run `lisp-edit-form`, in one inline server. The reference
is what SBCL's `read` returns for the file.

| Input | SBCL `read` | read-file | check-parens | clgrep-search | edit-form |
|---|---|---|---|---|---|
| `#+sbcl (progn (defun inner-active …))` (#420) | defines `inner-active` | shows `#+sbcl (progn ...)`, not the defun | balanced | **finds** it | **not found** |
| `(defun foo[1] …)` | one symbol `FOO[1]` | lists it | balanced | finds it | **not found, although its own list of candidates names `(defun foo[1])`** |
| `'foo#\|bar\|` then `after-hashbar` | one symbol; two defuns | both defuns | **reports an unclosed `#\|`**, flagged as a likely false positive | **attributes `after-hashbar` to `hash-in-symbol` and says the file does not parse** | finds `after-hashbar` |
| CRLF file (#394) | two defuns | both | balanced | finds it | finds it; the preview keeps CRLF |
| A genuinely unbalanced file (control) | — | error with the fix | error with the fix | attributes matches to the unclosed form | refused, with the fix |

On the four valid inputs, the four tools disagree with the reader in five cells.

## Static counts

These are plain text counts over the tree, made with the same patterns as RFC #486 used at
`e22cf9e`.

| | `e22cf9e` (RFC) | `2bab96b` |
|---|---:|---:|
| `src/` files / lines | 95 / 50,801 | 112 / 51,535 |
| `ext/` files / lines | — | 15 / 2,111 |
| `tests/` lines | ~69k | 71,184 |
| `specs/` lines | 14,634 | 14,631 |
| `defvar`/`defparameter` in `src/` | 358 | 376 |
| `ignore-errors` in `src/` | 358 | 350 |
| `defclass` / `defgeneric` / `restart-case` in `src/` | 1 domain class / 0 / 0 | 8 / 9 / 0 |
| response builder lines (3 files) | 4,413 | 4,382 |
| files in `src/` that scan `#\|` themselves | 9 implementations | 12 files |

The RFC counted one domain class. The 8 classes here include protocol and helper classes, so
that row is not a like-for-like comparison. The last row counts files that handle `#\|`
next to `#\#`, which is a proxy for hand-written lexers. The cl-spec adapter's 8.3k lines are
still under `src/`, and neither image loads them unless the group is enabled.

## CI

Durations are the median of the last 10 successful push runs on `main`.

| Job | Median | Range |
|---|---:|---|
| test (ubuntu-latest, full tier) | 10.4 min | 9.0 – 12.7 |
| specs | 7.0 min | 6.8 – 7.9 |
| lint | 0.8 min | 0.6 – 7.3 |

## What the remaining work is measured by

| Change | Measure | Baseline |
|---|---|---|
| Stdio cancellation (#489) | A call cancelled while it runs stops before it completes, and the next call on that REPL and on a second session works | Not supported on stdio; not measured |
| One round trip for `clos-describe` / `code-find-references` (#489) | Round trips per call, time, and `unverified` entries for worker-loaded dependencies | 2 and up to 3 round trips; 9/9 `unverified` for `local-time` |
| Pre-dumped worker core (#489) | Cold and warm spawn time, CI test time | 8.6 s cold, 2.5 s warm, CI test 10.4 min |
| Unified source layer (#490) | Disagreements with the reader in the source table, and the number of hand-written scanners | 5 cells; 12 files |
| Test runner without global `asdf:perform` methods (#490) | Whether loading an unrelated system runs cl-mcp code | Two methods in `src/test-runner/rove.lisp` |
| Tool surface and annotations (#490) | Tool count and `tools/list` bytes per profile; descriptors with `annotations` | 22 tools, 60,844 bytes; 0 with annotations |

Whether agents do better with a smaller catalog is not something these numbers show. That
needs a comparison run with agents, such as cl-harness's fixtures with only the catalog
changed.
