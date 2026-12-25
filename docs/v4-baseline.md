# v4 baseline measurements

These are the numbers the remaining v4 work ([#489](https://github.com/cl-ai-project/cl-mcp/issues/489),
[#490](https://github.com/cl-ai-project/cl-mcp/issues/490)) will be compared against. They were
taken on `main` at `2bab96b` (v4.0.0 plus the merges of #471, #494, #507, #508 and #509) on
2026-12-10, with SBCL
2.5.0 (Roswell) on Linux x86_64.

To measure another revision the same way:

```bash
scripts/v4-baseline/run.sh <rev> <empty-directory>
```

The script exports `<rev>` with `git archive`, and every Lisp process it starts loads that
copy through `CL_SOURCE_REGISTRY`, with an empty FASL cache of its own. That includes the
servers under test and the workers they spawn. It never reads the working tree or the shared
FASL cache. It refuses a directory that is not empty: `git archive` stamps the sources with
the commit time, so FASLs left by an earlier run would look current and be loaded as they are.
No measurement has a standby worker (`CL_MCP_WORKER_POOL_WARMUP=0`), and an inherited
`MCP_PROJECT_ROOT` is unset. The script prints the lines quoted below to `results.txt` and keeps
the raw replies. A whole run takes about two minutes, and it exits non-zero when a step fails.
Compare a revision only with numbers this script produced: several of the counts below are text
counts, not parses.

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

Measured with the same request and environment at `e22cf9e` (`run.sh` itself stops there,
since that revision has no `cl-mcp/compat`), where `cl-mcp` still served all 24 tools, the pooled
catalog was 65,473 bytes, and 95,986 with cl-spec. The same catalogs are now 83 bytes larger:
`pool-status` grew by 79 and `lisp-macroexpand` by 4. (The roadmap's 65,505 and 96,018 were
measured another way.) A pooled descriptor is 109 or 110 bytes larger than its inline one,
because it carries `agent_id`.

No descriptor declares MCP `annotations` or an `outputSchema` (the `annotations=` and
`output_schema=` fields of each `TOOLS_LIST` line).

## Worker startup

`spawn-worker` was timed from launch to a completed handshake. The parent was already loaded.
The workers had a FASL cache of their own, empty before the first spawn.

| Cache | Seconds |
|---|---:|
| cold (first spawn), one sample; other runs gave 8.66 – 8.84 | 8.59 |
| warm (five spawns) | 2.48 – 2.54 |

The FASLs of the Quicklisp dependencies were compiled in that first spawn as well.

## What each image loads

These are the `cl-mcp/src/*` systems that loading one system brings into a fresh image, as
reported by `asdf:already-loaded-systems`. The line counts are those of their source files.

| Loaded system | `cl-mcp/src` systems | Their lines | Watched dependencies loaded |
|---|---:|---:|---|
| `cl-mcp` (standard parent) | 91 | 40,013 | eclector, hunchentoot |
| `cl-mcp/worker` (what a worker loads) | 60 | 24,265 | eclector |

Only systems named `cl-mcp/src/...` are counted; the root systems (`cl-mcp`, `cl-mcp/main`,
`cl-mcp/worker` and the like) and anything under `ext/` are not. Code moved out of `src/`
would therefore read as a smaller image here without being one.

Neither image loads the cl-spec adapter, scaffold, HyperSpec or Ironclad systems. The #488
comment counted 47 worker systems at `78ca020` by another method. Ten of today's 60 come from
#508, which split the single test-runner file into a facade and ten modules.

## Worker round trips per call

These calls went through one pooled stdio session, with the project root at the checkout and
the fixtures compiled with their real source namestrings. A call's round trips are the
requests the proxy sent to the worker while handling it (the proxy's cached `worker-rpc`). The
pool's own `worker/set-project-root`, sent when it binds a worker, goes around the proxy and is
not counted, and neither would be a request a later revision sends by another path: such a
change must move the counter with it, or the figures read low. `guard`, `unverified` and
`mismatched` count those markers in the reply text, and `scanned` is the number of files
`code-find-references` says its source scan read.
Each call has the opening its reply must have; a reply that does not open that way, or a worker
call with no round trip counted, is printed as `RPC_ERROR` and fails the run, since several
tools answer a failure (a missing package, an error in `repl-eval`) without `isError`.

The round trips and markers were the same in three runs; the times are the range over those
runs, in the same cache. A difference of a few hundredths of a second is within that spread.

| Call | Round trips | Methods | Time | Verification |
|---|---:|---|---:|---|
| `repl-eval` `(+ 1 2)`, the session's first call | 1 | eval | 2.82 – 2.85 s | |
| `clos-describe` fixture class `shape` | **2** | clos-describe, clos-verify-source | 0.11 – 0.16 s | 4 guards |
| `clos-describe` fixture generic function `area` | **2** | clos-describe, clos-verify-source | 0.08 – 0.12 s | 5 guards |
| `clos-describe` `local-time:timestamp` (loaded by `load-system` in the worker) | 1 | clos-describe | 0.16 – 0.20 s | **9 of 9 unverified**: "file is outside the readable paths" |
| `code-find-references` `probe-target` (reached through a macro) | **3** | code-find-references ×3 | 1.63 – 1.64 s | |
| `code-find-references` `with-probe` (a macro) | 1 | code-find-references | 0.50 – 0.52 s | |
| `code-find-references` `area` | 1 | code-find-references | 0.53 – 0.55 s | |
| `code-find-references` `local-time:timestamp-to-unix`, `project_only` false | 1 | code-find-references | 0.46 – 0.47 s | `scanned=321`: only the project's files, not local-time's. The function has no callers, so "no references" is right either way; the measure is what was scanned |
| `lisp-macroexpand` file form with `sub_form` | 1 | macroexpand | 0.01 – 0.02 s | (already one round trip since #498) |

The first `repl-eval` includes spawning the session's worker, because the server started with
no standby.

## Source tools on inputs where readers disagree

Each fixture was given to `lisp-read-file` (collapsed), `lisp-check-parens`, `clgrep-search`
(`form_types: ["defun"]`) and a dry-run `lisp-edit-form`, in one inline server. The reference
is what SBCL's `read` returns for the file. A tool's own refusal is a result here; a missing
reply, a JSON-RPC error, an empty text or a project root that was not set fails the run.

| Input | SBCL `read` | read-file | check-parens | clgrep-search | edit-form |
|---|---|---|---|---|---|
| `#+sbcl (progn (defun inner-active …))` (#420) | defines `inner-active` | shows `#+sbcl (progn ...)`, not the defun | balanced | finds it | **not found** |
| `(defun foo[1] …)` | one symbol `FOO[1]` | lists it | balanced | finds it | **not found, although its own list of candidates names `(defun foo[1])`** |
| `'foo#\|bar\|` then `after-hashbar` | one symbol; two defuns | both defuns | **reports an unclosed `#\|`**, flagged as a likely false positive | **attributes `after-hashbar` to `hash-in-symbol` and says the file does not parse** | finds `after-hashbar` |
| CRLF file (#394) | two defuns | both | balanced | finds it | finds it; the preview keeps CRLF |
| A genuinely unbalanced file (control) | — | error with the fix | error with the fix | attributes matches to the unclosed form | refused, with the fix |

A cell counts as a disagreement when a tool's answer about a valid file contradicts what
`read` returns: it cannot find a definition the reader sees, reports an error in a file the
reader reads, or names the wrong form. On the four valid inputs that is four cells, in bold:
`lisp-edit-form` twice, `lisp-check-parens` and `clgrep-search` once each. `lisp-read-file`
showing the `progn` collapsed is not counted, since the `progn` is the top-level form. The
`foo[1]` and `foo#|bar|` cells are #511 and #512.

## Static counts

These are plain text counts over the tree, made by `static.py`. Both columns come from that
script, run on an export of each revision.

| | `e22cf9e` (RFC #486) | `2bab96b` |
|---|---:|---:|
| `src/` files / lines | 95 / 50,801 | 112 / 51,535 |
| `ext/` files / lines | — | 15 / 2,111 |
| `tests/` files / lines | 134 / 68,737 | 150 / 71,184 |
| `specs/` lines (the directory; the root `specs.lisp` is not counted) | 14,465 | 14,631 |
| `defvar`/`defparameter` in `src/` | 360 | 376 |
| `ignore-errors` in `src/` | 358 | 350 |
| `defclass` / `defgeneric` / `restart-case` in `src/` | 7 / 4 / 0 | 8 / 9 / 0 |
| response builder lines (3 files) | 4,413 | 4,382 |
| files in `src/` and `ext/` containing both `#\|` and `#\#` | 12 | 12 |
| cl-spec adapter lines (`spec-*.lisp` files under `src/`) | 8,288 | 8,413 |

The RFC's own text gives some of these differently, because it counted another way: 358
`defvar`/`defparameter`, one domain class, 14,634 lines of specs (with `specs.lisp`) and nine
hand-written lexers (implementations, not files). Those are not comparable with this script's
output, so they are not used here. The `#\|` row counts files that contain both character
literals anywhere, a proxy for hand-written lexers; the same twelve files have them at both
revisions. The cl-spec adapter is still under `src/`, and neither image loads it unless the
group is enabled.

## CI

Durations are the median of the last 10 successful push runs on `main`, read from `gh run list`
on 2026-12-10; `run.sh` does not take them.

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
| Unified source layer (#490) | Disagreements with the reader in the source table, and the number of hand-written scanners | 4 cells; 12 files |
| Test runner without global `asdf:perform` methods (#490) | Whether loading an unrelated system runs cl-mcp code | Two methods in `src/test-runner/rove.lisp` |
| Tool surface and annotations (#490) | Tool count and `tools/list` bytes per profile; descriptors with `annotations` | 22 tools, 60,844 bytes; 0 with annotations |

Whether agents do better with a smaller catalog is not something these numbers show. That
needs a comparison run with agents, such as cl-harness's fixtures with only the catalog
changed.
