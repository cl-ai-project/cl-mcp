# v4 architecture rollout

RFC #486 proposes a smaller server, optional tools, and a shared source representation. It
uses v3.3.0 at `e22cf9e` as its baseline. The phases below give maintainers a way to check
each migration against the clients and Lisp programs that use v3 today. The RFC tracks
implementation and compatibility decisions. [RFC #486](https://github.com/cl-ai-project/cl-mcp/issues/486)

[v4 baseline](v4-baseline.md) records what the remaining phases are measured against, at
`2bab96b`: catalog sizes, worker startup, image load sets, worker round trips per call, source
tool disagreements, static counts and CI times. `scripts/v4-baseline/run.sh` repeats it for
`2bab96b` and later revisions; an earlier one, without `cl-mcp/compat`, makes it stop with an
error.

## Phase 0 · v3 fixes

The HTTP transport caps POST payloads at 16 MiB and returns a JSON error for malformed UTF-8.
Pool diagnostics abbreviate the init owner's session identifier. Loading the server preserves
the host's Yason array setting. Deadline waits wake when the child exits, with the same rounded
timeout budget. The REPL and macroexpander stop writing a result once its display prefix is
known. Printer-internal traversal and buffering can still precede those writes.

Phase 0 declared `quri` and `ironclad` directly. Phase 1 assigns `ironclad` to scaffolding. Tool calls go straight to the
registry, and ASDF's public `test-op` still propagates a failing Rove suite.

## Phase 1 · Packages and extensions

The public ASDF entry points are `cl-mcp/wire` for framing, `cl-mcp/source` for the source
reader, `cl-mcp/worker` for a managed worker, `cl-mcp/server` for stdio and TCP, and
`cl-mcp/http` for HTTP. Existing Lisp integrations can continue loading `cl-mcp` for its
transport entry points. The source package also exposes the [source document](source-document.md).

The three extracted extensions ship in this repository. With the worker pool enabled,
the standard server exposes 22 tools, including the standalone file and structural editing
tools. Load `cl-mcp/compat` for the previous 24-tool pooled catalog, or select the
`scaffold`, `clhs`, and `cl-spec` groups individually.
The six contract tools use `cl-mcp/ext/cl-spec` and its worker provider. The separate
`cl-mcp/specs` system checks cl-mcp's own contracts.
[Phase 1 tracker](https://github.com/cl-ai-project/cl-mcp/issues/488) · [Startup profiles and tool groups](tools.md#optional-tool-groups) · [Contract bundle](specs.md)

## Phase 2 · Execution and transport

The proposed server and session objects would own their state. An execution backend would
support an attached Lisp image and a managed worker. Test both with the same project roots,
load locking, debugger behavior, and cancellation cases. The session worker locates and expands
`lisp-macroexpand` file forms in one request using its own packages and named readtables. The
RFC also targets one round trip per call for `clos-describe` and `code-find-references`.
[Worker dependency paths](https://github.com/cl-ai-project/cl-mcp/issues/276)

For stdio, deliver a cancellation while a call is running and check the next call on that
REPL and on a second session. Test cooperative interruption as well as state-loss notification
after escalation. Benchmark source-loaded and pre-dumped workers with cold caches before
choosing a startup policy. Exercise the documented TCP bridge workflow when deciding its
deprecation and migration path. [Phase 2 tracker](https://github.com/cl-ai-project/cl-mcp/issues/489) · [TCP bridge](../README.md#tcp-transport-with-stdio-bridge)

Choose the MCP revisions before designing root discovery. The 2025-11-25 revision lets a server
request roots from a capable client. The 2026-07-28 revision deprecates Roots and removes HTTP
protocol sessions. Issue #132 tracks explicit handles for cross-call state. [2025-11-25 Roots](https://modelcontextprotocol.io/specification/2025-11-25/client/roots) · [2026-07-28 changes](https://modelcontextprotocol.io/specification/2026-07-28/changelog) · [Issue #132](https://github.com/cl-ai-project/cl-mcp/issues/132)

## Phase 3 · Source, tests, and tool contracts

Search, delimiter diagnostics and patch checks now share the standard-syntax
traversal in [source-lexer](../src/source-lexer.lisp). It tracks token boundaries,
escapes, comments and source positions without loading the project. The shared
form selector also handles [literal names ending in numeric brackets](tools.md#lisp-edit-form).
The CST reader and indentation repair still have their own responsibilities.

The [source document](source-document.md) shares a line index and span conventions across
the CST reader, search, references and repair diagnostics. Reading and both editing tools
now descend into active feature-wrapped definitions. Regression tests compare search and
edit ranges and check CRLF bytes, dry runs, stale guards and partial named-readtable reads.
Remaining work includes a common symbol parser, child spans for custom syntax where
available, and the v4 defaults for auto-repair and warnings.
[Feature-wrapped forms](https://github.com/cl-ai-project/cl-mcp/issues/420) · [CRLF cases](https://github.com/cl-ai-project/cl-mcp/issues/394)

The test runner would share the ASDF reloader and dispatch to Rove, FiveAM, Prove, and ASDF
backends. Check test selection with two systems that define the same test name and inspect
the ASDF methods in a shared image before and after loading the runner. [Rove selection regression](https://github.com/cl-ai-project/cl-mcp/pull/480)

The RFC proposes roughly twelve core tools, MCP annotations, and one result model for text
and structured output. At `e22cf9e`, a pooled `tools/list` with request ID 1 returned 24
tools in 65,505 UTF-8 bytes, or 30 in 96,018 bytes with the cl-spec group enabled. These
counts include the JSON-RPC envelope and exclude the transport newline. Repeat the same
request in a fresh image for each profile.
Exercise retained tool names and the negotiated response shape on older clients. Decide the
alias lifetime and announce any replacements before removing public names. [Phase 3 tracker](https://github.com/cl-ai-project/cl-mcp/issues/490) · [Versioned test reports](https://github.com/cl-ai-project/cl-mcp/pull/403)
