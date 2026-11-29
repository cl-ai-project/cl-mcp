# v4 architecture rollout

RFC #486 proposes a smaller server, optional tools, and a shared source representation. It
uses v3.3.0 at `e22cf9e` as its baseline. The phases below give maintainers a way to check
each migration against the clients and Lisp programs that use v3 today. The RFC tracks
implementation and compatibility decisions. [RFC #486](https://github.com/cl-ai-project/cl-mcp/issues/486)

## Phase 0 · v3 fixes

The HTTP transport caps POST payloads at 16 MiB and returns a JSON error for malformed UTF-8.
Pool diagnostics abbreviate the init owner's session identifier. Loading the server preserves
the host's Yason array setting. Deadline waits wake when the child exits, with the same rounded
timeout budget. The REPL and macroexpander stop writing a result once its display prefix is
known. Printer-internal traversal and buffering can still precede those writes.

The main ASDF system lists `quri` and `ironclad` directly. Tool calls go straight to the
registry, and ASDF's public `test-op` still propagates a failing Rove suite.

## Phase 1 · Packages and extensions

The RFC proposes separate wire, worker, source, server, and HTTP systems with load-time
dependency checks. The extension API would register a parent tool and its worker handler.
The cl-spec adapter, scaffold generator, and HyperSpec lookup are candidates for extraction.
The existing `cl-mcp/specs` system checks cl-mcp's own contracts. Its purpose differs from
the proposed `cl-mcp-spec` adapter. [Contract bundle](specs.md)

Measure the loaded systems in fresh parent and worker images with extensions off and on.
At `e22cf9e`, `asdf:already-loaded-systems` in a fresh worker included 52 `cl-mcp/src/`
systems, among them `worker-client`, `inspect`, `tools/registry`, `utils/clgrep`, and
`tools/spec-entry`. Eclector was also loaded.
With the adapter enabled, check discovery, instructions, and a real worker call for the six
`spec-*` tools. Decide where the extension ships and which Lisp exports, launch options, and
standalone file tools existing clients can continue to use. [Phase 1 tracker](https://github.com/cl-ai-project/cl-mcp/issues/488) · [Optional tool groups](tools.md#optional-tool-groups)

## Phase 2 · Execution and transport

The proposed server and session objects would own their state. An execution backend would
support an attached Lisp image and a managed worker. Test both with the same project roots,
load locking, debugger behavior, and cancellation cases. Count worker requests for
`clos-describe`, `code-find-references`, and `lisp-macroexpand` using worker-only packages
and dependencies. The RFC targets one round trip per call. [Worker dependency paths](https://github.com/cl-ai-project/cl-mcp/issues/276)

For stdio, deliver a cancellation while a call is running and check the next call on that
REPL and on a second session. Test cooperative interruption as well as state-loss notification
after escalation. Benchmark source-loaded and pre-dumped workers with cold caches before
choosing a startup policy. Exercise the documented TCP bridge workflow when deciding its
deprecation and migration path. [Phase 2 tracker](https://github.com/cl-ai-project/cl-mcp/issues/489) · [TCP bridge](../README.md#tcp-transport-with-stdio-bridge)

Choose the MCP revisions before designing root discovery. The 2025-11-25 revision lets a server
request roots from a capable client. The 2026-07-28 revision deprecates Roots and removes HTTP
protocol sessions. Issue #132 tracks explicit handles for cross-call state. [2025-11-25 Roots](https://modelcontextprotocol.io/specification/2025-11-25/client/roots) · [2026-07-28 changes](https://modelcontextprotocol.io/specification/2026-07-28/changelog) · [Issue #132](https://github.com/cl-ai-project/cl-mcp/issues/132)

## Phase 3 · Source, tests, and tool contracts

The proposed source document would retain feature conditionals, expose source spans, and
share a lexer and symbol parser across reading, editing, search, and diagnostics. Compare
those spans on active and inactive forms, named readtables, and CRLF input. Verify which
bytes an edit changes, including dry-run and stale-guard cases. Decide how v3 auto-repair
and warnings migrate. [Feature-wrapped forms](https://github.com/cl-ai-project/cl-mcp/issues/420) · [CRLF cases](https://github.com/cl-ai-project/cl-mcp/issues/394)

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
