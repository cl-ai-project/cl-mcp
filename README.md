# cl-mcp
[![CI](https://github.com/cl-ai-project/cl-mcp/actions/workflows/ci.yml/badge.svg?branch=main)](https://github.com/cl-ai-project/cl-mcp/actions/workflows/ci.yml)
[![Lint](https://github.com/cl-ai-project/cl-mcp/actions/workflows/lint.yml/badge.svg?branch=main)](https://github.com/cl-ai-project/cl-mcp/actions/workflows/lint.yml)

A Model Context Protocol (MCP) server for Common Lisp, providing JSON-RPC 2.0
over stdio, TCP, and HTTP (Streamable HTTP). It enables AI agents to interact
with Common Lisp environments through structured tools for REPL evaluation,
system loading, file operations, code introspection, and structure-aware editing.

## Features
- **REPL evaluation with object inspection** — evaluate forms, drill down into complex results (CLOS instances, hash-tables, etc.), and capture structured error context with stack frames and local variables
- **Sandboxed file operations** — read/write/list files restricted to the project root and ASDF system source directories, preventing accidental access outside the project
- **Structure-aware Lisp editing** — replace, insert, and patch top-level forms using Eclector CST parsing with automatic parinfer repair, preserving formatting and comments
- **Code intelligence** — symbol lookup and description; callers with their exact call sites and the tests that exercise them; CLOS class hierarchies, slots and generic-function methods; macroexpansion of a form straight from its file; Lisp-aware search and file viewing with collapsed signatures; optional CLHS lookup
- **Structured test runner** — run Rove, FiveAM and prove tests with pass/fail counts, failure details, and source locations
- **Worker pool isolation** — eval-dependent tools run in isolated child SBCL processes with automatic crash recovery, circuit breaker, and per-session affinity; an optional init hook can start your app inside the worker
- **Three transports** — stdio, TCP (multi-client), and Streamable HTTP (for Claude Code, Codex and other HTTP clients)
- **Optional project scaffolding** — generate a throwaway package-inferred project with Rove or FiveAM tests
- **Optional contract checking** — the `cl-spec` tool group (off by default) lists, reads and checks [cl-spec](https://github.com/masatoi/cl-spec) contracts; see [Optional tool groups](docs/tools.md#optional-tool-groups)

### Tools at a glance

| Category | Tool | Purpose | Runs in |
|---|---|---|---|
| Project & files | `fs-set-project-root` | Set this session's project root | parent (the worker follows) |
| | `fs-get-project-info` | Show the root and working directory | parent |
| | `fs-read-file` / `fs-write-file` / `fs-list-directory` | Text I/O inside the allowed roots | parent |
| `scaffold` (opt-in) | `project-scaffold` | Generate a new project skeleton | parent |
| Lisp source | `lisp-read-file` | Collapsed or pattern-expanded view of a file | parent |
| | `lisp-edit-form` / `lisp-patch-form` | Replace, insert or delete a top-level form; scoped text patch | parent |
| | `lisp-check-parens` | Diagnose unbalanced delimiters and suggest the fix | parent |
| | `clgrep-search` | Lisp-aware grep that reports the enclosing form; no loading needed | parent |
| | `lisp-macroexpand` | Expand a macro call from a file or a code string | parent locates, worker expands |
| REPL | `repl-eval` | Evaluate forms, with backtraces and locals on error | worker |
| | `inspect-object` | Drill into a result object | worker |
| | `load-system` | Load or reload an ASDF system | worker |
| | `run-tests` | Run one system or [several with one reload](docs/tools.md#run-several-test-systems) and get per-system results | worker |
| Introspection | `code-find` / `code-describe` | Definition location; signature and documentation | worker |
| | `code-find-references` | Callers, call sites and affected tests | worker (xref) + parent (source scan) |
| | `clos-describe` | Classes, slots and generic-function methods | worker, verified against source by the parent |
| `clhs` (opt-in) | `clhs-lookup` | Common Lisp HyperSpec | parent |
| Pool | `pool-status` / `pool-kill-worker` | Diagnose or replace the session's worker | parent |
| `cl-spec` (opt-in) | `spec-list`, `spec-symbol`, `spec-describe`, `spec-check`, `spec-check-input`, `spec-check-batch` | Discover contracts, check a concrete input, or run generated checks | worker |

For every tool's input/output schema, see [docs/tools.md](docs/tools.md).

With the standard `#.` and `#S` reader macros, source reading, editing, and patching
preserve the expressions and literals without evaluating the expressions or invoking
structure constructors. Named readtables that redefine either macro run their own
reader code during parsing. The [source reading details](docs/tools.md#lisp-read-file)
describe how the forms are displayed.

## Requirements
- SBCL 2.x (developed with SBCL 2.5.x)
- Quicklisp (optional; pure ASDF also works)
- Dependencies (via ASDF/Quicklisp): runtime — `alexandria`, `cl-ppcre`, `yason`, `usocket`, `bordeaux-threads`, `eclector`, `hunchentoot`, `named-readtables`; tests — `rove`; optional — `ironclad` (scaffolding), `fiveam` (for running FiveAM suites), `clhs` (loaded on-demand by `clhs-lookup` tool), `swank` (only for `MCP_WORKER_SWANK`), `cl-spec` (only for the `cl-spec` tool group).

## Quick Start

### Install

```bash
# Install from Roswell
ros install cl-ai-project/cl-mcp

# or fetch from GitHub
cd ~/common-lisp
git clone https://github.com/cl-ai-project/cl-mcp.git
```
Load and run from an existing REPL:

```lisp
(asdf:load-system :cl-mcp)  ; or (ql:quickload :cl-mcp) if using Quicklisp

;; Start the HTTP server on port 3000 (the default)
(cl-mcp:start-http-server :port 3000)

;; Or start the TCP transport on port 12345, accepting clients until stopped
(cl-mcp:ensure-tcp-server-thread :port 12345)
```

Or run a minimal stdio loop (one JSON-RPC line per request):

```bash
# With Roswell
ros run -s cl-mcp -e "(cl-mcp:run :transport :stdio)"

# With a plain sbcl command
sbcl --eval '(require :asdf)' \
     --eval '(asdf:load-system :cl-mcp)' \
     --eval '(cl-mcp:run :transport :stdio)'
```

The standard `cl-mcp` system leaves optional providers unloaded in a fresh image.
With the default worker pool enabled, it advertises 22 tools. Load `cl-mcp/compat`
for the previous 24-tool pooled catalog. ASDF loads and enables the `scaffold`
and `clhs` providers with this profile, adding `project-scaffold` and `clhs-lookup`.
In inline mode the two profiles advertise 19 and 21 tools, respectively.
Both profiles use `cl-mcp:run`.
To enable individual groups, set `MCP_ENABLE_TOOL_GROUPS` or supply `:tool-groups` at startup.

On a fresh Quicklisp installation, run `(ql:quickload "cl-mcp/compat")` to install the
compatibility profile and its dependencies. For scaffolding on the standard profile,
install the server and provider with `(ql:quickload '("cl-mcp" "cl-mcp/ext/scaffold"))`,
then start the server with `MCP_ENABLE_TOOL_GROUPS=scaffold`.

```bash
# Previous pooled catalog (24 tools)
ros run -s cl-mcp/compat -e '(cl-mcp:run :transport :stdio)'

# Standard pooled catalog plus the six contract tools (28 tools)
MCP_ENABLE_TOOL_GROUPS=cl-spec ros run -s cl-mcp -e '(cl-mcp:run :transport :stdio)'
```

**Project root**: File operations require a project root to be set. The root
belongs to the session that sets it, with `fs-set-project-root` or with
`initialize`'s `rootPath`/`rootUri`: several agents can share one server and
work on different projects, and none of them moves another's root.
`MCP_PROJECT_ROOT`, when set, is the default for a session that sets none. If it
is not set, a session's first file access returns an error prompting it to call
`fs-set-project-root`; AI agents handle this by setting it to their working
directory. A session's own root lasts as long as the session, so a reconnect -- a
new HTTP session or TCP connection -- starts from `MCP_PROJECT_ROOT` when it is set,
and otherwise without a root, and has to set its own again.

### System Prompts

The `prompts/` directory contains system prompts that teach AI agents how to
use cl-mcp tools effectively:

- [`repl-driven-development.md`](prompts/repl-driven-development.md) covers the
  REPL workflow, tool selection, editing and troubleshooting. Its
  [failure investigation steps](prompts/repl-driven-development.md#investigating-a-failure)
  explain how to find a saved diagnostic, choose a value that distinguishes
  possible causes and check the same input before and after a fix.
- **`common-lisp-expert.md`** — Production-quality Common Lisp coding standards,
  CLOS/conditions/restarts conventions, and TDD with Rove
- **`cl-spec-driven-development.md`** — Contract-driven workflow for the
  optional `cl-spec` tool group: finding and writing Function Specs and
  Properties, baselines, seed replay, and reading `spec-check` verdicts.
  Supplements the two prompts above rather than replacing them

cl-mcp also sends a short summary of the first, and of the third when the
`cl-spec` group is enabled, as its MCP server instructions (see [Server
instructions](docs/tools.md#server-instructions)), so a client that honours
them gets the essentials without any setup. Reference
the full prompts from your project's `CLAUDE.md` (or equivalent) when you want
the complete guide, or when your client ignores server instructions:

```markdown
# CLAUDE.md
@prompts/repl-driven-development.md
@prompts/common-lisp-expert.md
```

The `@` lines rely on the client to load the referenced files. If your client
doesn't expand them, include the guide text in its project instructions or
ask it to read the guide before investigating a failure. For an existing
project, check which copy of the guide those instructions refer to.

The full guide includes the reminder below. If your project uses an older
copy and provides tools for earlier failures, you can also put this line
at the top of the project instructions, before the guide reference.

> When investigating a reported failure, use tool search if available to look for diagnostics, logs or a saved error report before concluding that the failing input is gone.

If you enable the `cl-spec` tool group (see
[Optional tool groups](docs/tools.md#optional-tool-groups)), add the third
prompt as well. Leave it out otherwise: without the group, the tools it
describes are not in the agent's tool list.

```markdown
@prompts/cl-spec-driven-development.md
```

### Claude Code

#### HTTP transport (recommended)

Start the HTTP server from your REPL and keep using it alongside Claude Code.

```lisp
(asdf:load-system :cl-mcp)  ; or (ql:quickload :cl-mcp)

;; Serve MCP from the current Lisp image on port 3000
(cl-mcp:start-http-server :port 3000 :worker-pool nil)

;; Server is now running at http://127.0.0.1:3000/mcp
;; You can continue using your REPL normally
(+ 1 2)  ; => 3

;; Stop the server when done
(cl-mcp:stop-http-server)
```

This example uses the host's debugger. If you will leave the server unattended,
use the default worker pool by omitting `:worker-pool nil`.

Register it with Claude Code:

```bash
claude mcp add --transport http cl-mcp http://127.0.0.1:3000/mcp
```

or write the entry yourself, in the project's `.mcp.json` (or `~/.claude.json` for all projects):

```json
{
  "mcpServers": {
    "cl-mcp": {
      "type": "http",
      "url": "http://127.0.0.1:3000/mcp"
    }
  }
}
```

`start-http-server` also takes `:token :generate` (or a token string) to require an
`Authorization: Bearer <token>` header on requests other than `OPTIONS` preflights.
The generated token is printed to `*error-output*`.

A successful HTTP initialization supplies `Mcp-Session-Id` and returns the negotiated
`protocolVersion` in the JSON result. Send that session ID and the negotiated version
(`MCP-Protocol-Version`) on subsequent requests. A conflicting version gets HTTP 400.
An unknown or retired session gets HTTP 404. Notifications and client responses receive
HTTP 202 with an empty body.

Send POST bodies as UTF-8 JSON. The default limit is 16 MiB per request and
counts payload bytes across all chunks. An oversized body receives HTTP 413.
Malformed UTF-8 receives HTTP 400 with JSON-RPC parse error `-32700`.
The server closes the connection when it refuses a request with unread body data.

A TCP request line that is not valid UTF-8 is answered with a parse error
(`-32700`) and the connection goes on. Over stdio the same bytes are decoded with
U+FFFD in place of each invalid sequence (SBCL reads stdin that way), and the
request runs.

Across transports, an unknown requested version negotiates the server’s preferred supported
version. A session using 2025-03-26 accepts JSON-RPC batches after initialization. The
other supported revisions use individual messages.

With `:worker-pool nil`, Claude Code uses the Lisp image that started the HTTP server.
You can inspect that state from SLIME/Sly while Claude Code works through MCP.
Omitting `:worker-pool` uses the server's configured mode, which defaults to isolated
per-session workers.

#### Stdio transport

For a simpler setup where Claude Code manages the server process directly:

```json
{
  "mcpServers": {
    "cl-mcp": {
      "type": "stdio",
      "command": "ros",
      "args": ["run", "-s", "cl-mcp", "-e", "(cl-mcp:run)"],
      "env": {
        "MCP_ENABLE_TOOL_GROUPS": "cl-spec"
      }
    }
  }
}
```

The `env` entry is optional; it turns on the `cl-spec` tool group (see
[Optional tool groups](docs/tools.md#optional-tool-groups)). Any variable from
[Environment Variables](#environment-variables) can be passed the same way.

Stdio is easy to configure but the Lisp process is owned by Claude Code,
making manual intervention from SLIME or another REPL difficult.

### Codex

Configure in either of these files. Both take the same `[mcp_servers.<name>]` tables.

| File | Applies to |
|------|------------|
| User file: `~/.codex/config.toml`, or `$CODEX_HOME/config.toml` if you set `CODEX_HOME` | Every project. `codex mcp add` always writes to this file. |
| Project file: `.codex/config.toml` at the root of a project's repository | That project only. Commit it to share the setup. |

Codex reads the project file only in a project that you trust, that is, one with
`trust_level = "trusted"` under `[projects."/path/to/project"]` in the user file.
Run `codex mcp list` in the project to see which servers are in effect.

If both files have an entry of the same name, Codex merges the two key by key, and the
project file wins where both set the same key. Do not give one name a `url` in one file
and a `command` in the other: Codex then stops with `url is not supported for stdio`.
The examples below therefore use `cl-mcp-http` for HTTP and `cl-mcp` for stdio, which is
also the name in this repository's own project file. If both are in effect, Codex has two
servers, each with its own Lisp image. To drop one from the user file, run
`codex mcp remove <name>`.

#### HTTP transport

Codex connects to an HTTP server by itself, without a bridge. Start the server as shown
for [Claude Code](#http-transport-recommended), then register its address. To use the server
in one project, write this in the project file:

```toml
[mcp_servers.cl-mcp-http]
url = "http://127.0.0.1:3000/mcp"
```

To register it for every project, run the command below. Codex then tries the server in
every project, even when you have not started it.

```bash
codex mcp add cl-mcp-http --url http://127.0.0.1:3000/mcp
```

`codex mcp add` replaces the whole entry of the same name in the user file without asking.
Settings that the new command does not give, such as `env`, timeouts or
`bearer_token_env_var`, are lost.

If you started the server with `:token`, put the token in an environment variable, such as
`CL_MCP_TOKEN`, and name that variable with `bearer_token_env_var = "CL_MCP_TOKEN"` in the
entry, or with `--bearer-token-env-var CL_MCP_TOKEN` on the command.

#### Stdio transport

The simplest setup — Codex spawns and manages the server process:

```toml
[mcp_servers.cl-mcp]
command = "ros"
args = ["run", "-s", "cl-mcp", "-e", "(cl-mcp:run)"]
```

As with Claude Code's stdio mode, the Lisp process is owned by Codex and
not easily accessible from SLIME or another REPL.

### Clients that support only stdio

Usually, let the client start cl-mcp, with the same command and arguments as in the
[stdio setup for Claude Code](#stdio-transport). The bridge below is for connecting such a
client to a server that you started. Claude Code and Codex do not need it, because they
support HTTP.

#### TCP transport with stdio bridge

Start a TCP server from your REPL, then point the client at it via the bundled
Python bridge that translates stdio ↔ TCP:

```lisp
;; In your REPL: keep accepting clients, so the client can reconnect after a restart
(asdf:load-system :cl-mcp)
(cl-mcp:ensure-tcp-server-thread :port 12345)
```

```json
{
  "mcpServers": {
    "cl-mcp": {
      "command": "python3",
      "args": ["/path/to/cl-mcp/scripts/stdio_tcp_bridge.py", "--host", "127.0.0.1", "--port", "12345"]
    }
  }
}
```

The client does not start the bridge from the cl-mcp checkout, so give the script's absolute path.
`--host` and `--port` default to `127.0.0.1` and `12345`; the bridge also reads
`LISP_MCP_HOST` and `LISP_MCP_PORT`. (`cl-mcp:start-tcp-server-thread` serves a single
client and then stops unless given `:accept-once nil`.)

You keep your SLIME/Sly session while the client works through the bridge.

## Worker Pool Isolation

Eval-dependent tools (`repl-eval`, `load-system`, `run-tests`, `code-*`,
`clos-describe`, `lisp-macroexpand`, `inspect-object`, and the optional `spec-*` tools)
run in isolated child SBCL processes. Each session gets
a dedicated worker with automatic crash recovery and circuit breaker protection.
File-system and editing tools run inline in the parent process, each request under
its own session's project root.

For concurrent calls to the same REPL, `repl-eval` lets you
[limit how long a call can wait to start](docs/tools.md#limiting-the-wait-for-a-busy-repl)
with `queue_timeout_seconds`. The evaluation still gets its full `timeout_seconds`.
For large results you only need to print once, set
[`retain_result` to `false`](docs/tools.md#returning-a-large-value-once)
to skip both the inspection handle and the preview.

With the worker pool enabled, a worker crash loses all worker-local Lisp state
(loaded systems, definitions, packages, and REPL state). Any in-flight call
that observes the crash fails. The pool normally attempts recovery; if it
supplies a replacement, that worker starts with fresh Lisp state. The circuit
breaker can halt automatic recovery after repeated crashes. In diagnostic logs,
`worker.crashed` can initially report `exit_status=running` after TCP EOF; that
is a provisional snapshot. Use the later `worker.reaped` event for the final
process exit status.

For a pooled SBCL worker request, a condition that no existing handler resolves
and that reaches the debugger path is observed and aborted as that request's
structured failure. This preserves the worker for later requests, but it does
not roll back side effects made before the failure. A process exit such as
SB-EXT:EXIT remains a real worker crash and follows normal EOF/reaper recovery.

**Keep the default worker pool for unattended calls.** Inline execution leaves
debugger policy to the host, so you can keep using an attached SLIME or SLY
debugger. An explicit `invoke-debugger` can leave a request waiting for input
or terminate a noninteractive server before it sends a JSON reply. An evaluation
timeout cannot guarantee a reply if the host exits.

To use the host image, set `MCP_NO_WORKER_POOL=1` or pass `:worker-pool nil`.
The environment variable sets the initial mode. An explicit `:worker-pool`
setting takes precedence and survives extension loading during initialization.

```lisp
(cl-mcp:run :transport :stdio :worker-pool nil)
```

See [debugging and recovery](docs/tools.md#debugging-and-recovery) for what
survives a failure and how to select a restart within the evaluation.

## Environment Variables

| Variable | Purpose | Default |
|----------|---------|---------|
| `MCP_PROJECT_ROOT` | Default project root for sessions that set none of their own | (not set: each session sets its own) |
| `MCP_LOG_LEVEL` | Log level: `debug`, `info`, `warn` (or `warning`), `error`; an unrecognized value is ignored | `debug` |
| `MCP_LOG_FILE` | Also log to a file, named `<stem>-<timestamp>-<pid>.<ext>` beside the given path; workers do not inherit it | (stderr only) |
| `MCP_NO_WORKER_POOL` | Any non-empty value (even `0`) disables worker pool isolation | (not set = pool enabled) |
| `MCP_ENABLE_TOOL_GROUPS` | Optional tool groups to enable, separated by commas or spaces and matched case-insensitively. Built-in groups are `cl-spec`, `scaffold`, `clhs` and `coalton`. Read when the system loads. The `:tool-groups` argument of `run`, `start-http-server`, `serve-tcp`, `start-tcp-server-thread` and `ensure-tcp-server-thread` overrides it | empty (the compatibility profile includes `scaffold` and `clhs`) |
| `MCP_WORKER_SWANK` | Any non-empty value makes each worker `(ql:quickload :swank)` and start a Swank server on a free port, reported in the `worker.swank.started` log event (needs Quicklisp in the worker; without it the worker runs without Swank) | (off) |
| `MCP_WORKER_DYNAMIC_SPACE_SIZE` | Override each new worker's SBCL heap, for example `4GB`. Use decimal digits without a leading zero, optionally followed by `KB`, `MB`, `GB` or `TB` (case insensitive). Bare numbers mean MB. Range: `128MB` through `1TB`. The server passes the size to Roswell or SBCL at launch and removes the variable from the worker environment. The parent heap and saved Roswell configuration stay unchanged. | Unset, empty or invalid values keep Roswell's configured size or bare SBCL's default. Each distinct invalid nonempty value triggers one warning. |
| `CL_MCP_WORKER_POOL_WARMUP` | Number of standby workers to maintain (non-negative integer) | `1` |
| `CL_MCP_MAX_POOL_SIZE` | Maximum total workers, bound + standby (positive integer) | `16` |
| `CL_MCP_DEDICATED_REPL_IDLE_SECONDS` | Seconds of inactivity before a dedicated worker is retired (`0` disables idle retirement) | `900` |
| `CL_MCP_HTTP_WORKER_IDLE_SECONDS` | Seconds an HTTP session can sit idle before its default worker is released. The singleton runtime owner is exempt. Set to `0` to disable. | `900` |
| `MCP_WORKER_INIT_SYSTEM` | ASDF system to load on worker assignment (master gate for the init hook) | (unset = off) |
| `MCP_WORKER_INIT_ENTRY` | `PKG:SYMBOL` nullary thunk run after the load (preferred activation) | (none) |
| `MCP_WORKER_INIT_EVAL` | Lisp form run via repl-eval as an escape hatch | (none) |
| `MCP_WORKER_INIT_PACKAGE` | Package used to read/eval `MCP_WORKER_INIT_EVAL` | `CL-USER` |
| `MCP_WORKER_INIT_MAX_FAILURES` | Soft singleton init failures before init auto-retry latches off | `1` |
| `MCP_WORKER_INIT_MODE` | `singleton` elects one runtime owner. `per-worker` prepares every assigned worker before its first application call | `singleton` |
| `MCP_WORKER_INIT_WAIT_SECONDS` | Seconds an application call waits for per-worker setup. Use a non-negative integer. Set `0` to return immediately if setup is pending | `45` |
| `MCP_WORKER_INIT_DEPENDENCY_WARNINGS` | Set to `warn` to allow dependency compiler warnings during init | `strict` |

### Tuning warmup for cold-start handshakes

The worker pool warms its standbys asynchronously once `cl-mcp:run`
returns control to the MCP transport, so the stdio handshake is not
blocked on subprocess launches. If you still see your MCP client
report `Failed to connect` on a cold FASL cache — for example the
first cl-mcp invocation after a system upgrade — set
`CL_MCP_WORKER_POOL_WARMUP=0` to skip pre-spawning entirely. Workers
are then created on demand the first time a session needs one,
trading first-eval latency for the smallest possible startup
footprint. Once your client establishes the session you can ignore
the warmup; the pool will grow as sessions arrive.

Workers that share a writable ASDF cache coordinate startup through a lock
beside the worker's compiled `main.fasl`. A cold build takes exclusive access.
Workers can load current FASLs concurrently. When that directory is read-only,
workers use their common user cache directory for the lock.

### Running an app inside a worker (init hook)

Set `MCP_WORKER_INIT_SYSTEM` (and optionally `MCP_WORKER_INIT_ENTRY`) to have
the pool run a startup routine. By default it runs inside the single worker elected as the
"runtime owner" when a session binds it. This lets an app (e.g. a web server)
run in the same process that serves `repl-eval`/`load-system`, so hot-reload
lands in the app's process, while the parent keeps the persistent `/mcp`
endpoint. `pool-kill-worker` restarts the runtime without dropping `/mcp`.

- The init runs on a background thread under a worker-global ASDF load lock,
  so it never races a `load-system` RPC.
- `MCP_WORKER_INIT_SYSTEM` is loaded the way the `load-system` tool loads: a
  file that compiles with a full `WARNING` is refused, as `asdf:load-system`
  refuses it, and the init fails. `ql:quickload` muffles such warnings, so an
  app that has only ever been quickloaded can meet this the first time its
  files are compiled here; `load-system` on it names the warning and its place.
- In singleton mode, init failures never trip the crash circuit breaker; a failed init leaves a
  plain, usable REPL worker. Check `pool-status` (`init_owner_session`,
  `init_disabled`, `init_failures`) to see runtime state.
- Requires the pool enabled (do not set `MCP_NO_WORKER_POOL=1`); cl-mcp warns
  at startup if the init vars are set while the pool is disabled.
- The init form must be bind-robust and idempotent, and should pass
  `:address "127.0.0.1"` for a localhost-only dev server. Do not embed
  secrets in `MCP_WORKER_INIT_EVAL`.
- Reloading code with `load-system :force t` while the app is serving live
  requests can race in-flight request threads (class/method redefinition);
  reload between requests or quiesce the app's acceptor first.

Example (recurya): add a nullary `recurya/dev:start-dev-runtime!` thunk that
starts the DB and web server, then set `MCP_WORKER_INIT_SYSTEM=recurya/dev`
and `MCP_WORKER_INIT_ENTRY=recurya/dev:start-dev-runtime!`.

For projects that need a test runner or other setup in each worker, set
`MCP_WORKER_INIT_MODE=per-worker`. The pool initializes each newly assigned
worker under its session's project root, including dedicated REPLs and
replacements. Standbys wait for assignment. An application call waits up to
45 seconds for setup and runs as soon as the worker is ready. Use
`MCP_WORKER_INIT_WAIT_SECONDS` to change the limit. Set it to `0` to skip the wait.
The result reports time spent waiting as `init_wait_ms`. The queue and
execution timeouts start separately. Allow for worker startup, setup, queue
time and execution in the client's timeout.

If the limit expires, setup continues and the call returns the worker ID and
`execution_status="not-executed"`. Retry when `pool-status` shows `init=ready`
for that worker. In JSON, check for `state="bound"` and `init_state="running"`.
If setup fails, waiting calls return the failure immediately. Other sessions
remain available. Check `last_init_error` in `pool-status`, correct the setup
and use `pool-kill-worker` to replace the worker.

Concurrent calls can start in either order once setup finishes. If one call
depends on another, wait for the first reply before sending the second.
See [waiting for a busy REPL](docs/tools.md#limiting-the-wait-for-a-busy-repl)
for cancellation and session reset behavior.

Singleton limitations:

- **Single dev runtime / single session.** `singleton` mode is designed for one
  developer session driving one fixed-port app. Ownership is bound to the owner
  session and never migrates to a different *live* session, so hot-reload stays
  in the app's process. A narrow multi-session race remains (if the owner's
  worker crashes during the same window that a second session binds), so two
  concurrent sessions against one init runtime is not supported in v1; a future
  per-worker/ephemeral-port mode is planned for that.
- **Reset is not instantaneous.** `pool-kill-worker` re-arms the runtime, but the
  app is re-initialized lazily on the session's next tool call (not eagerly), so
  the app is briefly down after a reset until the next MCP request. The parent
  `/mcp` endpoint stays up throughout.
- **Soft-failure retry is worker-scoped.** `MCP_WORKER_INIT_MAX_FAILURES` counts
  init failures across a session's worker (re)binds (e.g. successive hard-crash
  recoveries). A *soft* init failure (the app reports an error but the worker
  stays alive) keeps the runtime owned by that session (no migration) but is not
  auto-retried on the same worker — recover it with `pool-kill-worker`.

## Running in a Container

When cl-mcp runs in a container and the project is bind-mounted into it, the
files it writes belong to the user the server runs as. Editing an existing file
keeps that file's read, write and execute bits and, when the server runs as
root, its owner and group too. Run as another user, the server keeps the group
when that user is in it, and the owner becomes the server's user either way. A
**new** file or directory always
belongs to the server's user, so a server running as root leaves root-owned
files in your working tree that you cannot edit in place.

Run the container as your own user, so that every file the server writes is
yours:

```bash
docker run --rm -it \
  --user "$(id -u):$(id -g)" \
  -e HOME=/tmp/cl-mcp-home \
  -v "$PWD":"$PWD" -w "$PWD" \
  your-cl-mcp-image
```

With Docker Compose, set `user: "1000:1000"` (your `id -u` and `id -g`) on the
service.

- Your user has to be able to read the image's Lisp installation (Roswell,
  Quicklisp), and to write a home directory and the FASL caches
  (`~/.cache/common-lisp`, ASDF's, and `~/.cache/cl-mcp/worker-fasls`, where
  each worker compiles its project's files, under `$XDG_CACHE_HOME` when set).
  Point `HOME` at a writable directory as above, or mount a volume there, so
  the cache survives restarts. Roswell looks for its
  installation in `$ROSWELL_HOME`, or else `$HOME/.roswell`: when the image
  installed it under its own user's home, set `ROSWELL_HOME` to that directory
  as well, or the moved `HOME` hides it.
- Mount the project directory, not single files. Every write replaces the file
  with `rename`, and the kernel refuses to rename onto a file that is itself a
  bind mount (`EBUSY`).
- Mounting the project at the same path as on the host, as above, keeps the
  paths the server reports valid on the host.

## Security Model

**cl-mcp is a trusted, localhost-only development tool.** `repl-eval` executes
arbitrary Common Lisp code under the server's operating-system account, giving MCP
clients that account's privileges. Do not expose the endpoint beyond localhost. File
operation restrictions (project root enforcement) are convenience guardrails
to prevent accidental mistakes, not security boundaries.

Because a request that reaches it is code execution, the HTTP transport refuses
what a web page could send it, as the MCP Streamable HTTP transport requires:
a request whose `Origin` is not a loopback origin (403), a request whose `Host`
does not name the loopback interface while the server listens only on it
(403; this is what stops DNS rebinding), and a `POST` that is not
`Content-Type: application/json` (415). Clients that are not browsers send no
`Origin` and are unaffected. A server started on a non-loopback address was
exposed on purpose, and its `Host` is not checked; its `Origin` still is, since
a page rebound to its LAN address sends an `Origin` matching that `Host`.

Input that would drive a recursive parser off the end of a thread's stack is
refused before any parser sees it. SBCL cannot always recover from an exhausted
stack, and when it cannot, the whole server stops. A JSON message nested more
than 1000 levels deep is a parse error (-32700). A worker's answer that deep
comes back as an error instead of being read: ask for a shallower `preview_max_depth` or `max_depth`. Lisp source
that would make the reader recurse more than 500 levels is refused by the tools
that read it, whether it is a file, tool content or `repl-eval` code. That
covers nested lists and also chains of prefixes such as `'`, `#'` and `#+`.

The HTTP transport has no authentication by default. `start-http-server`'s
`:token` argument (`:generate` or a string) makes every request other than
`OPTIONS` carry `Authorization: Bearer <token>`.

Workers are child processes of the server and inherit its whole environment,
API keys and other secrets included: code run through `repl-eval` can read them.
Only the `MCP_WORKER_INIT_*` variables and `MCP_LOG_FILE` are withheld (the worker's own
`MCP_*` control variables are set fresh). A worker
listens on `127.0.0.1` and answers only the parent, which proves itself with a
per-worker shared secret.

## License
MIT
