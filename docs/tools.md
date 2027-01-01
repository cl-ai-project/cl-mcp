# Tools Reference

Detailed input/output schemas and examples for all cl-mcp tools.

## Input errors

The `fs-*` tools, `clgrep-search` and `clhs-lookup` report input errors with
`isError: true` on MCP 2025-11-25 and later. These include a missing file, a
directory passed to `fs-read-file`, insufficient permissions, an invalid search pattern
and an unknown HyperSpec symbol. Read the explanation in `content` before retrying.
Earlier protocol versions can return JSON-RPC `-32602` for these calls. Unexpected
failures in a tool handler still use `-32603`.

## Paths cl-mcp prints

Every path a tool reports can be passed straight back to another tool. A path under the project
root is printed relative to it, and any other path absolute: the tools resolve a relative path
against the project root only, so a path made relative to anything else (the server's working
directory, cl-mcp's own source directory) would name a file that does not exist. Paths are POSIX-style,
and they are **not** escaped for the Common Lisp pathname reader — which is what `namestring`
produces, escaping the characters that reader treats as wild (on SBCL `[` and `]` among them),
so that a file under `demo[old]/` is described as `demo\[old]/`, a name nothing on disk answers
to. Source locations from the running image are converted before they are reported, compared, or
opened, so `clos-describe`, `code-find`, `code-find-references` and `clgrep-search` all name such
a file the way `lisp-read-file` and `lisp-edit-form` expect to receive it, an `edit_guard`'s
`abs_path` matches the file the edit resolves, and the recovery steps `lisp-check-parens` prints
name a path `fs-write-file` accepts. The same holds for the paths a tool echoes back rather than
discovers: `fs-get-project-info`'s `project_root` and `cwd`, `fs-set-project-root`'s
`project_root` and `previous_root`, and `project-scaffold`'s `absolute_path` are all directly
re-usable as another call's argument. `clgrep-search`'s `file` is relative to the project root
rather than to the `path` the search was rooted at, for the same reason: a search under `src/`
that reported `http.lisp` named a file at the project root that does not exist.

The rule runs in both directions. A tool that takes a path parses it as a POSIX path, never with
the Common Lisp pathname reader, so `fs-set-project-root` accepts the `project_root` that
`fs-get-project-info` just printed even when it holds a `[`.

Internally a path stays a pathname; the conversion happens only where a string crosses to the
caller. Passing the string back into cl-mcp's own internals instead is the same mistake in
reverse — a path holding `[` re-read by the pathname reader becomes a wild pathname, which
`truename` refuses.

## Timeouts

Every tool that accepts `timeout_seconds` requires a positive value. Omit the
argument for the tool's default. The parent rejects zero and negative values
before starting the operation or sending it to a worker. As with other argument
errors, clients on protocol 2025-11-25 or later receive a tool result with
`isError: true`. Older clients receive JSON-RPC error `-32602`.

## Cancellation and `execution_status`

With the worker pool, a tool call that runs in a worker is registered under
its session and its JSON-RPC id from the moment it arrives. A
`notifications/cancelled` for that id acts on that request only. The session
is part of the identity, so another session's request with the same id is
untouched.
- **Before the request reaches its worker**, while a worker is found or
  started, or while the request waits behind another on the same worker, it
  is withdrawn and never sent. Its worker is kept.
- **While its worker runs it**, that worker is stopped. A request waiting
  behind it is not sent to the dying worker.
- **After it was answered**, nothing happens.

A cancelled request still gets a response, marked as below. Over stdio and
TCP the server reads one message at a time, so a cancellation is read only
after the request it names has been answered. Only HTTP can cancel a request
in flight.

A tool that runs in the parent has no worker to stop. Only `clgrep-search`
can be cancelled while it runs: its scan is interrupted, and it answers
`clgrep-search was cancelled before it finished.` as an error. Other parent
tools run to the end.

An error result the proxy builds, rather than one a tool returned, carries
`execution_status`. It says whether sending the request again could run it
twice:
- `"not-executed"`: the request never reached a worker. It was cancelled
  first, no worker could be found or started, or the worker had stopped (for
  example after a request ahead of it timed out) before this one was sent. It
  did not run, and sending it again is safe. The server also returns this
  status if the encoded worker request exceeds 16,777,216 characters,
  including the JSON-RPC envelope and escapes, excluding the newline.
  It writes nothing to the worker and keeps the session's state. Send a
  smaller request in this case.
- `"execution-unknown"`: the request reached the worker and no answer came.
  It timed out, the worker died, or the request was cancelled while it ran.
  It may have run, partly or wholly. Nothing it changed was undone.
- `"completed"`: the worker ran the request and answered with an error.

No request is ever sent again automatically. The text of these results says
the same as the field, since a client need show only the text.

Each worker serves requests one at a time in the order they join its queue.
The default REPL and each dedicated REPL have separate queues. By default
each request can wait up to its own RPC budget (its `timeout_seconds` or
the default, plus the proxy's margin). For `repl-eval` you can
[set a separate queue limit](#limiting-the-wait-for-a-busy-repl). Expiry
and cancellation while waiting both return `not-executed` and leave the
running request alone. A pool with no room for a new session's worker
refuses at once (`Pool size limit reached`, `not-executed`).

The health monitor releases an HTTP session's default worker after 15 minutes
without requests (`CL_MCP_HTTP_WORKER_IDLE_SECONDS`, set to `0` to disable).
The timer starts when the last HTTP request finishes. The worker that owns
the singleton init hook's application is exempt so the application can keep
serving its own clients. Other workers still expire. The session and its
project root survive until session expiry. The next worker call reports the
loss once with `not-executed`. Dedicated REPLs have their own idle timeout.
If the pool is full, end unused sessions or raise `CL_MCP_MAX_POOL_SIZE`
and restart the server.

A request whose worker was retired -- it exits on receiving a request while
it still carries a thread an earlier deadline could not stop -- is
`not-executed`: it retires before running it.

### When a session loses its worker

Each worker a session loses -- it crashed, timed out, retired, was stopped
to cancel a request, or was killed with `pool-kill-worker` -- is told to that
session exactly once, naming the worker and why it ended:

```
Worker 12 stopped unexpectedly (eof, exit code 1). This session's Lisp state
(loaded systems, defined functions, package state) was lost with it. The
session is now using another worker. Run load-system again to restore your
environment. This request was not run; send it again if you still need it.
```

After three crashes in five minutes, the circuit breaker refuses one worker
request with `not-executed` and clears the crash history. This applies whether
a request or the health monitor detected the crash. The next request can
acquire a fresh worker. `pool-kill-worker` clears the history and any pending
refusal even if the monitor has already removed the worker. The server never
replays a request.

If the worker reports an SBCL runtime failure just before it crashes, the
notice may also say `SBCL reported heap exhaustion` or
`SBCL reported control stack exhaustion`. The second covers each fatal
message SBCL prints on a control stack guard page fault, among them
`control_stack_guard_page_protected not NIL`. The server uses fixed
descriptions and never copies the worker's stderr into the reset notice.

After a crash, the owning session's error response can include a second text
item in `content`, headed `Recent worker stderr (may include delayed output):`.
It contains up to 20 recent diagnostic lines (4096 characters total) from the
worker's process stderr. Treat it as output from the evaluated program.
The first text item retains the state-loss and retry guidance. The excerpt
stays separate from the reset notice and never appears in `pool-status`.

Each reply from the worker clears the lines collected so far. This leaves
diagnostics from a crash between calls available when the next call discovers
the loss. If the pool detects the crash first, including during an init hook
or project root synchronization, the next proxy response reporting that
pending reset can include the latest available excerpt. Only the response
that reports the reset can include its excerpt. The RPC socket
and stderr pipe are independent, so a line can arrive after its request has
finished. The excerpt describes the worker and may span more than one request.

A single reader drains stderr from launch, including while the server waits
for the startup handshake. Startup errors can include up to 4096 characters
from the start of the failure, including quoted component names. An SBCL
`Unhandled` header or a `worker.fatal` log entry takes precedence over earlier
build output. Successful authentication discards the startup excerpt.

The reader masks the worker's authentication secret and recognizable
credential values, including compound names such as `SECRET_KEY`, before
logging or saving output. A recognized credential field hides the rest of
the line because its value may contain spaces, commas or semicolons. This
can hide diagnostics on the same line. The reader also masks credentials
inside JSON-escaped `worker.fatal` errors. Startup excerpts omit shell assignments,
including those prefixed with `export` or shell tracing marks. The reader
keeps ordinary text such as `cl-tokenizer` and paths containing commit hashes.
Lines longer than 4096 characters retain a bounded prefix with a `[truncated]` marker.
The runtime crash excerpt also omits structured logs, assignments, runtime
frames and hexadecimal addresses.
These filters cannot recognize every possible secret. Avoid printing sensitive
values to process stderr.

On unexpected EOF, a stream error, or detection of process exit, the server
allows up to one second for exit and the last stderr lines to arrive. This
includes a final line without a newline if the pipe closes in time. A
planned stop or request timeout skips this wait. Late output can be lost.

When the monitor detects a death, the pool records the loss before waiting
for stderr. Late diagnostics can supplement a pending notice until the
session claims it. A request that
finds recovery queued or in progress does not send anything to the dead
worker. It reports `not-executed`. If the replacement fails to start, the
request reports the failure without starting a second replacement. A
later request can try again.

The first available response reports the reset. This can be the request that met the loss,
or else the session's next request, which is then not run
(`not-executed`) because it was written against state that no longer
exists. Several losses not yet told are told together. A `pool-kill-worker`
response tells the kill itself (`Worker 12 was stopped by pool-kill-worker.`)
and any earlier loss not yet told. This administrative response does not
include stderr excerpts. A loss reported here is not repeated on the next call.

The notice says only what is known. `The session is now using another worker.`
is added only when this response acquired one; otherwise it says nothing
about a worker to come, since whether the next call gets one depends on the
pool's capacity and on a spawn that has not happened. Nothing is
told after the session is released, or after the server's pool shuts down.

Object ids (`result_object_id`, `[object-id: ...]`) belong to the worker that
issued them; see `inspect-object`.

### Checking the worker after HTTP cancellation

An HTTP client may discard a cancelled response that contained the only
reset notice. To protect a later call that depends on existing Lisp state,
save the `Mcp-Worker-Generation` response header from a successful proxied
call. Keep it separately for each session and each `agent_id`. Treat the
value as opaque. It identifies the first worker selected for the HTTP request.
If a tool makes several worker calls, later calls cannot switch to a different
image. For example, `clos-describe` can return the original report with
verification unavailable, and the header still identifies the report's source.

Send the saved value on the next state-dependent HTTP tool call, for example
`Mcp-Expected-Worker-Generation: 12`. If the selected worker has changed,
the proxy returns a tool error with `execution_status` set to `not-executed`
and the new generation in the response header. Restore the state you need
before using that generation. The server never retries the original request.
Omitting the header retains the usual one-time reset behavior. This check
applies only to calls routed through the worker pool.

Cancelling a queued call leaves the worker intact and the call reports
`not-executed`. Cancelling a running call stops its worker. Its reply reports
`execution-unknown` because effects may already have occurred.

## Dedicated REPLs for subagents

With the worker pool enabled, the harness can pass its own stable `agent_id`
in tool `arguments` for a subagent sharing an MCP session. Use a non-empty
string that identifies one subagent instance within the session. cl-mcp creates
the REPL on first use and starts a dedicated SBCL process when a call needs one.
For example:

```json
{"name":"repl-eval","arguments":{"agent_id":"review-2","code":"(+ 1 2)"}}
```

Use the same `agent_id` for calls that share Lisp state, including `load-system`,
`run-tests`, and `inspect-object`. Each MCP session has its own agent IDs.
The REPL inherits the session's project root at first use. `fs-set-project-root`
with `agent_id` changes that REPL's root. Omit `agent_id` to use the default REPL.

With the worker pool disabled (`MCP_NO_WORKER_POOL=1` or `:worker-pool nil`),
cl-mcp ignores `agent_id` and logs a warning once per server process. Calls
run in the shared Lisp image. The parent and subagents on one MCP session
share its project root, so `fs-set-project-root` changes that session's root.
In this mode, `tools/list` omits `repl-close`, `pool-kill-worker`, and
`pool-status`. Direct calls with those names still receive the inline-mode
responses. A direct `repl-close` call succeeds as a no-op.

Dedicated REPLs close automatically when their MCP session ends. The pool
monitor reclaims a dedicated worker after `CL_MCP_DEDICATED_REPL_IDLE_SECONDS`
of inactivity (default 900 seconds, or 0 to disable). The timer starts when the
last admitted call finishes. The agent ID and project root are retained.
The next call that needs a worker reports the state loss once with
`execution_status: "not-executed"`. Reload any needed systems and definitions
before continuing.

Call `repl-close` with `{"agent_id":"review-2"}` when the harness permanently
retires the agent. That call can be repeated. Further calls with that ID,
including file tools, are refused in the same MCP session. Previously admitted
calls can finish before the worker is released. Dedicated workers count against
`CL_MCP_MAX_POOL_SIZE`.
Dedicated workers can use at most 15 slots in the default 16-slot pool, leaving
one slot for a default REPL across the whole server. TCP and HTTP connections
share that pool. After one default REPL uses the remaining slot, another
connection may hit the capacity limit. A dedicated assignment can retire a
standby to make room for a worker that starts with its own project root.
In-flight spawns hold capacity until they finish, including cancelled spawns.
A one-slot pool is for default REPLs only.
If the limit is reached, call `repl-close` for permanently retired agents or
end unused MCP sessions.
The processes can still access the same project files.
If a worker init hook is configured, its singleton runtime starts in a default
REPL. Open and close dedicated REPLs independently of that app worker.

### Claude Code hooks

For a shared MCP connection named `cl-mcp`, use a `PreToolUse` hook to copy
Claude Code's `agent_id` into the MCP tool input. Save this script as
`.claude/hooks/cl-mcp-agent-id.py` in your project.

```python
import json
import sys

event = json.load(sys.stdin)
agent_id = event.get("agent_id")
if agent_id is None or event["tool_name"].endswith("__repl-close"):
    sys.exit(0)
if not isinstance(agent_id, str) or not agent_id:
    sys.exit("Claude Code supplied an invalid agent_id")

arguments = dict(event["tool_input"])
arguments["agent_id"] = agent_id
json.dump({"hookSpecificOutput": {
    "hookEventName": "PreToolUse",
    "updatedInput": arguments,
}}, sys.stdout)
```

Add this hook to `.claude/settings.json`. Replace `cl-mcp` if your MCP server
has a different name. The `onFailure: "block"` setting requires Claude Code
v2.1.295 or later. [Claude Code hook failure handling](https://code.claude.com/docs/en/hooks#block-the-action-when-a-hook-fails)

```json
{
  "hooks": {
    "PreToolUse": [{
      "matcher": "mcp__cl-mcp__.*",
      "hooks": [{
        "type": "command",
        "command": "python3 \"${CLAUDE_PROJECT_DIR}/.claude/hooks/cl-mcp-agent-id.py\"",
        "onFailure": "block"
      }]
    }]
  }
}
```

The injection hook uses Claude Code's actual subagent ID, including when the
model supplied a different value. Main-conversation calls and explicit
`repl-close` targets keep their original arguments.

Claude Code can resume a completed subagent under the same ID with
`SendMessage`. Let the pool's idle timeout reclaim its worker between runs.
Remove any `SubagentStop` hook that calls `repl-close` for these agents.
If a hook already closed the ID, start a new subagent. A new MCP session can
also accept the original ID. [Claude Code subagent resumption](https://code.claude.com/docs/en/sub-agents#resume-subagents)

Set an absolute project root before starting the subagents. A dedicated REPL that
already exists keeps its own root when you change the parent's root. To set
it, call `fs-set-project-root` from that agent or pass its `agent_id`
explicitly. A new MCP session starts with the server's configured default
root, if any.

cl-mcp versions that predate dedicated REPLs ignore the extra argument on
ordinary tools.

Claude Code still evaluates permissions for the rewritten input. Auto mode
can reject rewritten MCP arguments and ask for a new call. [Claude Code hook permissions](https://code.claude.com/docs/en/hooks#pretooluse-decision-control)

## `repl-eval`
Evaluate one or more forms and return the last value as a text item.

Supply non-negative integers for print, output and preview limits. Both
`timeout_seconds` and `queue_timeout_seconds` require positive numbers when
supplied. The server checks these ranges before dispatching to a worker or
evaluating any code. Rejected arguments have no evaluation outcome.

Input schema (JSON):
- `code` (string, required): one or more s‑expressions
- `package` (string, optional): package to evaluate in (default `CL-USER`)
- `print_level` (integer|null) limits result nesting to 64 levels by default.
  Larger values are capped at 64. Deeper values print as `#`. You can inspect
  the underlying object if you retained the result.
- `print_length` (integer|null): binds `*print-length*`
- `timeout_seconds` (number, default `300`) limits evaluation in seconds.
- `queue_timeout_seconds` (optional number) limits the wait for the assigned
  worker in seconds. Fractional seconds are allowed. The maximum is 86,400.
- `max_output_length` (optional integer, non-negative, default `50000`): keep at most this many characters of
  `content`/`stdout`/`stderr`. `stdout` and `stderr` are bounded as the form
  writes them, so output past the limit is never held in memory, and a short
  note saying how many characters there were in total is appended past that
  limit. `0` suppresses the output. `content` is truncated after the fact and
  marked `...(truncated)`.
- `safe_read` (boolean|null): when `true`, disables `*read-eval*` while reading forms
- `retain_result` (boolean, default `true`) keeps a non-primitive return value in
  the object registry for `inspect-object`. Set it to `false` to get the printed
  value without a result ID or preview. This takes precedence over
  `include_result_preview` and allocates no handles for the result or its children.
- `include_result_preview` (boolean, default `true`) attaches `result_preview` to a
  retained non-primitive result. Turning off only the preview still registers the result.
- `preview_max_depth` (integer, default `1`) / `preview_max_elements` (integer, default `8`):
  bound that preview
- `locals_preview_frames` (integer, default `0`): on an error, expand the non-primitive locals
  of the top N frames (see `error_context` below)
- `locals_preview_max_depth` (integer, default `1`) / `locals_preview_max_elements` (integer,
  default `5`): bound those expansions
- `locals_preview_skip_internal` (boolean, default `true`): skip SBCL's own frames (those
  `error_context` marks `implementation`) when counting the N frames

The printed value and captured output preserve Unicode text, including characters such as 😀.
The display filter strips ANSI escape sequences, DEL and C0 controls other than tab, newline
and carriage return.

Output fields:
- `content`: last value as text
- `structuredContent` on [MCP 2025-06-18](https://modelcontextprotocol.io/specification/2025-06-18/server/tools#structured-content)
  and later. Read `outcome` to tell how the evaluation ended, even with
  `max_output_length=0`. For example, both `(+ 20 22)` and `(error "x")` then
  display `...(truncated)`. Their outcomes are `returned` and `condition`.
  The tool can deliver a Lisp diagnostic successfully, so checking `isError` alone
  does not tell you whether the form returned.
  - `returned` includes ordinary values such as `nil` and `:timeout`.
  - `condition` means a Lisp condition was captured, including a reader or package
    error. See `error_context` for the details.
  - `diagnostics-unavailable` means the debugger could keep only a fallback
    record. The absence of a source line or frames alone does not imply this.
  - `timeout` means the evaluator reached its deadline.
  - `worker-error` means the proxy could not deliver an evaluation result, for
    example because the worker exited. For this and `timeout`, check
    [`execution_status`](#cancellation-and-execution_status) before considering
    another call. A form may already have changed state.

  For clients that show only structured results, `summary` carries the same
  display text and `execution_status` and `result_object_id` are included when
  present. The full diagnostic and object preview stay in their original fields.
  Earlier protocol versions keep the original response without `structuredContent`.
- `stdout`: concatenated standard output from evaluation
- `stderr`: concatenated standard error from evaluation. Warnings are reported here as they are
  outside `repl-eval`. One signalled while the compiler runs (`compile-file`, `compile`, or the
  compile behind an evaluated `defun`) is the compiler's: it is written with its place and
  counted, so `(asdf:load-system ...)` fails with `COMPILE-FILE-ERROR` on a full `WARNING`, and
  `compile` returns its warnings-p and failure-p. An error that unwinds through nested
  compilation units (a refused compile, say) is counted once for each here (`caught 1 fatal
  ERROR condition` for one), even when the code handled the error itself. Any other warning is
  written by `warn` to `*error-output*` (`WARNING: ...`, a style warning too), which is this
  stream unless the evaluated code rebinds it, and evaluation goes on. A `WARNING: redefining
  ...` notice is shown when the earlier definition came from a file, as `load-system` loads it;
  everything `repl-eval` compiles, or loads from source, is recorded as coming from the source
  `repl-eval` (#249), and SBCL keeps quiet about a redefinition from the same source, so
  redefining it there again is quiet. A FASL compiled elsewhere keeps the file it was compiled
  from, so loading it through `repl-eval` shows the notice again. An undefined variable is
  reported at the end of `repl-eval`'s compilation unit, after a `compile-file` it called has
  returned, so that `compile-file`'s failure-p does not count it (`asdf:load-system` loads such
  a file everywhere)
- `result_object_id` (string, when present) identifies a retained non-primitive
  result, such as a list, hash table or CLOS instance. Pass it to `inspect-object`
  to explore the value in the same REPL.
- `result_preview` (object, with `result_object_id`): a lightweight structural preview of the
  result — its kind, type and first elements or slots — shaped like `inspect-object`'s output
  and subject to the same 1000-id limit. Pass `result_preview.meta.continuation`, when
  present, to `inspect-object` to continue without evaluating the expression again.
- `isError` and `execution_status`: when the evaluation timed out, the result is an
  error (`isError: true`) with `execution_status: "execution-unknown"`. It was stopped
  partway, or could not be stopped at all, so whether it did what it was asked, and what it
  changed, is unknown. An expression that merely returns `:timeout` is not an error.

- `error_context` (object|null): when `repl-eval` returns a structured in-process error result,
  contains `condition_type`, `message`, `restarts`, and `frames` with local variable inspection.
  When the printed result repeats the condition message, the text shows one
  `[CONDITION-TYPE] message` headline. Simple reader errors, including missing
  packages, keep their diagnostic and omit the temporary input stream.
  `frames` holds the frames of the code you evaluated: from the one that signalled down to the
  form itself. Which frames those are is decided by where they stand, not by whose code they
  look like: above them, the frames of the handler that captured the error and of the
  signalling machinery (`error`, `SB-KERNEL::%SIGNAL`); below them, the evaluator `repl-eval`
  called and everything under it. Neither is listed, and every frame between is -- a standard
  function such as `mapcar`, a library's, cl-mcp's own when you call it. A frame of SBCL's own
  code carries `implementation: true`. When the form itself signalled, as `(error "x")` typed
  at the top level does, there is no frame between, and the text says `Backtrace: none -- the
  form evaluated signalled it itself`. At most 20 frames are recorded: when there were more,
  the first 19 and the outermost -- the call you made -- are, `frames_truncated` is true and
  `frames_total` says how many there were. Each frame's `index` is its place among them, 0
  the innermost. The content text lists the same frames grouped: a run of three or more calls
  of one function as its first and last calls with a line counting those between, consecutive
  SBCL frames as one line of their names without their locals, and frames not recorded as a
  line counting them. Up to five such entries are shown, the first four and the outermost,
  with a line counting the frames of those left out between them. The text is cut at
  `max_output_length` from its end, so with a small budget that line and the outermost frame
  go first. Each displayed frame (not SBCL's) is followed by its locals as `NAME = VALUE`,
  with `[object-id: ID]` on an inspectable one, capped at 10 per frame. Two variables of one
  name in a frame -- an inner binding shadowing an argument, or a `labels` helper's variables
  merged into its caller -- are named as SBCL's debugger names them, `PATTERN` and `PATTERN#1`, here and in the JSON `name`; a variable the
  compiler introduced or renamed, such as the key `case` binds, is written with its package,
  `SB-C::X`, and a macro's gensym (`dolist`'s list) as `#:LIST0`. `locals_preview_frames`
  expands the entries, elements or slots of a non-primitive local in the top N frames underneath
  it, nested as deep as `locals_preview_max_depth` reached. A value over 200 characters is cut
  with its full length noted, and a preview over 20 lines likewise: `print_level`/`print_length`
  bound a structure's depth and width but not a string, so one large local would otherwise spend
  the whole `max_output_length` budget and drop the frames below it.

A stack-allocated local is valid only while its frame is live. The same risk
applies to a heap container holding a stack temporary. Before assigning an ID,
the diagnostic checks the object, conses, boxed array elements, displaced array
storage and hash keys and values. The check has a budget of 131,072 per
candidate. Each value visited costs one, including repeated references.
Each distinct hash table also costs its capacity, since a sparse table can
take time to traverse. The check stops at opaque objects such as instances
and closures, so an ID cannot guarantee that their contents will still be
valid after unwind.

When the check finds stack storage or runs out of budget, the diagnostic
keeps the printed value, sets `object_id_omitted: true` and gives the reason
in the text. With previews enabled, a heap container in either case still
shows its immediate rows up to `locals_preview_max_elements`. These snapshots
contain no IDs or continuation links. A local itself on the stack gets no
preview.

All frames in one error response share the 1000-id limit. The worker reserves
ids for the non-primitive locals first, then expands previews from the
innermost frame outwards. If a preview would run out of ids, use the local's
`object_id` or its preview's `meta.continuation` with `inspect-object`. When
the locals alone exceed 1000 distinct objects, later locals without an id
keep their printed value and carry `object_id_omitted: true`. The worker
publishes these ids after error reporting and unwind cleanups finish.
If a cleanup clears the registry, the same omission flag marks invalidated
locals. The original diagnostic and the printed values remain available.

With the worker pool enabled, if the worker process itself exits, the in-flight
call instead reports a worker crash and no `error_context` is available. If
the pool supplies a replacement worker, it starts with fresh Lisp state; the
circuit breaker refuses one request after repeated crashes.

Example JSON‑RPC request:

```json
{"jsonrpc":"2.0","id":2,"method":"tools/call",
 "params":{"name":"repl-eval","arguments":{"code":"(+ 1 2)"}}}
```

Response (excerpt):

```json
{"result":{"content":[{"type":"text","text":"3"}]}}
```

### Limiting the wait for a busy REPL

These arguments allow a quarter of a second to get a turn on the REPL and
five seconds for the evaluation once it starts.

```json
{"code":"(incf *counter*)","queue_timeout_seconds":0.25,"timeout_seconds":5}
```

The queue timer starts once the assigned worker has finished setup. It stops
when the request gets the worker's stream. It excludes worker startup, sending
the request and returning the answer. The proxy adds no margin to an explicit queue
limit and caps it at one day. Waiting consumes none of `timeout_seconds`.
If you omit the queue limit, the default wait in this example is 35 seconds.

With `MCP_WORKER_INIT_MODE=per-worker`, a call can also wait for its assigned
worker's setup hook. The default limit is 45 seconds per call. Set
`MCP_WORKER_INIT_WAIT_SECONDS` to a non-negative integer to change it, or to
`0` to return immediately while setup is pending. When a call waits, the result
reports `init_wait_ms` in addition to a text note. The field also appears in
`structuredContent` when the tool supplies it. Neither `queue_timeout_seconds`
nor `timeout_seconds` includes this wait. A client-side deadline still covers
worker startup, setup, queue time, execution and delivery of the reply.

Calls that wait for the same hook can start in any order. For example, wait
for `load-system` to succeed before sending a `repl-eval` that uses the new
package. If the session lost state, one call skips the setup wait and returns
the reset notice without running. Other calls can still run. Restore the state
before retrying the refused call.

Over HTTP, you can check `pool-status`, cancel a request or close the session
while a call waits. Cancelling a waiting call leaves the hook and other calls
alone. The server processes stdio and each TCP connection one message at a
time. Each call gets its own wait limit, so time spent on earlier calls adds
to the delay. A cancellation sent on the same stream is read only after the
current call returns. A client timeout alone does not prevent execution.

When you supply `queue_timeout_seconds`, the result reports `queue_wait_ms`
for a call that joined the queue (zero for inline evaluation). An evaluator
reply also reports `evaluation_ms`, including reading the forms, printing
and any timeout cleanup. Both are elapsed times rounded to milliseconds.
The same fields appear in `structuredContent` on MCP 2025-06-18 and later.

- If the queue limit expires, the result has `isError: true`,
  `queue_timed_out: true` and `execution_status: "not-executed"`. The
  worker never receives this increment. There is no `evaluation_ms`.
  The structured outcome is `worker-error`.
  Cancelling while queued also prevents execution and omits `queue_timed_out`.
- If the evaluator times out, the structured outcome is `timeout` and
  `execution_status` is `"execution-unknown"`. The increment might already
  have happened. Check the state before retrying.

### Returning a large value once

If you only need a sample of a large result, send these `repl-eval` arguments.

```json
{"code":"(make-array 1048576 :element-type '(unsigned-byte 8) :initial-element 7)","print_length":4,"retain_result":false}
```

The call prints the first few elements. It leaves earlier handles, application
definitions and debugger locals alone. A later call uses the default again.
The registry holds strong references to up to 1,000 objects, so the number of
handles alone gives no bound on the memory they keep live. A variable in your
application or an existing handle can still refer to the value.

When you only need a count, return a number such as `(length (collect-results))`.
This also works with older servers and avoids printing the collection.

### Debugging and recovery

Use the default worker pool for unattended evaluations. A pooled SBCL worker
captures an unhandled error or an explicit `invoke-debugger` entry and ends
the request. Inline execution (`:worker-pool nil`) leaves the host debugger
in control. An ordinary `error` can still give you an `error_context` inline,
but an explicit debugger entry may wait for an attached user, time out or
exit the host without a reply.

When reading a diagnostic, distinguish three things.

- A local's printed `value` and optional `preview` describe what the worker
  saw before unwinding. For example, a packet's state might be `:INVALID`.
- Its `object_id`, when available, refers to the live object. Pass it as
  `id` to `inspect-object` in the same REPL. An `unwind-protect` cleanup may
  already have set that same packet's state to `:CLOSED`.
- The entries in `error_context.restarts` describe choices available during
  capture. The evaluation has unwound by the time you get the reply. A later
  call cannot invoke that occurrence of a restart, even in the same worker.

If you know the recovery policy, install a handler in the **same evaluation**.
This example accepts a missing reading only at the end of this input stream.
It returns `42` by invoking the restart while it is still active.

```lisp
(let ((input (make-string-input-stream "")))
  (handler-bind
      ((end-of-file
         (lambda (condition)
           (when (eq input (stream-error-stream condition))
             (let ((restart (find-restart :use-default condition)))
               (when restart (invoke-restart restart 42)))))))
    (restart-case (read input)
      (:use-default (value)
        :report "Use a backup reading."
        value))))
```

`handler-bind` responds to a signalled condition. Calling `invoke-debugger`
directly bypasses that signalling step. Before retrying a failed or timed-out
call, check what it already changed. Replaying a request can consume another
record or repeat a write. A surviving worker does not roll back those effects.

## `inspect-object`
Drill down into non-primitive objects by ID. Objects are registered when `repl-eval`
returns non-primitive results (the `result_object_id` field), and by `run-tests` for its
failures (`failures_index` and the `[object-id: …]` markers in its text).

Input:
- `id` (string, required): Object ID from `repl-eval`'s `result_object_id`, an `[object-id: ...]` marker, or a previous `inspect-object` call

Use the id in the session and REPL that issued it. Replacing a worker after a
crash, timeout, cancellation or `pool-kill-worker` invalidates its ids.
Clearing the registry also starts a new generation.
The registry keeps 1000 ids. The worker registers the page together, placing
the root last so that inspecting a child leaves room to resume the page.
Subsequent requests can evict older ids.
A refused lookup returns `isError: true` and a machine-readable `code`.
The text in `content` starts with the same code, followed by an explanation.
Clients on MCP 2025-06-18 or later can also read
`structuredContent.code` and, when present, `structuredContent.reason`.

| Code | Meaning | Recovery |
|---|---|---|
| `OBJECT_STALE` | The generation differs. The id may still be live in another session or REPL. | Return to the issuing REPL or obtain a fresh id. |
| `OBJECT_NOT_FOUND` | The current generation has no such object. The `reason` is `unissued` for numbers beyond the allocation counter and `evicted` for older unavailable entries. | Check the exact id or obtain a fresh one. |
| `INVALID_OBJECT_ID` | The string has an invalid spelling. | Copy the opaque string unchanged, including the numeric suffix. |

A negative `offset` returns `INVALID_OFFSET`. If an error occurs while
inspecting an object after lookup, the code is `INSPECTION_FAILED`.
An integer ID from an older client fails the argument check before lookup
with `id must be a string`.

- `max_depth` (integer, optional, default 1): levels of nested objects to expand in place; at 1 the object's own elements, entries or slots are listed and nested objects appear as `object-ref`s. `0` behaves like `1`
- `max_elements` (integer, optional): Maximum elements for lists/arrays/hash-tables (default=50)
- `offset` (non-negative integer, default 0) skips that many elements, hash-table entries
  or slots at the root. Nested objects still start at their first row.

Output fields:
- `kind`: Object type (`list`, `hash-table`, `array`, `instance`, `structure`, `function`,
  `other` — which also carries `type`). Two more kinds appear only nested: a list's last
  element is `dotted-tail` when the list is improper, and a slot's value is `unbound` when the
  slot is unbound
- `summary`: String representation of the object
- `id`: The object's registry ID
- Type-specific fields:
  - Lists: `elements` array with nested value representations
  - Hash-tables: `entries` array with `key`/`value` pairs, `test` function name
  - Arrays: `elements` array, `dimensions`, `element_type`
  - CLOS instances: `class` name, `slots` array with `name`/`value` pairs
  - Structures: `class` name, `slots` array
  - Functions: `name`, `lambda_list` (SBCL only)
- `meta` includes `truncated` and `max_elements` for collections and the starting
  `offset` when positive. Sizes describe the whole object. Hash tables report
  `count`, and instances and structures report `slot_count`.
- `hint` (string, only when the object is the class its symbol names or a named generic function): points at `clos-describe`, which describes the class or generic function itself; `inspect-object` shows its internal representation. The text shows it as `Hint:`

The same collection fields appear in `repl-eval`'s `result_preview` and in
local variable previews captured through `error` or `invoke-debugger`. Empty
`elements` are `[]`. A complete page has `meta.truncated: false`.

**Lists.** `meta.length` counts conses in a proper or dotted list. The dotted
tail, when reached, has its own row. If the page stops at a new cons after
visiting N conses, `length` is `">N"` and `truncated` is true. Inspection
does not scan past the page to look for a cycle.

When the CDR reaches a cons already visited, `length` is `"circular"` and
`truncated` is false, even if the repeat falls exactly on the page boundary.
`meta.cycle_start` is the zero-based index from the head, including skipped
rows, and `meta.cycle_length` counts the conses in the loop. For example,
`(41 . #1=(42 43 . #1#))` has `cycle_start` 1 and `cycle_length` 2.

**Arrays.** `dimensions` and `meta.total_elements` describe the full storage.
For a vector with a fill pointer, `meta.active_length` gives the sequence
length. Paging and truncation use only those active elements. For example,
`(make-array 9 :initial-element 42 :fill-pointer 2)` has `dimensions` of
`[9]`, `total_elements` 9 and `active_length` 2. Only two rows can be read.

Nested objects are returned as `object-ref` with their own `id` for further inspection.
Shared children reuse an id. An element or slot that points to an ancestor
is marked as `circular-ref`.

Each inspection or result preview can use up to 1000 distinct ids across the
whole tree, including the root. Repeated and circular references reuse an id.
When a row would exceed the limit, the response stops before that row and sets
`meta.truncated` to true. Pass `meta.continuation` directly as the arguments
of the next `inspect-object` call. For example, take a vector of 50 rows,
each a vector of 50 distinct lists. At depth 2 the first page fits 19 complete rows.

```json
{"id":"o-4f1c9a0e7b2d58c3a91e06f2d7b48c5e-42","offset":19,"max_depth":1,"max_elements":31}
```

The next page starts at index 19 and returns child ids at depth 1. Inspect
those ids to expand individual rows. This also works when the first row alone
exceeds the limit. Offsets refer to the current contents and iteration order
of the object. Keep it unchanged between pages.

Primitive elements, hash keys and values, and slot values carry both `value` and
`printed`. The text rows use `printed` so a string `"A"`, symbol `A`, keyword
`:A` and character `#\A` are distinguishable. Symbols also carry `package` when
interned. A number JSON cannot carry -- a complex, an infinity, a NaN, or a ratio
past double range -- has its printed text as `value`, its `type` still naming the
number type (#417). The expanded locals in a `repl-eval` backtrace use the same notation.
A dotted list's final row starts with `.` and shows its tail using the same
value, handle and depth rules as other elements. A slot holding the keyword
`:UNBOUND` displays that keyword. A slot without a value displays `#<unbound-slot>`.

Example workflow:
```json
// 1. Evaluate code that returns a complex object
{"method":"tools/call","params":{"name":"repl-eval","arguments":{"code":"(make-hash-table)"}}}
// Response includes: "result_object_id": "o-4f1c9a0e7b2d58c3a91e06f2d7b48c5e-42"

// 2. Inspect the object
{"method":"tools/call","params":{"name":"inspect-object","arguments":{"id":"o-4f1c9a0e7b2d58c3a91e06f2d7b48c5e-42"}}}
// Response: {"kind":"hash-table","test":"EQL","entries":[...],"id":"o-4f1c9a0e7b2d58c3a91e06f2d7b48c5e-42"}
```

## `load-system`
Load an ASDF system with structured output and reload support. Preferred over
`(ql:quickload ...)` or `(asdf:load-system ...)` via `repl-eval` for AI agents.

If an installed copy has the same name as your project, call `load-system` on the
**test system** (for example `widget/tests`) before running its tests. Compare
`resolved_asd` with the absolute path of the expected definition. If they differ,
check the project root and ASDF source registry before continuing. A nested project
can lose to an already registered copy. Clearing FASLs does not change this choice.
Check the path again in the test report because the runner reloads the system.

To inspect an external dependency in pooled mode, call `load-system` on that
dependency. After a successful load, `lisp-read-file`, `fs-read-file` and
`clgrep-search` can use the directory containing its physical `resolved_asd`.
For example, if the reported file is `/opt/lib/example/example.asd`, search
`/opt/lib/example/` using the same session and `agent_id`. The server checks
that this physical directory matches the worker's registered
`asdf:system-source-directory` and contains the reported regular `.asd`.
Broad directories are refused. A component's `:pathname` outside this tree
grants no further access. The server does not load the system definition.

This adds read access only. Registering a system in the worker with
`asdf:load-asd` alone, loading a different system that depends on it or
running tests does not add its directory. A subsequent load result for that
system replaces its previous entry even when the spelling changes case.
If a reload fails, the previous location becomes unreadable through this
rule until another successful load confirms it.
Each request uses the sources of its current live worker. Killing, losing
or replacing that worker ends this access.
Other sessions and dedicated REPLs keep their own sets of sources.

Input:
- `system` (string, required): ASDF system name (e.g., `"cl-mcp"`, `"my-project/tests"`)
- `force` (boolean, default `true`): clear loaded state before loading to pick up file changes
- `clear_fasls` (boolean, default `false`) deletes cached FASLs for the project's
  registered components and project sources reached by this load. A package-inferred
  subsystem such as `my-app/src/contracts` uses its primary system, `my-app`, to select
  those outputs. Vendored dependencies such as those under `.qlot/` keep their FASLs.
  The files are recompiled in the current worker, where definitions from earlier loads
  can still affect compilation. Use `pool-kill-worker` to build from saved source in a
  fresh worker with an empty project cache. The project FASLs use the current worker's
  cache when the worker pool is enabled.
- `dependency_warnings` (string, default `"strict"`) accepts `"warn"` to continue
  after full warnings during dependency compilation. The warnings appear in
  `warning_records`. Full warnings during project compilation, compiler errors and
  missing compiler outputs still fail the load.
- `timeout_seconds` (number, default `120`): timeout for the load operation; must be positive

Output fields:
- `content`: summary text. Every full warning from the project's own files (`in_project`) is
  written whole, with its place (`file:line (defun name)`). Those from outside them -- a
  dependency's, which come first since dependencies load first -- follow, summed up by kind as
  `Nx <headline>`, or `Nx e.g. <headline>` when the kind's messages differ (a kind of one
  warning is written without `1x`); at most eight kinds are listed. A headline is a message's
  first sentence: its first line, joined with the lines after it, up to a blank line, while the
  text does not yet end in `.`, `:`, `!` or `?` (SBCL breaks some messages mid-sentence). What
  the joining adds is cut at 200 characters; a longer first line is kept whole. Style warnings
  are summed up by kind: how many there are and up to three of them, the project's before a
  dependency's, each in file and line order. A kind whose warnings all read the same is headed
  by that headline and lists their places; one whose messages differ -- SBCL signals every
  unused variable and every undefined function as one kind -- is headed `Nx of one kind:` and
  gives each listed warning its place and its own headline. Kinds holding a warning of the
  project's come first; eight kinds are written so, as many again past them get one line each
  (count, first warning, its place) -- an undefined function, reported when the compilation unit
  ends, is often in that last group -- and any further kinds are counted. A failed load sums its
  style warnings up the same way, under `Style warnings before the error`. A load that failed on
  a compile ASDF refused gives as its cause the full warnings signalled while a file compiled
  (`fails_compile`) and says to fix them. A full warning signalled earlier, while another file
  loaded, is listed apart as `Other warnings before the error`; when the refused compile had no
  warning of its own (it failed on an error, which the compiler output shows) no warning is
  blamed for it; a warning a compile was refused for is written whole wherever it comes from.
  The text ends with a hint by cause, the same one `run-tests` gives: a package at variance (an
  export, use or shadow the file no longer declares) that refused the compile, or one of the
  project's on a load that went on, gets a fresh worker with `pool-kill-worker`, which only that
  cures; a dependency ASDF cannot find is named, with where to register it; a system named that
  ASDF knows nowhere, the name to check; a `DEFCONSTANT` given a value not `EQL` to its own (a
  list or string is a new object on each compile), `defparameter` or
  `alexandria:define-constant`; a compile that failed on an error, the file to fix; any other
  error, a fresh worker only if the error is about what this worker holds
- `system` (string): echoed system name
- `status` (string) is `"loaded"`, `"timeout"`, or `"error"`. On timeout the
  result also has `isError: true` and keeps the timeout message.
  With the default warning policy,
  a full `WARNING` signalled while a file compiles (a duplicate definition, a type conflict,
  package variance, a wrong argument count to a function `defun`'d earlier in the same file)
  gives `"error"` and ASDF rejects the compiler output.
  (`ql:quickload` muffles such a warning, so a system that has only ever been quickloaded can
  fail here until the warning is fixed.) A `STYLE-WARNING` (unused variable, undefined
  function) never does, and neither does a full warning signalled outside a compilation
  (while a file loads, or an undefined variable reported at the end).

  A wrong argument count is checked against what the compiler knows of the callee at the
  call, so whether and how it is reported varies. To a function defined in another file it is
  usually only a `STYLE-WARNING`. To one defined later -- in the same file or a file loaded
  after it -- while the worker holds no definition of it, or to one declaimed `notinline` (as
  most of UIOP's and ASDF's functions are), it is not checked at all, as long as nothing has
  declaimed its type. When a reload recompiles the file, a call to a function defined later is
  checked against the definition the worker already holds, not the one in the file; a call to
  one `defun`'d earlier in the same file is checked against the file's. A load that succeeds
  is no proof that every call has the right number of arguments
- `duration_ms` (integer): load time in milliseconds
- `warnings` (integer): number of warnings kept, full and style together (when loaded; on an error,
  those recorded before it, when there were any). SBCL's `redefining X in DEFUN` notices, and its
  other `redefining X in ...` notices, are left out, on a first load and a reload alike: redefining
  is ordinary Common Lisp development, and a reload exists to do it. That includes one file
  replacing another file's definition -- a name taken in with `:import-from` and then defined again,
  say -- which plain `asdf:load-system` reports as `redefining`: here nothing reports it. Nothing
  else is left out or merged: every warning signalled is counted, so one that SBCL signals twice
  counts twice (an unused variable in a `defmacro`, which it compiles once for the rest of the file
  and once for the FASL). Two records that read the same may equally be two warnings, and nothing in
  them tells which
- `warning_records` (array, when there are any): one object per warning kept, in the order
  signalled:
  - `severity`: `"warning"` or `"style-warning"`
  - `class`: the condition's class, e.g. `"SB-INT:TYPE-WARNING"`
  - `message`: its text
  - `kind` (integer): shared by the warnings of one kind, counted from 1 in order of first
    appearance. A kind is a class and, for the classes SBCL uses for many messages
    (`SIMPLE-WARNING`, `SIMPLE-STYLE-WARNING`), a message template
  - `fails_compile` (boolean, present when true) marks a full warning that causes
    `compile-file` to report failure. Permitted dependency warnings under `"warn"` omit
    this field, as do style warnings and full warnings signalled outside compilation.
  - `in_project` (boolean) indicates whether the warning came from the project's own files.
    Permitted dependency warnings have `in_project` set to `false`, even for a dependency
    tracked under the project root. For other warnings, the file is the warning's place
    or the file loading when it was signalled, such as a dependency's `.asd` or FASL.
    A FASL stands for the source a registered system compiles into it, wherever the FASL
    is cached. A source is the project's when it is a source or
    `.asd` of the loaded system's project -- wherever that lies, so loading a library kept
    in `.qlot/local-projects/` lists its own warnings -- or when it is under the project
    root and the root's `.gitignore` does not leave it out: the rule the source scan of
    `clgrep-search` and `code-find-references` follows, so a dependency qlot installs in
    `.qlot/` is not the project's. Absent when nothing tells -- the warning names no file,
    its FASL is compiled by no registered system, or the judgement fails -- and such a
    warning is listed whole
  - `file`, `line`, `form` (for a warning the compiler has a place for: one signalled while a
    file compiles, or an undefined variable or function reported at the end): the source file, the
    line of the top-level form and the enclosing definition as the compiler names it, e.g.
    `"(defun wrong-arity)"`. `form` says where the warning is; it is not an argument for
    `lisp-edit-form`. For a top-level `defun`, `defmacro`, `defvar`, `defclass`, `defgeneric`,
    `defstruct` or `define-condition` the two read alike, but a method is named by its
    specializers alone (`"(defmethod sample (integer))"`, where `form_name` is
    `sample ((x integer))`), and a definition inside `eval-when` by itself rather than by the
    `eval-when`. Read the form at `file` and `line` to address it
- `warning_details` (string|null): the messages of those warnings, one per line
- `forced` (boolean, when loaded): whether force-reload was applied
- `clear_fasls` (boolean, when loaded): whether `clear_fasls` was requested
- `resolved_asd` gives the physical path of the requested system's definition when
  available, including ordinary ASDF lookups. `asd_location` is `project` for a file
  under the active root, `external` for one outside it, `no-root` when the session has
  no root, or `unknown` when the path or its location could not be determined.
  An external target is flagged in the summary even if it is intentional.
  With MCP 2025-06-18 or later every successful load includes these fields and
  the summary in `structuredContent`. Clients that prefer it may display JSON.
- `auto_discovered_asd` (string, when it happened): the system was not known to ASDF, and this
  `.asd` under the project root was found and registered for it. The text says
  `Auto-registered …`. This fallback, also used by `run-tests`, follows directories and
  selects regular files only within the resolved project root. A symlink to another
  tree cannot bring that tree into this search. ASDF's own lookup still runs first,
  including its search directly in the project directory and configured dependency
  locations. A definition resolved outside the project by ASDF still carries the
  external source notice.
- `compiler_output` (string, on error): the full compiler output. When it exceeds 2048
  characters, the text keeps the first and last 1024 and marks how many characters were
  omitted from the middle, so the file and the diagnostic near the end remain visible.
- `fasls_deleted` (integer, with `clear_fasls`): how many cached FASLs were deleted. `0` means
  nothing was forced to recompile, and the text says so
- `fasls_cleared_from` (string, with `clear_fasls`) names the system used to select project
  outputs, which is the primary system when a package-inferred subsystem was named.
- `same_second_fasls_deleted` (integer, present when any, `force` without `clear_fasls`): FASLs
  of the project's tree deleted because their source was written in the same second as them —
  ASDF's one-second timestamps would have reused them, running the code from before the edit.
  A count of deletions, not of compilations: a file this load reaches is compiled from source,
  one in a sibling subsystem it never reaches only when something loads it. A FASL whose
  source is newer still is deleted too but not counted, since ASDF recompiles it anyway. The
  project's tree leaves out what the root's `.gitignore` does, such as `.qlot/`, unless the
  system itself is kept there. The text says `Deleted N FASLs whose source was written in the
  same second`
- `message` (string|null): error or timeout message

Solves three problems with using `ql:quickload` via `repl-eval`:
1. **Staleness**: `force=true` (default) clears the named system and re-reads its `.asd`, so
   every system defined there that this load reaches (the named one and its dependencies) is
   loaded again: a stale file is recompiled, a current FASL is loaded as it is, and either
   replaces a definition made in `repl-eval`. In a package-inferred system the code lives in
   per-file subsystems that are neither cleared nor re-read, so a file of one is loaded again
   only when it is stale, and a definition made in `repl-eval` stays until it is: `load-system`
   on that file's own system (`my-app/src/states`), `clear_fasls=true` or `pool-kill-worker`
   drops it
2. **Output noise**: suppresses verbose compilation/load output
3. **Timeout**: dedicated timeout prevents hanging on large systems

Example JSON-RPC request:
```json
{"jsonrpc":"2.0","id":3,"method":"tools/call",
 "params":{"name":"load-system","arguments":{"system":"cl-mcp"}}}
```

## `fs-read-file`
Read text from the project, a registered ASDF source tree or an external
source directory loaded in this session's live worker (see [`load-system`](#load-system)).
These same roots apply to `lisp-read-file` and `lisp-check-parens`. Symbolic links
are checked by the real location of their targets.

Input:
- `path` (string, required): a project-relative or absolute path under a readable root
- `offset` (integer, optional, non-negative): 0-based position to start at, in **characters**
- `limit` (integer, optional, non-negative): how many characters to return, at most 1048576;
  omitted, the read goes to the end, up to that cap

Both count characters, so a window advanced by the characters it returned picks up exactly
where it stopped, in multibyte text too. A byte that is not valid UTF-8 before the window counts
as one character. An offset at or past the end returns an empty result, and the content says
so: `[Nothing read: offset N is at or past the end of the file (a B-byte file).]`,
`[Nothing read: limit is 0.]`, or `[The file is empty.]`.

Output:
- `content`: the text. Whenever text is left past a non-empty window — because `limit` stopped
  the read or the 1048576-character cap did — it is followed by
  `[TRUNCATED: showing M characters from offset O of a N-byte file. Use offset=K to read more.]`
- `text` (the text alone), `path`, `offset`, `limit`
- `truncated` (`true`), `next_offset` (K, the offset to continue from), `file_length` (the
  file's size in bytes) and `read_length` (characters returned): only with that marker. A result
  without the marker reached the end of the file.

Policy: reads are allowed only when the resolved path is under the project root or under `asdf:system-source-directory` of a registered system.
Dependency libs: reading source in Quicklisp/ASDF dependencies is permitted **only via `fs-read-file`**; do not shell out for metadata (`wc`, `stat`, etc.).

## `fs-write-file`
Write text to a file under the project root (directories auto-created).

Input:
- `path` (string, required): **must be relative** to the project root
- `content` (string, required)
- `allow_unparseable_overwrite` (boolean, default `false`) requests a guarded repair
  or the addition of a first form to an empty or comment-only Lisp source file.

Output: `content` (`Wrote PATH (N chars)`), `success`, `path`, `bytes` (a character count).
After a `.lisp`/`.asd` file is written its content is parsed: the write still succeeds, but
when the file does not parse the response adds `unparseable: true`, a `WARNING` with the
diagnosis, and a reminder that the next write to it needs `allow_unparseable_overwrite`.

Ownership: the write goes to a temporary file that is then renamed over the target. Replacing an
existing file keeps its read, write and execute bits (not setuid, setgid or sticky) and, as far as
the server's user may set them, its owner and group: both when the server runs as root, otherwise
the group when the server's user is in it. What could not be kept is logged as
`fs.write.ownership-not-kept`. A new file gets the server
user's owner and `#o666` less its umask. `lisp-edit-form` and `lisp-patch-form` write the same
way. Running in a container: see the README's *Running in a Container*.

Writes must stay inside the project root. For an existing `.lisp` or `.asd` file, use
`lisp-edit-form` or `lisp-patch-form`. A whole-file write requires both an explicit
`allow_unparseable_overwrite: true` and evidence of one of these cases.

- The parser found a missing or stray parenthesis, an unterminated string or an open
  block comment.
- The standard reader encountered a comma outside backquote in active code, or an
  unreadable dispatch such as `#<HASH-TABLE ...>`, `#)` or `#` followed by whitespace.
  Both checks keep the guard if the text mentions `in-readtable` or contains a
  dispatch the standard reader lacks, such as `#?`. The comma check also keeps it
  when `[`, `]`, `{`, `}` or `$` occurs anywhere, even in comments and strings.
  A system can install custom syntax without declaring it in the source file.
  If it does, use the `readtable` parameter for structural edits. A recovered
  listing from `lisp-read-file` helps find the relevant definitions.
- The parser reached an `in-readtable` declaration that the server cannot resolve,
  or its named reader cannot resolve a required package symbol.
- The source exceeds the nesting limit. This check runs before readtable selection
  and feature conditionals. Split or flatten the offending form.
- The file is empty or contains only whitespace and comments. Keep the comments when
  adding the first form. A file containing only inactive feature branches still has
  source, so it does not qualify as empty.
- Decoding failed and the entire file fits the read cap even in octets. Save a copy
  and recover the text in the correct encoding before replacing it with UTF-8.

For example, after creating `probe.lisp` with `(defun probe () ,42)`, check the location
with `lisp-check-parens`, read the complete source with `fs-read-file` and send the
corrected text using a relative path.

```json
{"path":"probe.lisp","content":"(defun probe () 42)\n","allow_unparseable_overwrite":true}
```

The repaired file is protected again. A truncated read, a generic I/O failure or an
unknown reader macro cannot justify an overwrite. Use the correct `readtable` for
custom syntax. The refusal without the flag includes
`allow_unparseable_overwrite_available: true` in the error data.

Concurrent cl-mcp calls: like `lisp-edit-form` and `lisp-patch-form`, a write holds one
per-file lock for its whole decide-then-write span, so a concurrent `lisp-edit-form` or
`lisp-patch-form` on the same file cannot land between this tool's overwrite decision and
its write. Those three parent-side tools are all the lock covers: a write made by the worker-side
tools (evaluation under `repl-eval`, and whatever `run-tests` and `load-system` write) takes no
lock and happens in a different process, and an external editor — and equally a second cl-mcp
server over the same checkout — is not coordinated. The lock is neither a transaction nor a
crash-safety mechanism.

## `fs-list-directory`
List entries using their names in this directory. A symbolic link keeps its
own name even if the target is missing or the link forms a loop. A link to
a readable directory is listed as a directory. Other links are listed as
files. Listing an entry does not grant access to its target.

Input:
- `path` (string, required): a directory under any source root readable by [`fs-read-file`](#fs-read-file).
- `show_hidden` (boolean, default `false`): also list entries starting with `.`, `.git`,
  `.hg`, `.svn`, `.cache` or `.fasl`. Compiled files (`fasl`, `ufasl`, `x86f`, `cfasl`) are
  left out either way

Returns: `entries` (each `{name, type}`, `type` being `"file"` or `"directory"`), `path`,
`show_hidden`, and `content` (`N entries in PATH`, then one `[dir]`/`[file]` line each).

## `fs-get-project-info`
Report project root and current working directory information for clients that need
to normalize relative paths.

Output:
- `project_root` (string): resolved project root
- `cwd` (string|null): current working directory
- `project_root_source` (string): `session` when this session set its own root (with
  `fs-set-project-root` or `initialize`'s `rootPath`/`rootUri`), otherwise `env`
  (`MCP_PROJECT_ROOT`) or `explicit` (the server default, set outside any session)
- `relative_cwd` (string|null): cwd relative to project root when inside it
- `workers` (array|null): the pool's workers, as `pool-status` lists them; `null` with the
  worker pool off

## `fs-set-project-root`
Set the calling session's project root to the client's location.

Input:
- `path` (string, required): path to the project root directory (absolute preferred; relative is resolved to an absolute directory)

This tool lets an AI agent tell the server where its project is, so that the session's
relative paths resolve correctly. It sets the session's project root; it does not change the
server process's working directory (see below). The directory must exist. The server
refuses `/`, `/tmp`, `/home`, `/etc`, `/usr`, `/var`, `/root` and `/proc`, as well as its
own `$HOME` and every ancestor of that directory. It checks paths as given and after
resolving symbolic links. Choose a specific project such as `$HOME/work/my-app`.
A refused change leaves the session's previous root in place. The same rules apply to
`initialize`, which ignores an overly broad client root and completes the handshake.

The root is the **calling session's own**: the parent-side tools (`fs-*`, `lisp-read-file`,
`lisp-edit-form`, `lisp-patch-form`, `lisp-check-parens`, `clgrep-search`, `project-scaffold`)
resolve that session's paths against it, and only that session's worker is told. Other
sessions on the same server keep their roots, and a session that never sets one works under
the server default (`MCP_PROJECT_ROOT`, or a root set outside any session). `initialize`'s
`rootPath` accepts a native path. Its `rootUri` alternative accepts local `file:` URIs with
UTF-8 percent escapes, including `file://localhost/`. A literal `+` in the path stays a plus.
A session's root is
dropped when the session ends (TCP connection closed, HTTP session deleted or expired).
A root given as a symbolic link (by either route) is resolved to what it names, and the
"too broad" check applies to that.

A session's root does not move the process working directory, which belongs to the server:
only a root set outside any session moves it. A relative `path` (`"."`) resolves against the
root in effect for the session — its own, or else the server default — and only when there is
neither, against the server's working directory; never against another session's root. `cwd`
in `fs-get-project-info` never shows another session's root.

Output: `content` (the status message) and `info`, an object with:
- `project_root` (string): new project root path
- `cwd` (string): the server process's working directory, which this tool does not change
- `previous_root` (string): previous project root path, or `"(not set)"`
- `status` (string): confirmation message

**Best Practice for AI Agents:** Call `fs-set-project-root` at the beginning of your
session with your current working directory to ensure file operations work correctly.

## `lisp-read-file`
Read a file with Lisp-aware collapsing and optional pattern-based expansion.
The collapsed view ignores a leading UTF-8 byte order mark and reports
`No top-level forms in this file.` when an empty or comment-only file
would otherwise give a blank result. Use `collapsed=false` for the raw text.

If a Lisp source file starts with `#!`, the structural readers, `lisp-check-parens`,
`lisp-edit-form` and `lisp-patch-form` skip the interpreter line. This works for
Roswell `.ros` scripts and `.lisp` scripts run with `sbcl --script`. Structural
edits keep the interpreter line, including its original line ending, even when
normalizing blank lines. Locations count from the beginning of the original file.
A later `#!` is read normally, even at the start of a nonzero-offset window.

Use the structural tools to change a definition in a `.ros` script. The whole-file
overwrite guard in [`fs-write-file`](#fs-write-file) applies to `.lisp` and `.asd`
files. It does not protect a `.ros` script from being replaced in full.

Inputs:
- `path` (string, required): absolute path or project-relative.
- `collapsed` (boolean, default `true`): when `true` and the file is Lisp source
  (`.lisp`, `.asd`, `.ros`, `.cl`, `.lsp`), return only top-level signatures
  (e.g., `(defun name (args) ...)`) while keeping `in-package` forms fully
  shown. The nine CL definers `defun`, `defmacro`, `defvar`, `defparameter`,
  `defconstant`, `defclass`, `defstruct`, `defgeneric` and `defmethod` show their
  lambda list (or value, superclasses, first slot); every other form whose head starts
  with `def` or `define-` -- `deftest`, `define-condition`, `deftype`, `defpackage`,
  `defsystem`, a project's own `define-*` -- shows its name alone, `(deftest my-test ...)`,
  with the spelling matched by `name_pattern`. Ordinary symbols appear in lower
  case without their package or `#:` (`(defpackage my-app ...)`). Escaped names
  retain case and spaces, so `|Foo|`, `|foo|` and `foo` are distinct. Ordinary
  symbols such as `3d` and `4x4` keep their bare spelling. Breaks inside a single
  symbol or string appear as spaces. A list name with an embedded line break
  appears as `#<multiline name "(setf |X\nY|)">`. Copy the quoted JSON string
  as `form_name` to preserve the break. `name_pattern` also searches the previous
  spelling with line breaks replaced by spaces. The outline shows a
  string with its quotes (`(defsystem "mylib" ...)` for `"MyLib"`), and a list such as
  `(define-controller (show :require-token t) ...)`. A name over 80 characters is cut at
  the last space before the limit, or at 80 when it has none. A top-level call whose head
  merely starts with `def` (`(default-handler x)`) is shown the same way, and so is a form
  whose head is not a COMMON-LISP operator and whose second element is a symbol -- FiveAM's
  `(test my-test ...)`, `(in-suite all)` (#322). Any other form shows its head,
  `(progn ...)`; a wrapper (`eval-when`, `progn`, `let`, `with-upgradability` …) is followed by
  the definitions directly inside it, indented under it (a definition under a `#+`/`#-` false
  here inside a wrapper is not listed). A definition's docstring follows as `;; first line`, taken
  from where its definer puts one: after a variable's value, a `defstruct`'s name, or a function's
  lambda list (never a function's only form, which is its value), so a variable whose
  value is a string does not show that value as its documentation. A variable's value is cut
  at 80 characters. A definition behind `#+`/`#-` shows its feature expressions in front of
  its signature (`49: #+sbcl (defun float-epsilon () ...)`), and one the reader skipped
  because its expression is false in the server -- the other implementation's twin -- is
  listed by the start of its text and `[not read: its feature expression is false in this
  server, whose *features* lack :ecl]` -- the features named, each said to be had or lacked
  by the server process's `*features*`, which is what the reader judged by (not the session
  worker's, and not features the file or its system pushes when loaded) -- (never expanded;
  read it with `collapsed=false`; edit it with `form_name` `"#+ecl name"`), whether the file
  is read by
  Eclector or by the CL reader (with `readtable`, or after an `in-readtable`), as long as its
  readtable reads `#+` and `#-` the standard way.
  Source is read as SBCL reads it and never evaluated (#319, #320), by every tool that parses
  a file and by `lisp-edit-form`/`lisp-patch-form` when they check `content`/`new_text`, so
  what an edit writes reads back: `#.FORM` is shown as written and stands for FORM
  unevaluated (a `#.` inside a feature expression counts as holding, so `#+#.(...)` keeps its
  form and `#-#.(...)` skips it), `#S(...)` builds no structure, SBCL's character names
  (`#\Nul`, `#\U+2192`, `#\RIGHTWARDS_ARROW`) are accepted, and a qualified symbol that a
  package of the server lacks (a typo, a newer API, `cl::foreign`) reads as a stand-in shown as
  `pkg:name`, interning nothing. Under a named readtable (a `readtable` argument or the file's
  own `in-readtable`) SBCL reads the file and checks proposed edits with the same rules.
  If the server lacks a package that exists in the worker, it can read `pkg:fn` and
  `pkg::helper` as uninterned symbols and continue to the following definitions. This
  preserves the source positions and does not load the application into the server.
  The readtable itself must still be registered there. A single-colon reference to a
  missing or internal symbol in an existing server package still fails. If the file
  already contains such a reference, `fs-write-file` with `allow_unparseable_overwrite`
  can rewrite the file.
- `name_pattern` (string, optional): CL-PPCRE regex; matching definition names are
  expanded even in collapsed mode. A definition's name is the second element of a `def…` /
  `define-…` form -- plus, for an FFI definer such as CFFI's `(defcfun ("strlen" c-strlen) …)`,
  its Lisp name `c-strlen` -- or of any other form whose second element is a symbol (FiveAM's
  `(test name …)`). The collapsed view lists the definitions directly inside a wrapper
  (`eval-when`, `progn`, `macrolet`, `let`, `with-upgradability` …) indented under it, and
  `name_pattern` expands the one that matches (#322). With the standard CST reader,
  active feature prefixes on the wrapper also work for reading, editing and patching
  (#420). For example, `#+sbcl (progn (defun f () 1))` exposes `f` on SBCL.
  When no name matches, the content opens
  with `NOTE: no definition's name matches name_pattern …`; `meta.name_matches` counts them.
- `content_pattern` (string, optional): CL-PPCRE regex applied to form bodies; if
  it matches, the full form is expanded. For non-Lisp files, this triggers a
  grep-like text filter with ±5 lines of context.
- `offset` / `limit` (integer, optional): slice window used when `collapsed` is
  `false`; defaults to `offset=0`, `limit=500` lines (`limit` must be positive, and also
  bounds the `content_pattern` filter's output for a non-Lisp file). When truncated, a
  `[Showing lines A-B of N. Use offset=B to read more.]` footer is appended; an offset past
  the end prints `[Offset N is past end of file …]`.
- `readtable` (string, optional): named-readtable designator for a file with custom reader
  syntax. The standard CL reader is then used instead of Eclector, so comments are not
  preserved.

A file over the 1 MB read cap cannot be collapsed and is an error.

A file the collapsed view cannot parse whole is still listed as far as it can be (#324),
and the content then opens with a `NOTE:` line saying where the parse stops, so a partial
listing never reads as the whole file; the reason follows the listing. Past an
`(in-readtable ...)` naming a readtable the server lacks, the rest of the file is listed
too, read without that readtable with Eclector's error recovery (an unknown reader macro
such as `#@` is skipped) under a `--- Read past the in-readtable without it ... ---`
line, and a file in standard syntax that fails only on an unknown dispatch macro is
listed the same way (`--- Read with recovery ... ---`). Those forms may be shown inexactly
and the editing tools cannot reach them; comments among them are not shown, and a form at
the very end of the file that recovery had to complete may show as `nil`. When the read past
stops again (a second readtable the server lacks, say), the listing says where. `meta` then
carries `unparseable: true`, `forms_read_past`, and `unparseable_from_line` when the line is
known. Under a readtable the server lacks no standard-syntax delimiter diagnosis is given: the
syntax it would judge is not the file's. The reason names no write path: this tool
only reads, and the file may be a dependency's; a parenthesis problem points at
`lisp-check-parens`, which gives the repair steps.

An **expanded** form is echoed from the file verbatim, so its text — including
comments inside the form — is exactly what is on disk, and the `NNN:` prefix on
each line is that line of the file. Text copied out of an expanded form can
therefore be used directly as `lisp-patch-form`'s `old_text`, which matches raw,
whitespace-sensitive text. **Collapsed** signature lines are printed rather than
quoted (a signature is a summary, not a quotation), and so is the subject of
`content_pattern`: the pattern matches the printed form, so it describes
structure rather than the file's whitespace.

Output fields:
- `content`: formatted text (collapsed Lisp view, raw slice, or filtered text).
- `text`: the same text as a plain string.
- `path`: relative to the project root when the file is under it, absolute otherwise (see
  [Paths cl-mcp prints](#paths-cl-mcp-prints)).
- `mode`: one of `lisp-collapsed`, `raw`, `text-filtered`, `lisp-snippet`,
  `text-snippet` depending on inputs and file type.
- `meta` includes `total_forms` and `expanded_forms` for collapsed Lisp.
  Slices and text filters have a boolean `truncated` flag. A slice also has `total_lines`.

## `lisp-check-parens`
Check balanced parentheses/brackets in a file slice or provided code; returns the first mismatch position.

Input:
- `path` (string, optional): a path readable by `fs-read-file` (mutually exclusive with `code`)
- `code` (string, optional): raw code string (mutually exclusive with `path`; exactly one of
  the two is required)
- `offset` / `limit` (integer, optional): window when reading from `path`, in characters

Output:
- `ok` (boolean), and `content` (the summary text)
- `message`: for `kind: reader-error`, the reader's message (there is no `expected`/`found`)
- `window` (`{offset, length, first_line}`): when only part of the file was read
- when not ok: `kind` (`extra-close` | `mismatch` | `unclosed` |
  `unclosed-block-comment` | `unclosed-string` | `reader-error` | `too-large`),
  `expected`, `found`, and `position` (`offset`, `line`, `column`; absent for
  `too-large`, where nothing was scanned); for an `unclosed-string` or
  `unclosed-block-comment` the position is the opening `"` or `#|`.
- for paren failures (`extra-close`, `mismatch`, `unclosed`): `likely_fixes`, a
  vector of `{line, original, repaired, delta, added, removed, column,
  removed_columns, before_comment, truncated, crlf}` inferred by parinfer from
  indentation (at most 10 entries; the rest are counted in
  `likely_fixes_omitted`). `column` is the 1-based column of the first change
  (where an insertion goes), `removed_columns` the columns of the `)` a
  removal drops, `before_comment` says the change goes before a trailing `;`
  comment, `truncated` says `original`/`repaired` were cut to 120
  characters and are then descriptive, not text to write back, and `crlf`
  says the line ends in CRLF (`original`/`repaired` are shown without the
  carriage return, so `repaired` is not the line to write back either). Empty
  when no repair could be inferred.
- for `unclosed`: `next_top_level_line`, the line of the first column-0 `(`
  seen while the form was still open, when there is one and no likely fix
  lands on or after it (the field is set exactly when the summary prints the
  next top-level form hint).
- `false_positive` (`true`, present only then): the editing tools' reader
  accepts the input (a `path` or inline `code`), so the scan's finding is most
  likely a false positive (for example, `a]` or a custom reader macro). No
  `likely_fixes` or instruction is attached in that case.
- The summary text repeats the diagnosis in prose: the unclosed form's line and
  head, a `Likely fix, inferred from indentation:` block, and the next top-level
  form hint. Each likely-fix line is written to be applied verbatim: `add N ")"`
  only when the closers go at the very end of the line, `remove N ")"` for a
  pure removal, `insert N ")" at column C (before the trailing ; comment)` when
  they go before a comment, and otherwise the resulting line; a line cut at the
  120-character bound is described by position, never offered as text to write.
  When the fixes follow the indentation where it disagrees with the text's own
  closing parens, a NOTE names every form they move out of the form the parens
  put it in (`line 4 "(min count room))": by your parens inside "(if (< room
  0)" (line 2), repaired inside "(defun clamp ..." (line 1)`) and gives the
  parens reading as the alternative (`add N ")" at the end of the form
  instead`, counted per form when several forms are broken), followed by the
  lines to re-indent so the indentation matches that reading (`Then re-indent
  the form at line 4 to sit inside "(if (< room 0)" (line 2)`); appending the
  closers alone would leave the indentation that caused the ambiguity. The
  note names the lines; writing the re-indented code is the caller's. The note is
  withheld when the reader, reading the text's top-level forms in order,
  reaches an `(in-readtable ...)` form before the broken one (any case, any
  package prefix; a quoted list, the word in a comment or string, and a
  declaration after the breakage do not count) whose readtable changes the
  syntax, since its reader macros may consume parens as data. That is decided
  as `lisp-edit-form` decides it: `:standard`, or any readtable that reads
  like it, keeps the note, and a designator that does not resolve in the
  server withholds it. Neither reading is judged: an `if`'s dedented else branch and a
  statement after a `when` have the same shape, and only the author knows
  which was meant (issue #183). Failing that, when a fix closes a form whose
  next code line sits at the same indentation, or in column 1 below an
  indented fix line (a body that lost its indentation, which the per-form
  comparison cannot tell from the next top-level form), a NOTE says the lines
  below have left that form; when the
  fix rests on an unclosed `[`/`{`, a reminder says the `)` fixes are wrong if
  that bracket was meant as `(`. The next top-level form hint names its
  evidence (a `(` in column 1 while a form is still open) and is dropped when
  a likely fix lands on or after that line, since the two would contradict.
  A verdict the editing reader contradicts is headlined as a likely false
  positive, with no edit instruction.

- `next_tool`, `fix_code` and `required_args` indicate how to proceed. An eligible
  whole-file diagnosis under the project root points to `fs-write-file` with
  `allow_unparseable_overwrite` for a delimiter problem, unreadable dispatch,
  misplaced comma or excessive nesting. A window, inline snippet or file outside
  the project root never receives this overwrite instruction. When structural
  editing is possible, a delimiter diagnosis can point to `lisp-edit-form`.

Notes:
- Uses the same read allow-list as `fs-read-file`. Input over 2 MB, or a file
  read that `fs-read-file` truncated at its 1 MB cap, is reported as
  `kind: too-large` rather than diagnosed from a prefix.
- When a `path` fails the scan, the file is also parsed with the editing tools'
  reader (`*read-eval*` off; an in-file `in-readtable` is honoured, so its
  reader macros run in the server process, as they do for `lisp-read-file`)
  to decide the next step; inline `code` that fails the scan is read the same
  way (an `in-readtable` inside the snippet is honoured too). When that reader
  accepts the input, the scan's
  finding is a false positive: the text says so first, no `likely_fixes` /
  `next_top_level_line` are returned, and no "Replace it with" / "Close it
  with" instruction is attached. The overwrite hint is offered only for a file
  under the project root, since that is all `fs-write-file` can write.
- A windowed read (`offset` > 0, or `limit` that the file fills) is a prefix
  too: `kind` and `position` are reported, but no `likely_fixes`,
  `next_top_level_line` or diagnosis text, because a valid file's slice looks
  unbalanced. `position.line`/`column` count from the start of the window,
  `position.offset` from the start of the file.
- Ignores delimiters inside strings, `;` line comments, `#| ... |#` block
  comments (nested), `#\x` character literals, `\`-escaped characters and
  `|...|` symbols.
- `[`/`{` are still tracked as delimiters, so a symbol such as `a[b` produces a
  `mismatch` that the text flags as a possible false positive.

## `lisp-edit-form`
Perform structure-aware edits to a top-level form using Eclector CST parsing while
preserving surrounding formatting and comments. Supports replace, insert_before,
insert_after and delete operations, with automatic parinfer repair for missing closing
parentheses.

Input:
- `file_path` (string, required): absolute path or project-relative path
- `form_type` (string, required): form constructor to match, e.g., `defun`, `defmacro`, `defmethod`; a package
  prefix is ignored, so `asdf:defsystem` and `defsystem` both match `(asdf:defsystem ...)`; a colon inside
  the name itself still matches as written (`def:thing`, or `|def:thing|`, for `(|DEF:THING| ...)`), and
  when those two readings name different forms the call is refused as ambiguous. When nothing
  matches, the error lists the file's forms of that type (or all its top-level forms when it has none)
- `form_name` (string, required): name/specializers to match; for `defmethod` include specializers such as `"print-object ((obj my-class) stream)"`. A leading `#:` or `:` is stripped (`"#:my-pkg"` matches `(defpackage #:my-pkg ...)`), and a `defstruct` with options, `(defstruct (name opts...) ...)`, is matched by its bare name. A form under a `#+`/`#-` expression false in the server is named with its expressions in front, `"#+ecl impl"` (see `content` below). When no top-level form has the name, a definition directly inside a wrapper (`eval-when`, `progn`, `with-upgradability` …) is reached, and edited in place without touching the wrapper's spacing -- an insert after its last definition goes on its own line at that definition's indentation, so give multi-line `content` the indentation it should have; when a top-level form has the same name, the top-level one is meant, and the nested one cannot be named; an FFI definition such as `(defcfun ("strlen" c-strlen) …)` is also reached by its Lisp name `c-strlen` (#322)
- `operation` (string, required): one of `replace`, `insert_before`, `insert_after`, `delete`
- `content` (string): the form text to insert or replace with; required for every operation but
  `delete`, where it is ignored. `replace` takes exactly one top-level form (several are an error
  whose data carries a `remediation`); `insert_before` and `insert_after` take one or more,
  inserted in order as one block. A `replace` of a form written behind `#+`/`#-` feature
  expressions (`#+sbcl (defun ...)`, `#+sbcl #+x86-64 ...`) keeps them, with any comment
  between them and the form, in front of the new form when `content` does not start with
  feature expressions of its own; the summary then says `Kept #+sbcl in front of the form`
  and the result carries `kept_feature_expression`, the expressions alone. Start `content`
  with the expression it should have to change the condition; to drop it, `delete` the form
  and insert the bare definition with `insert_before`/`insert_after` on a neighbouring form.
  The form after a `replace` content's own expression is validated (and repaired)
  whether or not that condition holds in the server, so `#-sbcl (defun ...)` on SBCL is
  accepted, while an expression with no form after it, or one that breaks the feature
  expression grammar (`#+(not a b)`, `#+(bogus a)`), is refused and nothing is written.
  A form under an expression false in the server (`#+ecl` on SBCL) is never read. A plain
  `form_name` reaches its active twin; write the skipped form's expressions in front of its
  name, as the file writes them (`"#+ecl impl"`; compared case-insensitively, so copy the
  spelling a "not found" listing shows), to edit that form instead -- `lisp-patch-form` and
  `lisp-macroexpand` take the same name (the latter refuses to expand such a form), and a
  plain name reaches a skipped form when no form read here has that name. Its expressions are
  kept by a `replace` as for any form, and the summary says the server does not read the form
  (`inactive_form` in the result). A `replace` of a form the server reads whose content opens
  with expressions false in the server is refused, and nothing is written, when the file holds a
  skipped form that is the same definition (head and whole signature, a method's
  specializers included) as the form replaced or as the content, however its expression is
  spelled (`#-sbcl` and `#+(not sbcl)` alike), or one that cannot be read but starts with
  the same head and name: applying it would take away the definition the server uses and
  leave two forms under the false condition (#316). The refusal names both lines and,
  for a top-level skipped form, the `form_name` that reaches it. Inside a wrapper,
  stacked conditionals can make one source range cover a skipped sibling and the
  active definition. Both edit and patch refuse that range to preserve the sibling.
  At top level and inside a wrapper, an outer conditional can take the next
  definition as its argument if an inner conditional skips a form. Preview and
  apply both refuse edits that could change that argument. Neither replacement
  nor insertion can introduce a new stack of feature expressions, even at the
  end of a file where the reader could run out of forms. Both `insert_before`
  and `insert_after` check every top-level form in the inserted block, including
  forms skipped under the server's features. Use a single expression such as
  `#+(and (not ccl) sbcl)` to guard one form. When a sibling follows, deleting or
  shortening a stack could expose that sibling under other feature settings.
  Keep the existing expressions when replacing the body. A bare replacement
  form keeps them automatically.
  A "not found" listing shows skipped forms with
  their expressions in front (`#+ecl (defun impl)`). `insert_before`/`insert_after` read their
  content in the
  server: content that is only a form under an expression false there reads as empty and is
  refused, and so is one that directly follows content's single readable form (as trailing
  text); next to two or more forms, or after a comment, it is written as it is, uncounted.
  Comment-only content keeps no expression, which would otherwise fall onto the next form in
  the file. `delete` removes the expressions with the form
- `dry_run` (boolean, default `false`): preview changes without writing to disk
- `normalize_blank_lines` (boolean, default `false`): by default an edit changes the form's own
  text and nothing else (#326): `replace` swaps the form for the content (its outer whitespace
  trimmed), `delete` removes the form and the gap after it (the gap before it when it is the
  last form), and an insert puts its forms beside the target with the gap the file already has
  there, so replacing a form and then restoring its text restores the file. Pass `true` to also
  normalize the blank lines around the edited form to one blank line between top-level forms.
  A `replace` whose content is the form already there changes nothing, spacing included (`No
  change …`). When a normalizing `replace` also moves the blank lines around the form -- forms
  written with no blank line between them are set apart -- the summary says so and the result
  carries `blank_lines_normalized: true`. A comment written
  directly above the form (`;` lines with no blank line between them and the form, a `;;;`
  header among them) is the form's in either mode: `replace` keeps it attached, and
  `insert_before` puts the new form above it; `delete` leaves it. A `;` comment on the rest of
  the form's last line belongs to that form in either mode. `replace` keeps it on the
  replacement's last line. If that line already has a `;` comment, the file's original comment
  goes on the next line. `insert_after` goes below the comment, and `delete` removes it with
  the form. The active readtable determines which characters count as whitespace around
  the target. A default insertion copies the adjacent gap verbatim, including its original
  line endings in a mixed file. Newly generated separators and formatting breaks in standard Lisp use
  the file's dominant ending (CRLF or LF, with LF on a tie). Strings, escaped symbols and
  character literals retain their submitted characters. With a named readtable other than
  `:standard`, submitted form text keeps its line endings because reader macros may consume
  newlines as data.
  Every summary names the line the matched form
  starts on, its `#+` line when it has one (`Applied replace to defun beta (line 4) in …`, also
  the result's `line`), and a "Multiple matches" error lists each candidate with its line
- `readtable` (string, optional): named-readtable designator for files using custom reader
  macros. **The readtable must be registered in the cl-mcp server process**, which is where
  files are parsed. `load-system` and `repl-eval` load into the session's *worker*, so
  registering it there does not reach the server, and no tool registers one in the server.
  cl-mcp depends on `named-readtables`, so the registry always exists in the server and "not
  registered" means exactly that. When the parser reaches a top-level `(in-readtable ...)` naming
  a readtable the server does not have, it **stops there** rather than carrying on with the standard reader — an unknown
  readtable may have changed what quote, case or a macro character mean, so a file that happens
  to read without it has not been shown to read correctly. The forms read before the declaration
  stay editable; the rest is not editable at all, and for that file `fs-write-file` with
  `allow_unparseable_overwrite: true` is permitted so it can still be rewritten whole. Only a
  declaration the parser actually reached counts: a mention in a comment, a string or a quoted
  list is not one, and neither is a declaration further down the file than the reader got.
- `guard` (object, optional): an edit_guard object (design doc
  `2026-09-16-clos-describe-fail-closed`, section 4.1) pinning the edit to the exact file and
  form an earlier read observed — `clos-describe`'s own `edit_guard` field, on a `matched`
  entry, is one. See "Edit guard" below.
- `guard_token` (string, optional): the same guard in the compact one-line form `clos-describe`
  prints beside a matched definition as `[guard: ...]`:
  `version|file_digest|form_start|form_end|form_digest|abs_path`, with `abs_path`
  percent-encoded so neither the separator nor a line break can appear inside it. Copy it
  verbatim; it is read back into the object above and runs the identical six checks. This is the
  form to use when working from `clos-describe`'s content text, which is where the token appears
  — the `edit_guard` object itself is a sibling JSON field many clients never render.

  Both guard arguments are judged on the key being **present**, not on its value being useful.
  Sending `guard` and `guard_token` together is an error rather than one silently winning, and
  sending either as `null`, `false` or any other value of the wrong shape is an argument error —
  not a silent fall-back to an unguarded edit. Omit the argument entirely to edit without a
  guard. A token that is present but cannot be read is likewise a guard *conflict*, not a
  missing guard: the edit is refused, never downgraded.

For both `lisp-edit-form` and `lisp-patch-form`, copy the symbol spelling
from the collapsed view, including any vertical bars. For example, `"foo"`
matches `(defun foo ...)` and `"|Foo|"` matches `(defun |Foo| ...)`.
A missing `foo` cannot fall back to `|Foo|`, even if that is the only
definition. Use `"|weird name)|"` for a name containing a closing parenthesis.
For a symbol with an embedded line break, use its exact spelling from the
source, such as `"|X\nY|"` in JSON. Its one-line spelling `X Y` can be ambiguous.

Matching a `defmethod`: package prefixes (`pkg:`, `pkg::`) and line breaks in `form_name` are
ignored, so `"sb-gray:stream-write-char ((s my-pkg::sink)\n    character)"` matches
`(defmethod stream-write-char ((s sink) character) ...)`. A `form_name` equal to one method's whole
signature picks that method over others it only abbreviates: `"area ((s circle))"` picks the
primary method, not `area :around ((s circle))`. Same-name methods whose specializers differ only
in package (`((w a:widget))` and `((w b:widget))`) match the same `form_name`; the
`Multiple matches` error lists them, and a `[N]` suffix (`"render ((w widget))[1]"`, 0-based)
picks one. A list-valued name -- a `declaim`'s declaration, a `(setf name)` function -- is
matched the same way, keywords kept: the "not found" listing writes it on one line, and that
text, or the same name broken over lines, addresses the form. A name longer than 1000 characters
(a data form's quoted list or vector, say) is matched only by the text the listing shows for it. Other form types compare
`form_name` as written, so a string name such as `"/users/:id"` keeps its colon and spaces.

Brackets can also belong to a name. The shared form selector tries both the literal
name and the indexed reading of a final `[N]`. Each reading follows the same search
order independently, so a top-level literal cannot hide an indexed target inside a
wrapper or an inactive feature conditional. For example, `foo[1]` selects a definition
named `foo[1]` if there is no second `foo`. If both readings select different definitions,
the tool reports an ambiguity and leaves the file unchanged. In that case, `foo[1][0]`
selects the first literal `foo[1]` and `foo[01]` selects the second `foo`, provided those
spellings are themselves unambiguous.

Operations:
- **replace**: Replace the entire matched form with `content` (one form)
- **insert_before**: Insert the forms of `content` before the matched form
- **insert_after**: Insert the forms of `content` after the matched form
- **delete**: Remove the matched form (`content` is ignored)

**Adding helpers and renaming a definition.** Insert all the helpers in one
`insert_before` or `insert_after` call while the original name still works.
Then use `replace` on the original definition. For example, to rename `old`
to `fresh` and add two helpers below it, send these arguments in separate calls
and check that the first succeeded before sending the second.

```json
{"file_path":"src/f.lisp","form_type":"defun","form_name":"old",
 "operation":"insert_after","content":"(defun helper () 1)\n(defun other () 2)"}
```

```json
{"file_path":"src/f.lisp","form_type":"defun","form_name":"old",
 "operation":"replace","content":"(defun fresh () (+ (helper) (other)))"}
```

Each call writes independently. If the second fails, the helpers are still
in the file. When using `guard` or `guard_token`, obtain a fresh guard after
the insertion because it changes the file digest. If you replace first, use
the replacement's type and name for the insertion.

Auto-repair: when `content` does not read, missing `)` are inferred from
**indentation** (parinfer indent mode) and the repaired form is written. The
inference can place a `)` on the wrong line when the indentation is not what
you meant, moving a sub-form in or out of its parent while still producing
readable code. The response therefore shows the changed lines and the repaired
form; check them, and use `dry_run: true` when the content is non-trivial.
When the repair moved anything out of the form your own parens put it in, a
NOTE names each such form with both parents and says how to get the parens
reading instead (resend the content with the missing `)` at its end, and
re-indent the named lines so the indentation says what the parens say); the
repair is still written, so read that NOTE before moving on. It is not given
under a `readtable` that changes the syntax, where the parens reading would
not be a Lisp reading at all. A
`]` or `}` left where `)` was meant, and any leftover the repair cannot make
readable, is refused with the same line-level diagnosis as `lisp-check-parens`
and nothing is written. A repair that would change text inside a string or a
comment is refused too, even when the result happens to read: a fix the tool
would not suggest is not written either. Content that reads but whose scan
finds a `]`/`}` where `)` was expected (`(list a] 1)`) is written and flagged
with `bracket_warning` (also in the summary and in dry-run), as
`lisp-patch-form` does. A `readtable` argument (or an `in-readtable` earlier in
the file) that actually changes the syntax switches these standard-syntax
verdicts off and leaves the verdict to the reader.

Output:
- `path`, `operation`, `form_type`, `form_name` describe the original request.
- `next_target` (optional) gives the selector for the resulting definition after
  a `replace` that changed the file. For the example above, `form_name` stays
  `"old"` and `next_target` is
  `{"file_path":"src/f.lisp","form_type":"defun","form_name":"fresh"}`.
  This selector does not check for later file changes. Use a guard for that.
  The tool only supplies it when the new top-level definition can be
  identified unambiguously. If it is absent, use `lisp-read-file` to choose
  the next target.
- `would_change` (boolean): whether the file was modified
- `bytes`: size of the updated file content, in characters
- `forms` (integer, only when `content` held more than one form): how many it held (also in
  dry-run output)
- `bracket_warning` (string, optional): the content reads, but its delimiter
  scan found a `]` or `}` where `)` was expected (a symbol character in
  standard syntax, so a `)` typo survives); the edit is applied and the
  summary repeats the warning. Also present in dry-run output.
- `content`: human-readable summary string of the applied change

Dry-run output (when `dry_run` is true):
- `path`, `operation`, `form_type`, `form_name`, and `forms` for a multi-form `content`
- `would_change` (boolean): whether the operation would modify the file
- `target` echoes `file_path`, `form_type`, `form_name` and `operation`, including
  any index in the selector. Its `line` is one-based. `start` and `end` are
  zero-based character offsets in the original file, with `end` exclusive.
  Slicing that range gives `original`, even for two definitions on one line.
- `matched_signature` describes the definition selected before the edit. It
  includes a method's qualifiers and specializers even when selected by name
  or index. It uses the original spelling where the reader exposes the parts
  of the form. Otherwise it prints the parsed signature. Long signatures are
  abbreviated, so use the target range to identify the exact occurrence.
- `summary` gives `would_change`, `inserted_forms`, `replaced_forms`,
  `deleted_forms` and `line_delta`. A replacement counts as one replacement,
  including replacement by a comment. An insertion counts top-level source
  forms, including inactive reader conditionals. Comments count as zero.
  The signed line difference includes repairs and spacing changes. CRLF
  counts as one line ending and a final line without a newline counts too.
- `diff` is a unified diff excerpt of at most 2,048 characters. It shows a
  single hunk without surrounding context. Each side has its own space and
  marks omitted text with `truncated`. When the text summary shortens either
  the original or the proposed form, it also shows the diff for a changed edit.
  Use `preview` for the complete result.
  A no-op returns an empty diff, zero counts and `would_change: false`.
- `original` (string): the matched form text before changes
- `preview` (string): full file preview with changes applied, including surrounding comments
- `preview_form` (string): just the edited form after changes, or `"(form removed)"` for `delete`. This is what the human-readable summary shows; `preview` holds the whole file and is not inlined into the summary, so a dry-run against a large file no longer returns the file twice.
- `parinfer_warning` (string, optional): auto-repair warning when closing delimiters are added
- `content`: human-readable summary

For example, replacing `(defun f (x) x)` on the first line of a file ending
with a newline yields these additional fields in the preview.

```json
{
  "target": {
    "file_path": "src/f.lisp", "form_type": "defun", "form_name": "f",
    "operation": "replace", "line": 1, "start": 0, "end": 15
  },
  "matched_signature": "(defun f (x))",
  "summary": {
    "would_change": true, "inserted_forms": 0, "replaced_forms": 1,
    "deleted_forms": 0, "line_delta": 0
  },
  "diff": "@@ -1,1 +1,1 @@\n-(defun f (x) x)\n+(defun f (x) (1+ x))\n"
}
```

**Invalid content.** If the proposed `content` still fails to parse after any
permitted repair, the file stays unchanged. With MCP 2025-11-25 or later, look
for `result.isError: true` and read `result.remediation`. Earlier versions
return JSON-RPC error `-32602` with the same object in `error.data`.
For example, submitting `"(a)\n  #?"` gives this diagnostic.

```json
{
  "code": "content_parse_error",
  "kind": "reader-error",
  "line": 2,
  "column": 3,
  "offset": 6,
  "snippet": "  #?",
  "next_tool": "lisp-check-parens",
  "required_args": ["code"]
}
```

When available, `line` and `column` count from 1 and `offset` counts characters
from 0 in the submitted `content`, including any leading feature expressions.
`snippet` shows up to 160 characters of that line around the failure.
`kind` identifies a reader error, a malformed feature expression
(`feature-expression`), or a delimiter problem (`unclosed`, `extra-close`,
`mismatch`, `unclosed-string`, or `unclosed-block-comment`). For more detail
on delimiters, pass the original `content` as `code` to `lisp-check-parens`.
Several complete forms supplied to `replace` yield `multiple_forms_not_supported`.
The tool leaves the file unchanged. The remediation includes
`"rename_operation_sequence": ["insert_after", "replace"]` for adding helpers
below the original definition before renaming it. The existing
`example_operation_sequence` shows the alternative order, which requires
targeting the replacement in the second call.

**Edit guard.** Without `guard`, `lisp-edit-form` matches `form_type`/`form_name` against
whatever is on disk right now — there is no guarantee that form is the same one an earlier
read (a `clos-describe` call, say) observed; something else may have replaced, moved or
deleted it since. Passing `guard` — or `guard_token`, its compact one-line spelling, which is
read back into the same object first — closes that gap: `replace`, `insert_before`,
`insert_after`, `delete` and `dry_run` all run the same six checks, in order, **before writing
anything**:

1. `guard.version` is `1` (the only version this tool understands).
2. `guard.abs_path` names the same file `file_path` resolves to.
3. `guard.file_digest` matches an MD5 digest of the file's current bytes.
4. `guard.form_start`/`guard.form_end` (0-based characters, end exclusive) are a valid range
   in that same reading of the file.
5. The form `form_type`/`form_name` matches today has exactly that range — not a different
   definition that happens to share the name.
6. When present, `guard.form_digest` matches an MD5 digest of that range's text.

The file is read once for these checks, and the very same bytes are what gets edited — never a
second, possibly different, read. The first check that fails stops everything: **nothing is
written**, not even under `dry_run`, and the file is byte-for-byte unchanged. The failure is a
tool error whose JSON also carries `conflict`: `{"reason": "<one sentence>", "expected": ...,
"actual": ...}`. There is no fallback to a plain name match and no adopting the new digest to
continue — re-run whatever produced `guard` (a fresh `clos-describe`, for instance) and retry
with the new value. Calling without `guard` is unaffected and keeps working as before; it is
just not protected against this class of surprise.

Checks 1-4 run before the file is parsed; checks 5-6 run once `form_type`/`form_name` has
matched a form. That split is what a changed file gets: once `guard.file_digest` no longer
matches, the call reports the `conflict` even when the lookup could not have finished anyway —
the observed form renamed or deleted, its name now matching several forms, or the file no longer
parsing at all. The reason names the `file_digest` mismatch, which is the change to look at
first, rather than the `not found`, `Multiple matches` or unparseable-file error the lookup would
otherwise have raised. When the file is *unchanged*, none of those is a guard problem: a
`form_type`/`form_name` that names nothing still gets the ordinary `Form <type> <name> not found
in <path>` error, and an ambiguous one still gets `Multiple matches ... Specify an index:`, so a
guard never turns a caller's own mistake into a `conflict`. A path the read policy refuses, a
file over the read limit and a file that is not valid UTF-8 likewise stay plain errors. So
does a file deleted, or otherwise made unreadable, after `guard` was issued: the snapshot
read that every check needs fails before any digest exists to compare against, so there is
nothing to build a `conflict` payload from, and the call gets the plain `Cannot read <path>
to verify guard: <reason>` error instead.

What this does *not* protect against: `guard` is a precondition, not an access token or a
lock — the existing path validation and write limits still apply unchanged (a guarded call
reaches no file, and writes no file, that an unguarded call could not). Reading for a guarded
call is capped the same way an ordinary `lisp-edit-form` read is: it reads the whole file in one
pass, so the digest it checks and the text it edits always agree, and refuses — never
truncates — a file at or over the same read limit an unguarded call would refuse too; a guard
never lets this tool read more than an unguarded call could. A file that is not valid UTF-8 is
refused the same way, with a plain error rather than a `conflict`: its undecodable bytes would
be replaced by `?` on the way back to disk, and an unguarded call refuses it too (its decoder
signals). This is not compare-and-swap.
Between the check above and the write, no *other write by these three tools* can slip in:
`lisp-edit-form`, `lisp-patch-form` and `fs-write-file` take one per-file lock, and
`lisp-edit-form` holds it from before it reads the file until after it writes, so read → check →
build → write is one critical section. A second concurrent edit of the same file therefore runs
after this one finishes, reads what it wrote, and — with the same `guard` — gets a `conflict`
instead of silently overwriting it. The lock lives in the parent process's own memory and only
those three tools take it, so it orders **nothing else**: a write made by the worker-side tools
(evaluation under `repl-eval`, and whatever `run-tests` and `load-system` write) takes no lock and
happens in a different process, and an external editor — and equally a *second cl-mcp server*
running over the same checkout — is not coordinated either; those windows are not closed. What
*is* caught: any change after `guard` was built, reusing the same `guard` for a second edit after
the first one already succeeded, and a change anywhere else in the file (an edited `in-package`,
say) even when the target form's own text is untouched.

## `lisp-patch-form`
Scoped text replacement within a matched top-level Lisp form. Finds `old_text` (exact,
whitespace-sensitive match) within the form and replaces it with `new_text`. Most
token-efficient way to make small changes to large forms.

Does NOT auto-repair parentheses — if the patch breaks form structure, it fails
immediately and no changes are written to disk. Use `lisp-edit-form` instead when
replacing or inserting entire forms.

Preview and apply both reject a patch that could make a stacked reader
conditional take a different argument or reach the end of the file without
one. This includes definitions inside wrappers. A patch can still change the
body while keeping the existing feature expressions.

To repair a stack, target the guarded definition and patch just its prefix.
For example, change `#+sbcl #+sbcl` to `#+sbcl` in one patch. This keeps the
guard on that definition and can restore a following definition that was
hidden under other feature settings. The repair must leave the body unchanged
and preserve the argument of any earlier conditional.

Several patches to one file go in one call with `patches` (#326): an array of
`{form_type, form_name, old_text, new_text}` objects, passed instead of those four
arguments. They are applied in order, each to the text the ones before it left (so a later
patch may target a form an earlier one renamed or changed), and the file is written once.
The first patch that cannot be applied -- its form not found, its `old_text` not found
exactly once, a form that no longer reads -- fails the call with `Patch N of M (type name):
…`, and nothing is written: a rename across a function and its callers is never left half
done. `dry_run` writes nothing and its content text shows each patched form under
`--- patch N (type name) ---` (the whole file is the `preview` field). The result carries
`patches` (dry run) and
`bracket_warnings` (`[{patch, warning}]`) instead of the single-patch fields.

When the patched form no longer reads, the error explains the breakage: if
`new_text` opens and closes a different net number of `)` than `old_text`
(parentheses inside strings and comments do not count), the message says how
many `)` to add to or remove from `new_text`; otherwise it carries the same
line-level diagnosis as `lisp-check-parens`, with line numbers counted within
the patched form, plus the reader's own error when a `]`/`}` may be a symbol
character. Under a `readtable` (argument or `in-readtable` in the file) that
changes the syntax, only the reader's error is reported. If the file itself
does not parse, the error names the line to fix and the recovery path
(`lisp-check-parens` → `fs-read-file` → `fs-write-file` with
`allow_unparseable_overwrite`).

Input:
- `file_path` (string, required): absolute path or project-relative path
- `form_type` (string, required): form constructor to match, e.g., `defun`, `defmacro`, `defmethod`; a package
  prefix is ignored, so `asdf:defsystem` and `defsystem` both match `(asdf:defsystem ...)`; a colon inside
  the name itself still matches as written (`def:thing`, or `|def:thing|`, for `(|DEF:THING| ...)`), and
  when those two readings name different forms the call is refused as ambiguous. When nothing
  matches, the error lists the file's forms of that type (or all its top-level forms when it has none)
- `form_name` (string, required): name/specializers to match; for `defmethod` include specializers such as `"print-object ((obj my-class) stream)"`; `"#+ecl impl"` names a form under a feature expression false in the server, as in `lisp-edit-form`
- `old_text` (string, required): whitespace-sensitive text to find exactly once in the form.
  Under the standard readtable, a bare LF matches either a formatting LF or a formatting CRLF,
  so multiline code copied from `lisp-read-file` works. Literal data and text under other named
  readtables match exactly. An explicit CR matches literally. All matches count, including both
  formatting line endings in a mixed file.
- `new_text` (string, required): replacement text. Formatting line breaks follow the file's
  dominant ending under the standard readtable, with the same literal and readtable handling
  as `lisp-edit-form`. The rest of the form and file keep their original text.
- `dry_run` (boolean, default `false`): preview changes without writing to disk
- `readtable` (string, optional): named-readtable designator for files using custom reader macros

`form_name` matches a `defmethod` as in `lisp-edit-form`: package prefixes and line breaks in it
are ignored, the method whose whole signature equals `form_name` is preferred over one it
abbreviates, and same-name methods from different packages need a `[N]` suffix.

No `guard`: `lisp-patch-form` takes no guard argument, so it always patches whatever
`form_type`/`form_name` match on disk right now, with no check that it is the form an earlier
read observed. An edit built from a `clos-describe` result should therefore go through
`lisp-edit-form` with that entry's `edit_guard` passed as `guard`, or its printed `[guard: ...]`
token passed as `guard_token` — that is the only path where a file or form changed since the
observation stops the write.

Concurrent cl-mcp calls: like `lisp-edit-form`, a patch holds one per-file lock from before it
reads the file until after it writes, so two patches to two different forms of one file both
land instead of the second silently dropping the first. That lock covers three parent-side tools
and no more — this one, `lisp-edit-form` and `fs-write-file`. A write made by the worker-side
tools (evaluation under `repl-eval`, and whatever `run-tests` and `load-system` write) takes no
lock and happens in a different process, and an external editor — and equally a second cl-mcp
server over the same checkout — is not coordinated; and, since there is no `guard` here, a change
made between your read and this patch is neither detected nor reported.

Output:
- `path`, `form_type`, `form_name`
- `would_change` (boolean): whether the file was modified
- `bytes`: size of the updated file content, in characters
- `delta` (integer, present only when `would_change` is true): change in the file's character
  count, including any CRs in the matched and written line endings
- `bracket_warning` (string, optional): set when the patched form reads but its
  delimiter scan stops at a `]` or `}` where `)` was expected (in standard
  syntax the bracket is part of a symbol, so a `)` typo survives silently); the
  patch is applied as asked, and the summary repeats the warning. Also present
  in dry-run output.
- `content`: human-readable summary string of the applied change

Dry-run output (when `dry_run` is true):
- `path`, `form_type`, `form_name`, and `bracket_warning` when there is one
- `would_change` (boolean): whether the operation would modify the file
- `operation`: always `"patch"`
- `original` (string): the matched form text before changes
- `preview` (string): modified form text after replacement
- `content`: human-readable summary with original and preview form text

## `clgrep-search`
Search Lisp files for a regular expression and report, for each hit, the top-level form it
sits in. Runs in the parent process and needs nothing loaded, so it is the first stop for
finding where something is defined or used; `code-find-references` then gives the resolved,
xref-backed answer once the system is loaded.

Search, delimiter diagnostics and patch checks share a standard-syntax scanner.
In `foo#|bar|` the bars escape part of a symbol. A block comment starts with
`#|` at a token boundary. Parentheses inside escaped symbols do not affect the
reported extent of a form.

Input:
- `pattern` (string, required): a CL-PPCRE regular expression, matched line by line. An empty
  or blank pattern is an error, as is one that does not compile.
- `path` (string, optional): the search root — a directory or a single file. Omitted, it is the
  project root. A relative path resolves against the project root. An absolute path can also
  name a dependency's source under the same rules as [`fs-read-file`](#fs-read-file).
- `recursive` (boolean, default `true`): descend into subdirectories.
- `case_insensitive` (boolean, default `false`).
- `form_types` (array of strings, optional): keep only hits whose top-level form has one of
  these heads, compared case-insensitively with any package prefix on the form's head dropped;
  give bare names (`"defun"`, `"defmethod"`, `"deftest"`; `"asdf:defsystem"` matches nothing). A head is recognized when it is one of the usual
  definers or starts with `def`; any other head whose second element is a symbol — FiveAM's
  `test`, `in-suite`, serapeum's `->` — is its type too (named by that symbol, with no
  signature), so `["test"]` keeps a FiveAM project's tests (#322). A hit inside a wrapper
  (`eval-when`, `progn`, `macrolet`, `let`, `locally`, `flet`, `labels`, ASDF's
  `with-upgradability`) is attributed to the definition directly inside it that holds the hit,
  so `["defclass"]` finds `(eval-when (...) (defclass ...))`. When several lists share a
  line, the start of the first regex match selects the list. Search sees both active
  and inactive feature branches. Hits inside an unterminated form
  bypass the filter.
- `limit` (positive integer, default `200`): cap on the line hits that pass `form_types`, counted
  **before** hits are grouped by form, so fewer entries than `limit` can come back.
- `include_form` (boolean, default `false`): attach each form's full text; a form longer than
  2000 characters is cut to the lines within five of the hit plus its first and last two lines,
  with `...` marking the gaps.
- `timeout_seconds` (positive number, default `15`): the timer starts after file
  discovery and read permission checks. Return the hits found before it expires.
  The search runs in the parent, and over stdio nothing else
  is answered meanwhile, so a pattern that backtracks without end — a nested repetition such
  as `(a*)*` against a long run of `a`s — is cut off rather than holding the server. The
  deadline is taken during a regex match, mid-line included, and only there: reading a file
  or listing a directory runs to its end, so nothing is cut out of a system call. Hits found
  before it are kept, those of the file it struck included.

The search reads regular `.lisp`, `.asd` and `.ros` files and skips FIFOs and devices.
It follows symbolic links to files and directories only when the resolved target is
under one of the readable roots, including this worker's loaded sources. The search
determines those roots once per request. It drops hits outside top-level forms,
such as comments between definitions.

Starting at the search root, each directory's `.gitignore` applies relative to that
directory. The search walks ordinary directories before following directory links.
If it reaches `src/` directly, rules inherited through a link such as `docs/src`
cannot hide files in `src/` or bring back excluded ones. For directories reached
only through links, the first link followed supplies the path for inherited rules.
For example, `link/hidden.lisp` applies when `link` is the only route to `real/`.

The search skips symlinked `.gitignore` files and ignore files outside the search
root. The last matching rule in the nearest applicable file wins. Patterns support
`*`, `?`, `**`, `[...]` and `[!...]` classes, `\` escapes, a leading or middle `/`
anchoring a pattern to its directory, a trailing `/` for directories only,
and `!` to include a path again. Patterns match whole components (`build` does not
skip `src/rebuild.lisp`). The search prunes excluded directories and skips `.git/`.
Passing an excluded directory as `path` starts the search there, outside the scope
of its ancestors' ignore rules.

Output:
- `content`: `N matches for "PATTERN"[ in PATH]:` (`1 match for` when there is one), then one
  line per form,
  `FILE:LINE [FORM-TYPE] SIGNATURE`, then any `NOTE` lines. A form with no signature (a test, a
  top-level call) shows its name and then `| ` and the line that matched.
- `matches` (array), one entry per (file, form), with:
  - `file` identifies the resolved target even when reached through a symbolic link.
    It is relative to the project root for files inside it and absolute for files
    outside it. Pass it straight to `lisp-read-file` (see
    [Paths cl-mcp prints](#paths-cl-mcp-prints))
  - `line`, `match`: the first hit; `match_lines`: every hit in the form, as `{line, match}`
  - `package`: from the last `in-package` above the hit, upper-cased (`"UNKNOWN"` if none)
  - `form-type`, `form-name` (either may be null), `signature` (`(name lambda-list)` for
    `defun`, `defmacro`, `defgeneric`, `defmethod` and `define-compiler-macro`;
    `(name superclasses)` for `defclass`; the bare name otherwise, `deftest` included, since
    neither Rove's nor Prove's takes a lambda list)
  - `form-start-line`, `form-end-line`, `form-start-byte`, `form-end-byte` (the last two are
    character offsets)
  - `form` (with `include_form`), `unterminated: true` (for a hit inside an unclosed form)
- `count` (entries), `limited` (the raw hit count reached `limit`), `timed_out` (the search
  was stopped by `timeout_seconds`; the text then ends with `Search stopped after N seconds`),
  and `notes` (array, when present).
- `skipped_paths` counts candidates that fail the read check, including those that
  disappear between enumeration and the check. A rejected directory counts once.
  Broken links filtered out during enumeration do not count. Each resolved file
  and directory is searched at most once, even through multiple symbolic links.
  Invalid UTF-8 is decoded with replacement characters so the rest stays searchable.

A file that does not parse is still searched: a form left open to the end of the file
swallows the rest of it, so each hit inside it gets an entry of its own, attributed to that
form, and one `NOTE: FILE does not parse: a form opened at line N is never closed.` per file
says which matches are affected and points at `lisp-check-parens`.

## `lisp-macroexpand`
Expand a macro call and show the resulting source. In file mode, the session's worker locates
and expands the form in one request using its loaded packages and readtables. With the worker
pool off, the server locates and expands the form in its own Lisp image.

Input — exactly one of two ways to name what to expand:
- **File mode**: `path`, `form_type` and `form_name`, addressed exactly as `lisp-edit-form`
  addresses a form (`form_name` may end in `[N]`, a 0-based index, to pick one of several
  matches; an ambiguous name lists the candidates with their `[N]`).
  - `sub_form` (string, optional): expand the calls to this macro **inside** the addressed form
    instead of the form itself — every call, up to 10 (`NOTE: N calls to X matched; showing
    the first 10.`).
    A bare name matches case-insensitively. An escaped name such as `|Mx|` matches
    the exact symbol name. The package prefix is ignored. Quoted data and `#'name`
    are not searched; the body of `#'(lambda ...)` is. A name in a binding position of
    `macrolet`, `symbol-macrolet`, `flet` or `labels` is skipped with a note, and a call below
    such a binding of the same name is expanded with the global definition but labelled as
    shadowed.
- **Code mode**: `code` (the source of one form). The optional `package` defaults to
  `CL-USER`.

Other inputs:
- `level` (`once` | `full` | `all`, default `once`): one `macroexpand-1` step; repeat until the
  head is not a macro (at most 100 steps); or walk the whole form with `macroexpand-all`,
  expanding nested macros too (at most 1000 expansions; `defun` itself stays in place).
- `package` (string): the package to read the form in and to expand it in. In file mode it
  defaults to the last `in-package` before the form, else the file's first, else `CL-USER`;
  in code mode to `CL-USER`. The expander runs with `*package*` bound to it, as
  `compile-file` runs it after the file's `in-package`, so a macro that interns at
  expansion time (`intern`, a `symbolicate`, `format-symbol` with `*package*`) makes the
  symbols the compiler makes.
- `readtable` (string): named-readtable designator. In file mode it defaults to the readtable
  selected by the preceding `in-readtable` declaration, if any. Load the system that defines
  the readtable in the image doing the expansion. The expander runs with `*readtable*` bound to it.
- `print_level` (integer, default `50`), `print_length` (integer, default `1000`): printing
  bounds; a value below 1 is treated as 1.
- `max_output_length` (integer, default `50000`): characters per expansion; longer output ends
  in `...(truncated)`.

`sub_form` cannot be combined with `readtable` or with `code`. An `in-readtable` declaration
that switches to the Common Lisp reader removes sub-form positions. A leading
`(in-readtable nil)` keeps those positions. Expansion uses a null lexical environment, so a
form inside `macrolet` or `symbol-macrolet` may expand differently than the compiler sees it.

Output:
- `content`: a header `lisp-macroexpand (level: L, package: P)` (plus any note), then one block
  per expansion, headed `[i] LABEL`. Code mode shows the macro's name for
  a macro call (also in `expansions[i].label`) and `form` otherwise. File
  mode uses `TYPE NAME (file line N)` for a whole
  form, `NAME (file line N)` for a `sub_form` match (with `[i/total]` when there are several). A block then says one of:
  - `expanded in N step(s)` (or `expanded (full code walk)`), followed by the expansion,
    printed lower-case and relative to the target package;
  - `STOPPED at the 100-step expansion limit`, when `full` ran out with a macro call still at
    the head;
  - `NOT EXPANDED: the head of this form has no macro definition …` — the macro is not defined
    in the worker (load its system first), never a silent no-op;
  - `ERROR: …` for that entry alone; the others are still expanded.
- `expansions` (array), each with `label`, `printed`, `expanded`, `steps`, `steps_capped`,
  `truncated` and `error`; plus `level`, `package`, `note` and `count`. `isError` is set when
  any entry failed.

A package that does not exist in the worker is answered with `Package X does not exist in this
image … Load the system that defines it with the 'load-system' tool, then retry.` — a response
with only `content` and `isError`, no `expansions`.

## `code-find`
Return definition location (path, line) for a symbol using SBCL `sb-introspect`.

Input:
- `symbol` (string, required): prefer package-qualified, e.g., `"cl-mcp:version"`
- `package` (string, optional) selects the package for an unqualified `symbol`. It defaults
  to the current package. An unknown package returns a tool error that names the package.

Lookup uses existing symbols. A typo leaves the package unchanged. Use `pkg:name` for an
exported symbol or `pkg::name` for an internal one. A qualified name supplies its own package.

Output:
- `path` (relative when inside project, absolute otherwise)
- `line` (integer or null if unknown): classes, conditions, structures and methods get one too,
  the line of the top-level form defining them
- `stale` (`true`, present only then): the file was written after the definition was compiled,
  so `line` comes from the text the image compiled and may point anywhere in the file as it is
  now; the text says so and names `load-system`

## `code-describe`
Return symbol metadata (name, type, arglist, documentation).

Input:
- `symbol` (string, required)
- `package` (string, optional) follows the same lookup rules as `code-find`, including the
  error for an unknown package on an unqualified name.

Output:
- `name` (string): the resolved symbol, as printed
- `type` (`function`, `generic-function`, `macro`, `variable`, `class`, `condition`, `structure`)
- `arglist` (string; for a class, its direct slot names)
- `documentation` (string|null)
- `path`, `line`: where it is defined; a class, condition or structure gets its line too
- `stale` (`true`, present only then): as for `code-find`; the `Defined at` line says so

The text ends with a pointer to `clos-describe` for a generic function (with its method count) or a class.

A symbol bound as none of these — a restart's name, or a name whose system is not loaded yet —
is answered as not found, the way `code-find` answers one: a result with `isError` and a
`content` text naming the symbol qualified (`Nothing to describe for PKG::NAME: …`), not a
JSON-RPC error. A qualified name whose package does not exist -- most often because its system
is not loaded yet -- is answered the same way by both tools, as `code-find-references` answers
it: `Package "PKG" not found (nothing was interned). Load the system that defines it with
load-system.`

## `code-find-references`
Find who calls or references a symbol — its callers, the exact call sites inside
them, and the tests involved — to judge what a change would affect. Combines SBCL
`sb-introspect` xref with a scan of the project's source.

Input:
- `symbol` (string, required): `pkg:name`, `pkg::name` or `name`; a single colon also finds internal symbols
- `package` (string, optional): package used when `symbol` is unqualified
- `project_only` (boolean, default `true`): limit xref results to the project's own files:
  under the project root and not left out by its `.gitignore` or `.git/`, the rule the source
  scan follows. A dependency qlot installs in the root's `.qlot/` is not the project's
- `limit` (integer, default `50`): most forms listed; `count` always gives the total

Output (the content text carries everything that matters for a decision):
- `symbol_status`: `found`, `not_found` or `package_not_found`; nothing is interned either way
- `resolved_symbol`, `symbol_kind` (`function`, `macro`, `generic-function`, `special-operator`, `variable`, `constant`, `unbound`), `lookup_package`, `lookup_name`
- `refs` (array): one element per top-level form, sorted by path and line
  - `path`, `line` (start of the form), `abs_path` (the file's truename), `type` (first of `types`), `types`
  - `caller`, `caller_symbol` (package-qualified; null for lambdas and for forms xref did not see)
  - `form_type`, `form_name`: also given for an `xref`-only form whose source never writes the name --
    a function or test that reaches the symbol only through a macro's expansion -- by reading the form
    that starts on its line (left null when no single form starts there); pass them straight to `lisp-edit-form` (`form_type` / `form_name`); for `lisp-read-file`'s `name_pattern`, a CL-PPCRE regex, regex-quote the name first (a `defmethod` name such as `area ((s integer))` does not match itself)
  - `origin`: `xref+source`; `xref` (the call exists only in a macro expansion, or the source was not scanned); `macro` (the form uses a project macro whose backquoted expansion names the symbol, so it may reach it -- see `via_macro`); `source` (a top-level use xref never records, code compiled while its file loads such as a FiveAM test's body, which xref keeps without a source location, or code not compiled since it was written; no note when every site is `quoted`, `template`, `method` or `definer-name`, which xref usually does not record -- `WHO-CALLS` does record a function passed by name such as `(mapcar 'name xs)`, but then the form is not source-only)
  - `call_sites` (array): `line`, `column`, `kind` (`call`, `macro`, `function`, `quoted`, `template`, `bind`, `set`, `method`, `definer-name`, `reference`), `context`, `shadowed_by`. A `definer-name` site is the bare first argument of a custom top-level `def...` form when its symbol has a loaded definition in another form, as with a contract declaration on an existing function. A `function` site is `#'name` or a quoted `'name` passed as the function to `funcall`, `apply` or `multiple-value-call`. A `set` site is a `setf`/`setq` place or the variable `incf`, `decf`, `pop`, `push` or `pushnew` changes. In the content text a site is `line[:column][ (kind)]: context`: the 1-based column appears only when sites of the form share a line (their context is then the same line of source), and the kind only when it differs from the form's `type`
  - `via_macro`: on an `origin` `macro` form (whose `type` is `via-macro`), the macro it uses; its `call_sites` are that macro's uses. Such forms are found from the source alone, by following each macro in `via_macros` to the forms using it, so they appear even where xref keeps no location -- a FiveAM test using the macro, say. Such a form only *may* reach the symbol, and its note says so: a template naming the symbol does not mean every expansion does (`(if flag `(target) `(other))`). Only an unshadowed use of the global macro that xref could not locate is listed: a quoted name or a `macrolet`'s local macro is not, and, for a function, generic function, macro or special variable that does not also name a class -- the kinds whose uses xref records -- a use xref located is left to the symbol's own xref, which says whether it reaches it. For other kinds (a class name, a constant) xref cannot say, so a located use is listed as may reach too. In a file changed since it was loaded, where the macro's xref still holds an entry, xref and source no longer meet, so such forms are listed with `stale: true` and a note to reload; a form may then appear twice until `load-system` runs. (A file whose only uses are FiveAM test bodies leaves xref no entry, so its forms come from the current source and carry no stale flag.) One level is followed, for at most twenty macros; any past that are named in `notes`
  - `test`: `{name, framework}` when the form is a `deftest` (rove), `test`/`def-test` (fiveam) or `define-test` (parachute)
  - `stale`: the file changed after it was compiled. Its xref entries then name each caller's
    old position, which an insertion above moves onto a neighbour, so a named caller meets the
    form of its name (a method the `defmethod` with its qualifiers and specializers) or none; a
    lambda, `(setf f)` or macro function has no name and is met by position as before. When
    every entry of a file is stale (an edit not yet reloaded) each of its forms is stale; a
    stale entry beside fresh ones is a definition the last reload did not compile again, gone
    from the file, and is left out and named in `notes` (a fresh worker drops it). `note`: why a form lacks call sites or xref -- for a call no site
    shows, the project macros in `via_macros` that possibly made it -- or, on an `xref+source` form, which xref types (`call`, `set`, ...) no listed site shows -- say a call made by a macro expansion or through a function passed by name such as `(mapcar 'name xs)`; the sites are still listed with their own kind, and the form is not split. In the content text a note that several listed forms carry is written once under the list as `Note N: …`, and those forms' lines say `— note N`; the JSON `note` keeps it whole on every form
- `count`, `file_count`, `limit`, `truncated`
- `tests` (array): `name`, `path`, `line` of every test among the references, including a test that reaches the symbol only through a macro, and those `limit` left out of `refs`; `may_reach: true` on a test known only from a `via-macro` reference (the text adds `(may reach)` after its name)
- `via_macros` (array): the project macros whose backquoted expansion names the symbol (a `defmacro` holding a `template` site), package-qualified; `names_class`: whether the symbol also names a class
- `unresolved` (array): `path`, `package`, `count`, `tests` for matches in files whose package is not loaded
- `notes` (array), `xref_count`, `files_scanned`, `name_matches`, `scan_skipped`, `project_only`, `symbol`
- `files_unparsed`: files the source scan could not parse, so their call sites are missing from the count; the content text's headline says how many (`, N files not scanned (could not be parsed)`) and a note names up to three

Limits: matching is positional, not a code walker. A `flet`/`labels`/`macrolet` binding the same
name is flagged in `shadowed_by`; other lexical bindings are not. A custom definer's bare
name is reported only when the worker can place its loaded definitions outside that form.
A definition in the same file needs a reliable source position for this check. Sites after an
`in-readtable` switch are not found.
Only files `fs-read-file` may read are scanned (under the project root or a registered ASDF
system's source directory, symlinks resolved): a file the root reaches through a symlink leading
elsewhere is not read, and a note counts such files without naming them.

## `clos-describe`
Describe a CLOS class or generic function from the running image — the structure a source
search cannot see: a generic function's methods with their qualifiers, specializers and
source lines, and a class's superclasses, subclasses, precedence list, direct and effective
slots, default initargs and specialized methods.

Input:
- `symbol` (string, required): `pkg:name`, `pkg::name` or `name`; a single colon also finds internal symbols
- `package` (string, optional): package used when `symbol` is unqualified
- `limit` (integer, default `50`): most methods listed per generic function and per class; `method_count` always gives the total

Output (the content text carries everything that matters; names in it drop the symbol's own package and `COMMON-LISP:`):
- `symbol_status`: `found`, `not_found` or `package_not_found`; nothing is interned either way
- `resolved_symbol`, `symbol_kind`, `lookup_package`, `lookup_name`, `limit`, `notes`
- `generic_functions` (array, up to 2): the function `symbol` names and its `(setf symbol)` function, when generic
  - `name`, `lambda_list`, `documentation`, `method_combination` (`STANDARD`, `+ :MOST-SPECIFIC-FIRST`, ...)
  - `path`, `line`, `stale`, `identity`, `source_match`, `source_match_reason`, `form_type`, `form_name`, `edit_guard`, `note`: the `defgeneric`; `path` is null when no `defgeneric` created the generic function (a `defmethod` or a slot accessor did)
  - `method_count`, `truncated`, `methods`
- `class` (object or null):
  - `name`, `metaclass`, `documentation`, `finalized`, `path`, `line`, `stale`, `identity`, `source_match`, `source_match_reason`, `form_type`, `form_name`, `edit_guard`, `note`
  - `direct_superclasses`, `direct_subclasses`, `precedence_list` (null when a superclass is undefined), `undefined_superclasses`
  - `direct_slots`, `effective_slots` (null without a precedence list): `name`, `from` (effective slots: the most specific class defining it), `initargs`, `initform` (the code, never evaluated; null when there is none), `type`, `allocation` (`instance`, `class`), `readers`, `writers`, `documentation`
  - `default_initargs`: `initarg`, `form`, `from`
  - `method_count`, `truncated`, `methods`, `omitted_classes`: the methods specialized on the class and its superclasses, except superclasses in `COMMON-LISP` or an `SB-` package (the standard protocol), which `omitted_classes` names
- Method objects: `generic_function`, `qualifiers`, `specializers` (`PKG::CLASS`, `COMMON-LISP:T`, `(EQL :KEY)`), `kind` (`method`, `reader`, `writer`), `slot` (accessors), `via` (class methods: the class specialized), `path`, `line`, `stale`, `identity`, `source_match`, `source_match_reason`, `form_type`, `form_name`, `edit_unit`, `edit_guard`, `note`

**Observation vs. edit information.** Every definition's `path`/`line`/`stale`/`identity` come
straight from the running image — SBCL's own record of where each generic function, class or
method was compiled from, plus a structured `identity` (its name, qualifiers, specializers,
and — for accessors — class/slot/access, all as package+name pairs, never a display string).
That is *observation*: what the image believes about itself, always present when the image
records a source location at all, regardless of whether the source file still agrees.

`form_type` / `form_name` are *edit information*: they are handed out only once the source file
has been independently re-read and its form at that location confirmed to describe the very
same definition the image reported — and, further, only once `lisp-edit-form`'s own locator
resolves that `form_type`/`form_name` back to that exact form. Confirming the same definition's
*identity* is not the same as confirming the loaded code matches the source text byte for byte;
this tool does not attempt the latter. `source_match` names which of three states this
confirmation reached, and `source_match_reason` is an English sentence for the two states that
are not "matched" (null when it is):

- `matched`: the source form at the recorded location describes the same definition, and
  `lisp-edit-form` resolves `form_type`/`form_name` to that same form — the only state that
  carries `form_type`/`form_name` (and, for a container, `edit_unit`; see below) and an
  `edit_guard` (see "Edit guard" below). Every other state sends `form_type` and `form_name` as
  `null`, and omits `edit_unit` and `edit_guard` entirely, rather than a stale or unverifiable
  pair.
- `mismatched`: the source form there is a different definition (same generic function name but
  different specializers, a class of the same name but different superclass, and so on) — for
  example, a method whose `(eql :old)` specializer was edited to `(eql :new)` and reloaded:
  the old method survives in the image (redefinition never removes a differently-specialized
  method), so `clos-describe` reports it too, but that entry gets no edit information.
- `unverified`: not enough could be confirmed either way — an unsupported or unparseable form,
  a name or package that does not resolve in this image, an ambiguous match (more than one
  candidate at the line, or more than one of a `defgeneric`'s inline methods matching), a file
  that could not be read, or a file whose modification time is newer than what the image
  recorded (`stale`: true) — staleness never lets a would-be `matched` verdict stand, since the
  form the image last saw and the form on disk now may no longer be the same one; a stale entry is reported
  `unverified` with "file changed since load; reload for accurate results" whatever the verifier found at
  its line, which may now hold a different form.

When no form starts on the recorded line at all, `note` says why (the file changed since it was
loaded, or does not parse); that case is `unverified` too, with its own `source_match_reason`.
The content text mirrors this exactly: a `matched` entry's line ends with
`(form_type form_name)`, everything else ends with `[state: reason]` — the text never suggests
an edit the JSON does not back up.

**Specializer matching**, including `(eql ...)`, compares the *identity* the image reports
against the *unevaluated source text* at that location — never against a printed
representation, and never by evaluating the source form again. Supported `(eql ...)` values:
a keyword, an integer (including a bignum, carried as decimal text so it never becomes a
JSON float), a ratio, a character (case-sensitive), `t` and `nil` (tagged as a two-letter
string, `"T"` or `"NIL"`, so `nil`-the-value is never confused with a missing field), and a
symbol quoted with `'` or a confirmed `(quote ...)`. A variable reference, a function call, a
string, a list or array, an uninterned symbol, `#.`, a float or a complex number, or anything
whose printed form was truncated, is `unverified` — there is no way to confirm it without
evaluating source, which this tool never does. A quoted keyword, `t` or `nil` — `(eql ':ready)`,
`(eql 't)`, `(eql 'nil)` — is read through its quote first and then compared as the same datum as
the unquoted spelling, so it matches the method it names; when the quote cannot be confirmed as
`CL:QUOTE`, or the quoted token names a package this image does not have, the entry is
`unverified` rather than `mismatched`.

**Accessor matching.** A slot accessor is confirmed against the slot option that actually
defines it, `(setf name)` included. `:reader x` and `:writer x` each define the plain function
`x`; `:writer (setf x)` defines `(setf x)`; `:accessor x` defines both, a plain `x` reader and a
`(setf x)` writer. So `:accessor x` and `:writer x` are not interchangeable: a live `(setf x)`
writer whose slot option now reads `:writer x` is `mismatched`, not `matched`, and so is a live
plain `x` writer whose option now reads `:accessor x`. A `:reader` or `:accessor` written with
anything but a bare symbol is not valid Common Lisp; rather than guess what it meant, that option
confirms nothing, so an accessor that depends on it is `unverified` rather than `matched`. A
hand-written method that overrides a generated accessor — a `defmethod` replacing what a `:reader`
or `:accessor` option created — is confirmed against that `defmethod`, not against the class form:
on an ordinary class such a method is not reported as an accessor at all, and on a condition, whose
readers look the same to the image either way, the source form decides (when the class form and the
overriding `defmethod` both start on the same line and both match, the entry is `unverified` for
ambiguity rather than a guess between them).

**Container edit units.** A method identified as a `defgeneric`'s inline `(:method ...)` option,
or a class's slot accessor (`:reader`/`:writer`/`:accessor`), is not itself a top-level form —
editing it means editing the `defgeneric` or the `defclass`/`define-condition` that contains it.
When that applies, a `matched` method carries `edit_unit` (`"defgeneric"`, `"defclass"` or
`"define-condition"`) alongside a `form_type`/`form_name` that names the *container*, not the
method by itself; `lisp-edit-form` on that form_type/form_name replaces the whole container, so
edit it with that in mind rather than expecting a single method's text back.

**Edit guard.** A `matched` entry's `edit_guard` is the same object `lisp-edit-form`'s `guard`
argument accepts (see that tool's "Edit guard" section for the six checks it runs): `version`,
`path` (display only; verification runs on `abs_path`), `abs_path`, `file_digest`, `form_start`,
`form_end` and `form_digest` — all computed from the exact same read and CST span that produced
this entry's `form_type`/`form_name`, never a second, possibly different, read. Pass it straight
through as `guard` on the `lisp-edit-form` call `form_type`/`form_name` heads toward; recommended
for every edit built from a `clos-describe` result, not just when a race seems likely.

The `edit_guard` object is a sibling JSON field of the tool result, which a client that renders
only `content[].text` never sees. So the content text prints the same guard beside the matched
definition, after `form_type`/`form_name` and any `edit_unit`, as a compact one-line token:

```
AREA (RECTANGLE)  src/shapes.lisp:70 (defmethod area ((s rectangle)))  [guard: 1|md5:fee09e…|2193|2262|md5:9cbd88…|/abs/path/shapes.lisp]
```

The fields are `version|file_digest|form_start|form_end|form_digest|abs_path`, in that order.
`abs_path` is percent-encoded (`%`, `|`, `[`, `]` and every control character, including a
newline) and comes last, so the token is always one line, with exactly five separators and no
`]` before the one that closes `[guard: ...]`, however odd the path is — which is what makes
"copy the text between `[guard: ` and the next `]`" true rather than usually true.
`path` is left out; no check reads it. Copy the token verbatim into `lisp-edit-form`'s
`guard_token` — it is read back into the object above and checked identically. An entry that is
not `matched` prints no token, because it carries no `edit_guard` to print. Doing so
catches a change to the target form, or anywhere else in the file, made after this
`clos-describe` call returned, and catches reusing the same `edit_guard` for a second edit after
the first one already consumed it. Only cl-mcp's three parent-side write tools — `fs-write-file`,
`lisp-edit-form` and `lisp-patch-form` — are serialised against each other per file, so none of
them can land between `lisp-edit-form`'s own check and its write; the second one runs after the
first and sees the changed file. Nothing else is ordered: a write made by the worker-side tools
(evaluation under `repl-eval`, and whatever `run-tests` and `load-system` write) takes no lock and
happens in a different process, and neither a second cl-mcp server over the same checkout nor an
editor outside cl-mcp is coordinated. `edit_guard` remains a precondition, not a lock or an
access token. On a conflict, call `clos-describe` again for a fresh
`edit_guard` rather than retrying without one or falling back to a plain
`form_type`/`form_name` call against possibly-changed source. `edit_guard` is present
exactly when `form_type`/`form_name` carry values: an entry with no edit information (both of
them `null`) never carries one.

Order: a generic function's methods run `:around`, `:before`, primary, `:after` for the standard
method combination, project files before other files -- a project file being one under the
project root that its `.gitignore` does not leave out, so a dependency in `.qlot/` counts as
another file; a class's methods follow its precedence list, then the generic function's name.

Reads only: a class is never finalized — an unfinalized class's precedence list is computed and
its effective slots merged from the direct slots the standard way, with a note — no initform is
evaluated, and nothing is interned.

Cost: confirming a definition means reading and parsing the file it was compiled from, so one
call reads every distinct file its answer names — once each, whole — and its cost scales with
that number of files, not with the number of definitions. A file the CST reader cannot read
(a custom reader macro the server lacks) yields no candidates at all, so every entry
in it comes back `unverified` with no edit information, even when the definitions themselves are
untouched.

Limits: structure accessors are not MOP readers, so a `defstruct` slot lists none, and every
structure slot shows an initform (`NIL` when none was written). A metaclass that customizes
`compute-slots` may finalize with other effective slots than an unfinalized class shows. Lines come
from SBCL's record of each file's top-level forms, or from reading the file once that record has
been garbage collected with the file's code; a file using a custom reader macro whose record is
gone gets no line, and without the record `stale` is not known.

Use `inspect-object` for one instance's slot values, `code-describe` for a plain function, macro or
variable, and `code-find-references` for who calls a generic function.

## `clhs-lookup`

Enable the `clhs` group or start `cl-mcp/compat` to use this tool.
Look up a symbol or section in the Common Lisp HyperSpec (ANSI standard documentation).

Input:
- `query` (string, required): one of
  - a symbol name (`"loop"`, `"handler-case"`); a `cl:` prefix, a leading quote and missing
    earmuffs (`"print-pretty"`) are accepted
  - a section number (`"22.3"`, `"3.1.2"`), or one in appendix A (`"A"`, `"A.1.3"`)
  - one entry of a name that has several (`"list (system class)"`)
  - a FORMAT directive (`"~A"`, `"~{"`) or a LOOP keyword (`"maximize"`), which returns the
    section that describes it; a keyword that is also a standard symbol, such as `count`,
    returns the symbol's page, and `":count"` the keyword's section
- `include_content` (boolean, default `true`): include extracted text content from local HyperSpec
- `brief` (boolean, default `false`): stop before the `Description:` heading, so only Syntax
  and Arguments come back; a page with no such heading (a section page) is cut to 1500
  characters
- `offset` (integer, default 0): character of the page text to start from; ignored with `brief`.
  0 is the same as leaving it out: a glossary entry still starts at its term

Output:
- `symbol` or `section`: the query identifier (depends on query type)
- `entry`, `other_entries`: for a name with several entries (`list`, `setf`, `error`), the kind
  of the entry returned and the queries that select the others. Without a kind in the query,
  the operator's page comes first
- `url`: HyperSpec URL (`file://` for local, `http://` for a symbol not installed locally)
- `source`: `"local"` or `"remote"`
- `content`: the extracted text, at most 8000 characters of the page, as the MCP `content` text
  (when `include_content` is true and source is local; a remote result has none). A page with
  more text ends with a `[Showing characters …]` line that gives the offset to read on from and
  the offsets of later parts, such as `Examples`
- `next_offset`: that offset, present only when text is left

The text for `format` opens with a table of the FORMAT directives, one row each with the section
that describes it (`~{ 22.3.7.4 Iteration`), because the page itself names only section 22.3. A
lookup that reads on from an `offset` leaves the table out.

Errors: a query that names nothing is `No HyperSpec entry found for '…'`, followed by similar
names and by sections whose titles hold the same words; a section missing from the local
HyperSpec is `Section X not found in local HyperSpec index`, followed by the nearest existing
section and its subsections — sections have no remote fallback.

The tool auto-detects a section number: digits and dots only, starting with a digit or with the
appendix's `A`.

Example requests:
```json
{"method":"tools/call","params":{"name":"clhs-lookup","arguments":{"query":"loop"}}}
{"method":"tools/call","params":{"name":"clhs-lookup","arguments":{"query":"22.3"}}}
{"method":"tools/call","params":{"name":"clhs-lookup","arguments":{"query":"define-method-combination","offset":14601}}}
```

Notes:
- If the HyperSpec is not installed locally, the tool attempts auto-installation via `(clhs:install-clhs-use-local)`
- Section numbers map to filenames: `22.3` → `22_c.htm`, `22.3.1` → `22_ca.htm` (a=1, b=2, c=3, etc.)

## `run-tests`
Run tests for one or more systems and get counts and failure details.

### Run several test systems

After an edit that affects several suites, pass their names together.

```json
{"systems":["my-project/tests/parser","my-project/tests/printer"],"timeout_seconds":60}
```

The runner prepares and reloads the targets together, then runs the systems
in order in one image. It shares ASDF's completed load actions, so common
dependencies need only load once. Changes made by one suite can affect the
next. A test included in two targets can run twice. Without a `framework`
override, each system chooses its own framework.

Pass 1 to 128 distinct nonblank names, at most 65,536 characters in total.
Omit `system`, `test` and `tests`. Use a single `system` for `clean=true` or
`discover_only=true`.

- `results` has one row per requested system, in order. Each row includes
  `system`, `verdict`, counts and `summary`. Check `failed_tests` for failure
  details. A large row keeps its verdict and counts, with `report_object_id`
  for `inspect-object`. When the text shortens a diagnostic, the system's
  header gives this ID so text-only clients can retrieve the missing failures.
  In a large batch the runner also uses one such ID
  per system for the raw test result to keep the inspection cache from
  evicting earlier failures while building the reply.
  Rows in `structuredContent` keep `failed_tests`, omit `passed_tests` and
  keep the last 4,000 characters each of `stdout` and `stderr`.
- The overall `verdict` is `pass` only when every system reports `pass`.
  Otherwise it is `fail`, or `timeout` if the batch hit its deadline. A missing
  system, a failed load or a suite that ran no tests cannot pass the batch.
  `passed`, `failed` and `pending` sum the row counts. The overall `duration_ms`
  includes loading.
- One `timeout_seconds` budget (default 300) covers preparation, loading and
  all runs. Completed reports survive a timeout. The active system reports
  `timeout` and other unfinished systems report `not-run`. Check the timeout
  row for advice about replacing a worker that could not stop the run.
  If the run thread exits without a result, the active system reports
  `fail` or `load-failed` and the remaining systems report `not-run`.

The sections below describe single-system calls.

### Check the saved source

After deleting or renaming a function, a normal run can pass because the old
definition still answers in the REPL. To check saved source in a fresh
cl-mcp worker, set `clean` to `true`.

```json
{"system":"my-project/tests","clean":true}
```

This starts an unbound worker, runs the same test selection or discovery,
and discards it. The session keeps its definitions, debugger state and object
IDs. The worker skips the session init hook. It starts with the ordinary
cl-mcp worker runtime, then directs ASDF compilation for the test run,
including dependencies outside the project, to its own empty cache.
It does not inherit in-memory source registry changes. Check `resolved_asd`.
Tests still have access to the filesystem and external services.

The server allows one check at a time. With pooling enabled it needs a worker
slot and counts towards `CL_MCP_MAX_POOL_SIZE`. A concurrent check or a full
pool returns `execution_status="not-executed"`. The test timeout starts after
worker startup.
Cancelling a running check or deleting its HTTP session stops the
disposable worker. The result keeps
the normal verdict, counts and bounded failure index. Inspection IDs described
below are available only on normal runs because the disposable worker exits.

The report adds the following fields.

- `clean` is true. `load_warning_count` counts load warnings other than
  redefinitions. `load_warnings` shows the last 20 messages of up to 1,000
  characters each, including late warnings about undefined functions.
  These fields remain available if the tests time out after loading.
  They are omitted if the loader is still active at the deadline.
- `image_drift.status` is `"compared"` when a comparison was possible.
  `packages_checked` counts packages whose recorded defining file belongs
  to the registered ASDF project in the live image. When `repl-eval` has
  replaced a package's source record, the saved project must define the
  package for it to be included. `functions`, `macros`,
  `methods`, `exports` and `uses` list names or signatures present there
  and missing immediately after loading the saved system, before tests run.
  This covers functions and generics named in those packages and methods
  specialized on their classes, even on external generics such as
  `cl:print-object`. A method with both name and classes outside the
  project, changes to function bodies and variable values are outside
  this comparison.
- `image_drift.systems` lists loaded systems outside the test system's
  declared dependency closure, excluding the worker's startup systems and
  the Rove reporter loaded by the test runner. With the worker pool off,
  the server's dependencies are excluded too. These systems can satisfy
  an undeclared dependency even in the fresh worker, so a passing run
  cannot guarantee a complete `:depends-on` list.
  These are candidates to review. A system loaded for unrelated work can
  appear here. Each list shows at most 20 entries of up to 500 characters,
  with `<field>_omitted` counting further entries.
- `image_drift.status` is `"unavailable"` with a `reason` when the live
  inventory is unavailable, the two ASDF definitions differ or the load
  did not finish. A failed comparison does not change the test verdict.

### Discover tests before selecting them

Set `discover_only` to `true` to list individual tests that Rove or FiveAM can
select. Start with the ASDF test system. The runner reloads it as usual, so
top-level forms in the system still run. Discovery itself calls no test bodies,
fixtures or ASDF test operation.

```json
{"system":"my-project/tests","discover_only":true}
```

A successful discovery has `verdict` set to `"discovered"`. It reports the
`system`, `framework`, ASDF source, total `discovered` count and a sorted `tests`
array. It makes no pass or failure claim. Only tests with a source in the system
or its dependencies qualify. FiveAM suites are omitted, as are tests whose
dependencies fail the selection checks. An empty list means no selectable
tests were found. An unknown system gives the usual `load-failed` report.
Prove and the ASDF fallback have no selectable test registry and give
`unresolved`. Combining discovery with `test` or `tests` also gives `unresolved`.
If a Rove suite defines a test on another package's symbol and the only
available name would select a different body, discovery returns `unresolved`.
Import the symbol into the suite package or give the test a local name.

Pass a name from `tests` unchanged in a second call. The selector accepts
`package::name`, `package:exported-name` and `:keyword`. Vertical bars preserve
case, spaces and colons. For example, run one test and then a pair of tests
with the following calls.

```json
{"system":"my-project/tests","test":"MY-PROJECT/TESTS::ADD"}
```

```json
{"system":"my-project/tests","tests":["MY-PROJECT/TESTS::ADD","MY-PROJECT/TESTS::|Read input|"]}
```

The tool shows up to 200 complete names using at most 32,768 characters of
name text. If more remain, `tests_omitted` gives their count. Use
`inspect-object` with `id` set to `tests_object_id` and `offset` set to the
number of names already seen to continue through the full vector.
Each selection reloads its system and checks the names again.

### Run tests

After loading the target, the report includes the same `resolved_asd` and `asd_location`
fields as `load-system`. They describe only the requested test system. The summary
flags an external target without listing its dependencies.

Clients using MCP 2025-06-18 or later receive the report in `structuredContent`, together with
`summary`, the text summary itself: some clients (Claude Code among them) show `structuredContent`
in place of `content`, and the summary's headline and advice exist nowhere else. For the same
reason `structuredContent` leaves out `debug_output`, which `summary` holds verbatim, and keeps only
the last 4000 characters of `stdout` and `stderr`, headed by a line counting what was left out;
the result's top-level fields keep the whole capture. That capture is itself bounded at 50000
characters, its head, so for a longer run the 4000 end at the truncation note, not at the
runner's last line (a `⚠ RAN, RESULT UNKNOWN` summary shows the stdout tail from the true end).
`structuredContent` also leaves out `failed_tests`, whatever the verdict, and `passed_tests`, a
name per passing test, which the count in `passed` stands for. `failures_index` stands for
`failed_tests`. A `LOAD FAILED`, `UNRESOLVED` or `TIMEOUT` report has no index and appears in
`summary` with the ends of long reasons preserved. The report stays bounded by count (a
test name in the index is cut like any field), and each failure is still reachable whole through
its object-id.
All supported versions receive a text summary in `content` and the individual report fields
at the top level of the tool result.

The verdict and counts reflect the complete run. Both the text and the structured report
show up to 20 entries each for `skipped_tests`, `empty_tests`, `plan_mismatches`,
`unreached_tests`, `suites_outside_root`, `warning_records` and `available_tests`
(registered names on a failed lookup). Long fields
keep their first and last 250 characters, or 500 each for warning messages, with a marker
when that shortens the text. A skipped test shows up to five reasons and counts the rest in
`reasons_omitted`. When a list or an entry is shortened, the report adds
`<field>_omitted` (the number of entries left out, possibly zero) and
`<field>_object_id` for the complete list. For example, if 75 tests were missed,
`unreached_tests` shows the first 20, `unreached_tests_omitted` is 55, and
`inspect-object` can read all 75 using `unreached_tests_object_id`.

Input:
- `system` (string, required): ASDF system name to test (e.g., `"my-project/tests"`). A system ASDF does not know yet is looked for under the project root, as `load-system` does; a name found nowhere is reported as such, not as a broken worker. The system and its direct `<system>/...` dependencies are cleared and their `.asd` read again, so every system defined there that the test system reaches is loaded again; any other file of a package-inferred system, or of a system defined in another `.asd`, is loaded again only when its FASL is stale, so a definition made in `repl-eval` there stays for the run. A file of its tree written in the same second as its fasl has the fasl deleted first, so an edit made right after a compile is what runs (ASDF's timestamps have one-second resolution). Rove keeps every test and hook (`setup`, `teardown`, `defhook`) it has loaded, so before that load the ones made by the files it is about to load again (as ASDF's plan for it names them) are dropped, and the load makes again what those files still hold: a `deftest` deleted from one of them no longer runs, and a file the load leaves alone -- one another system shares, or one sharing a package with a reloaded file -- keeps all its tests. The runner records each test's ASDF component by suite. For hooks and tests without that record, it uses the file in SBCL's function name. If no file is available, as can happen under `repl-eval`, it drops the entry only when a reloaded file defines its package.
- `framework` (string, optional): Force a specific framework (`"rove"`, `"fiveam"`, `"prove"`, `"asdf"`, or `"auto"` for auto-detect). Auto-detection reads the test system's own `:depends-on`: a framework the system declares directly wins, then one reached transitively, and only for a system ASDF has not registered does it fall back to guessing from the loaded packages. Detection never loads anything.
- `test` (string, optional): Run only a specific test by fully qualified name (e.g., `"my-package::my-test-name"`)
- `clean` (boolean, default `false`) checks saved source in a disposable worker.
- `discover_only` (boolean, default `false`) lists selectable tests for Rove or FiveAM.
- `tests` (array of strings, optional): Run only the listed fully qualified tests
  Rove and FiveAM resolve selections against the requested ASDF system and its dependencies.
  A foreign test or one whose source cannot be verified makes the entire selection
  `unresolved` before any selected test runs. A whole FiveAM run ignores matching
  suites from unrelated systems and reports `unresolved` if no local match remains.
  An implicit suite created by `in-suite*` without a recorded source needs a local
  test to establish ownership. FiveAM checks every live child and possible branch
  of test dependencies before running the suite. A child name left behind by a
  deleted test is ignored once FiveAM has removed its registration.
- `timeout_seconds` (positive number, default `300`) limits the run. On timeout the result is
  then `framework: "timeout"` with `failed: 1` and a `TIMEOUT` entry in `failed_tests`; when the
  run's thread could not be stopped, its reason says to get a fresh worker with
  `pool-kill-worker` before retrying

Output:
- `verdict` (string): the summary's headline as a value -- `pass`, `fail`, `load-failed`,
  `unresolved`, `timeout`, `no-tests-ran`, `result-unknown`, `all-skipped`, or `pass-incomplete`
  (tests missed, suites outside the root suite, or a Prove plan mismatch).
  Check the verdict first. A `pass` can still include skips or bodies with no assertions.
  Both `no-tests-ran` and `result-unknown` give zero passed and zero failed.
- `summary` (string, `structuredContent` only): the text summary, as in `content`; it holds
  `debug_output`, which `structuredContent` therefore leaves out
- `passed` and `failed` count tests for Rove and FiveAM, both for a whole system and for
  a `test` or `tests` selection. A body that returns normally with no assertions or skips
  passes and appears in `empty_tests`. An error before the first check fails the test.
  Prove counts leaf assertions and records a file error as a separate failure.
- `pending` counts tests whose only results were skips, or skipped leaf assertions in Prove.
- `test_bodies_entered` counts outer test bodies. Rove's nested `testing` blocks belong
  to their enclosing test. FiveAM counts dependencies it enters, excluding tests blocked
  by dependencies and separate runs launched from a test. Prove has no named body count.
- `assertions_observed` counts passing and failing checks. A skip or an error escaping the
  body before a check contributes zero. `empty_test_count` and `empty_tests` identify
  bodies that completed without a check, error or skip, with names like `PKG::GUARDED`.
- `skips_observed` counts skip results, including FiveAM dependency skips. `partial_skips`
  counts tests (Prove files) with both checks and skips. `skipped_tests` gives
  `test_name`, qualified `test_id` for named tests, `status` (`pending`, `passed` or
  `failed`), `reasons` and `partial` set to true for a partial skip. A failed check
  still fails the test. A passing check followed by a skip passes with the skip recorded.
- `plan_mismatch_count` counts numeric Prove plans that differ from the number of
  top-level checks. Each entry in `plan_mismatches` gives `file`, `planned` and
  `observed`. Each top-level `plan` starts a new section, even without `finalize`.
  One file can therefore appear more than once. Checks, failures and skips from
  all sections contribute to the file's totals. A `subtest` and a skip each count
  once per top-level result. Diagnostic comments do not count. `(plan nil)` and
  an unspecified plan impose no constraint. `(plan 0)` requires zero checks.
- `unreached_tests` (array, Rove or FiveAM whole-system run, present when any) lists
  loaded tests the run missed. An otherwise passing run reports `pass-incomplete`.
  For a package-inferred Rove system such as `app/tests`, the check covers test
  packages below `app/tests/` in the ASDF dependency graph. Names use
  `PACKAGE::TEST`. An indirect import can load a sibling suite without making
  Rove run it. List each suite directly in the test system's `:depends-on`.
  The diagnostic does not run extra suites or flag helper packages with no tests.

  For FiveAM, this field lists tests defined in the
  system's packages that the run did not reach: held by no suite that ran, and neither
  started nor skipped by FiveAM during the run, a run nested in a test included (a test run
  only as another's `:depends-on` counts, the unneeded alternative of a satisfied `(or a b)`
  does not). Two causes: a file declaring its suite `:in` the root suite that loaded before
  the root's file on a warm worker, so its suite hangs from an earlier load of the root; or a
  test in no suite (`:suite nil`) that no test that ran depends on. The summary says `⚠ PASS,
  BUT N TESTS DID NOT RUN`, names them, and gives the fix for each cause. A test deleted from
  its file is not counted: before reloading, run-tests drops from FiveAM the tests made by the
  files the reload loads again, so one no longer in its file is gone. A test made by any other
  file stays, even in a package a reloaded file shares: a dependency's would not come back (the
  tests of a test file since deleted are not counted either). A test defined or compiled
  through `repl-eval`, which names no file, goes when a reloaded file defines its package, also
  when `test`/`tests` names it (a file you `load` from `repl-eval` counts as `repl-eval`'s):
  put it in its file first. It stays when a dependency the run
  does not reload defines that package too, since it may be that dependency's; a test deleted
  from a reloaded file there then stays as well -- not run, or, when its suite is the
  dependency's, still run -- until a fresh worker (`pool-kill-worker`)
- `suites_outside_root` (array, FiveAM, present when any): suites of the run other than the root
  suite, the one named after the primary system, that the root suite's tree does not hold (a
  suite nested with `:in` since an earlier load is not one). run-tests runs them, but a test-op
  that runs the root suite (the scaffold's does) skips them; the summary says `⚠ PASS, BUT N
  SUITES ARE OUTSIDE THE ROOT SUITE`, how to nest them with `:in`, and, for one that already
  says `:in` the root, the `:import-from` that makes its file load after the root's
- `warning_records` (array, `✗ LOAD FAILED` only, present when any): the full warnings ASDF
  refused a file the load compiled for (a dependency's file too), as the objects of load-system's `warning_records` (see
  there), each with `fails_compile` true. The summary lists them with their places under
  `Warnings (N) -- ASDF refuses a file that compiles with a WARNING:`, and its hint says to
  fix the file and run again, as it does for a file that did not compile for an error alone;
  only when every one of them is package variance does it send you to `pool-kill-worker`,
  since then the file is right and the worker's image is stale. A load failure's reason
  names the file that was compiling or loading when the error was signalled (`while
  compiling tests/item-test.lisp`), for an error such as FiveAM's `Unknown suite` that names
  none itself, and its compiler output holds neither redefinition notices nor a bare copy of
  a warning the compiler's own block already writes
- `framework` (string): Framework or outcome category used (`"rove"`, `"fiveam"`, `"prove"`, `"asdf"`, `"load-error"`, `"unresolved"`, or `"timeout"`)
- `counts_available` (boolean, ASDF fallback only): `false` — `asdf:test-system` reports no counts
- `success` (boolean|null, ASDF fallback only): `false` when `asdf:test-system` signalled; `null` when it
  returned normally, which says nothing about whether the tests passed
- `duration_ms` (integer): Execution time in milliseconds. For an aggregate Rove system this
  includes its test sub-systems. Their output contributes to the same bounded streams.
- `stdout` / `stderr` (string, present when non-empty): the run's captured output. JSON only:
  the summary text does not show them, and `structuredContent` carries only the last 4000
  characters of each
- `debug_output` (string, present when non-empty): what the tests wrote to
  `cl-mcp/src/test-runner-core:*test-debug-output*`; shown in the summary text too

An absent observation count means unknown. For example, the ASDF fallback supplies
none, and a FiveAM version without a usable body recorder omits both body and empty
test counts. A measured zero is the integer `0`. A strict client that requires checks
in every named test can require `verdict` equal to `pass`, a positive
`assertions_observed`, and both `empty_test_count` and `skips_observed` present and zero.

The summary begins with the verdict. An otherwise passing run with missing tests,
suites outside the root or a Prove plan mismatch begins with `⚠ PASS, BUT`.
A mismatch also appears under `Prove plan mismatches` if another verdict takes
precedence. `⚠ ALL SKIPPED` means every test only skipped. `⚠ NO TESTS RAN`
means the framework reported no tests. The ASDF fallback gives
`⚠ RAN, RESULT UNKNOWN` when `asdf:test-system` returns normally. Look at the
tail of the runner's output under the headline for its verdict.

Prove is supported for prove-asdf test systems (`:defsystem-depends-on ("prove-asdf")` and `(:test-file ...)` components): each test file is run and every assertion counted, a `subtest`'s one by one, with a failure detail per failed assertion (`description`, the tested `form`, `values` got and expected, `reason`). A prove system that runs its tests some other way falls back to ASDF. `test`/`tests` selection is not supported for prove.

The text's `Failures:` list, and the index that comes with it, are bounded, so a run where dozens of tests fail at once (a broken shared fixture, a renamed function) does not grow what an agent reads with every failure. A failure is one failed assertion, so one test can account for several. The fields cl-mcp prints itself are printed with the printer fixed, not with whatever the worker holds: no `*print-length*` or `*print-lines*`, base 10, upper case, and the default right margin. `Form:` and `Got:` keep the worker's `*print-pretty*`; a condition reason and `In:` are printed without it. Those fields are `Form:`, `Got:`, a reason that is a condition, and `In:`. A circular value in them is printed with `#1=`/`#1#` labels instead of without end. They are printed so as not to run a test's thread out of stack, which twice in one process ends the worker:
- **Depth:** nesting is printed to 500 levels, and a value cl-mcp finds nested deeper says `… [nested deeper than 500 levels, cut there]`. A cut cl-mcp cannot see, inside a condition's report or an object that prints its own slots, shows the printer's `#` alone. A cyclic value, or one nested that deep, is printed without `*print-pretty*`.
- **Printers that recurse:** a value whose own `print-object` recurses through its slots stops with `… [printing stopped: nested too deeply to print]`.
- **Printers that signal:** a value whose `print-object` signals an error (one reading an unbound slot, say) keeps the text printed before it (printed again without `*print-pretty*`, whose buffer the error loses; a cyclic value keeps none) and says `… [printing stopped: UNBOUND-SLOT signalled]`, naming the condition; the run's other results are unaffected (#418).
- **Conditions:** a condition in `Form:` or `Got:` whose data nest that deep is named rather than printed.

A few contrived values still get past these guards, such as a printer recursing inside SBCL's circle detection; see #415.

A field stops at 1,000,000 characters, saying `… [printing stopped at 1000000 characters]`. Rove is run with its `none` reporter, so it builds no summary of its own to print every failing value in (#418).

Rove renders failure descriptions on demand. FiveAM formats assertion failures
and errors that escape a test body. Prove formats reports as it runs the file.
For these diagnostics, `run-tests` binds `*print-circle*` to true and
`*print-length*` to nil, so circular values use `#1=` and `#1#` labels and a short
REPL length limit does not cut the reason.

Test bodies keep their own printer settings, including when they print shared
structure or compare printed output. FiveAM expands the message formatting in
`skip` and `pass` into the test body itself. Bind `*print-circle*` to true around
those forms if their format arguments may contain a cycle.

The first 10 failures include details. Fields over 1000 characters keep their
first and last 500 characters around `… [N of M chars cut; whole under its object-id] …`.
A shortened failure has an `[object-id: …]` for the full detail. The first 30 failing
tests are indexed in the order they first failed. Each index entry has an id for
the failure itself or, for multiple failures, a vector of all of them.

For Rove and FiveAM, the text uses a qualified name such as `PKG::DUP`. The index
groups failures by package and test name, even when two tests fail consecutively
or their assertions use the same helper file. Without a package, consecutive
failures of the same name stay together across files. A later occurrence of that
name starts a separate group if the recorded source files differ.

Under `N more failures without details, from:` the summary lists indexed tests with
additional failures and their ids. Tests past the index share a table under
`failures_index_rest.object_id`, keyed by qualified name when available. For
repeated bare names, later keys include the file. Use `inspect-object` to read
full entries. It shows 50 entries by default. Increase `max_elements` for a larger
table and keep `max_depth` low to avoid registering hundreds of children.
A run with at most 10 failures and no shortened fields prints no ids in the text.
Ids expire when the worker is replaced or the object falls out of its registry
(1000 objects shared with `repl-eval`). Run the tests again to refresh them.

The failure index and detailed failures use at most 41 objects (30 tests, the rest,
10 cut failures). The summary of a `LOAD FAILED` report allows 8,000 characters per
field. If a field needs shortening, it keeps the first 2,000 and the last 6,000
characters so the 4,000-character compiler output tail and recovery hint can fit
together. `UNRESOLVED` and `TIMEOUT` keep the first and last 2,000 characters.
A cut report has an object-id on its first failure.

The top-level `failed_tests` and `passed_tests` arrays have separate 65,536-character
budgets, charging for keys and structure before JSON escaping. Arrays that fit stay
intact. If `failed_tests` overflows, the tool shortens long fields across the array
and keeps as many entries as fit in their original order. Large `values` arrays show
up to five values and count the rest in `values_omitted`. Test names and source
locations stay intact unless a shortened entry still exceeds the entire budget.
Check `failed_tests_omitted` and `passed_tests_omitted` for the number of entries left
out. Use the failure ids above
or `passed_tests_object_id` to inspect the rest. If the report still risks exceeding
the worker line limit, the result keeps the verdict, counts and failure index without
source paths. Use `report_object_id` for the report before this last reduction.

- `failures_index` has an entry for each of the first 30 failing tests, with
  `test_name`, `failures`, `object_id` and, when known, `package`, `test_id` and
  `source`. A Rove source's `file` is relative to the project root for files inside
  it and absolute for other files. Pass that path to `lisp-read-file`. Relative
  names recorded by `repl-eval` remain relative. `failed_tests` and the full
  details under an id keep the original namestring, including any pathname
  escapes such as `a\[1].lisp` for `a[1].lisp`.
- `failures_index_rest` gives `failures`, `tests` and the `object_id` for the table
  of tests beyond the first 30.

- `failed_tests` (array, when failures exist): Detailed failure information including:
  - `test_name` keeps the original bare name.
  - `package` and `test_id` give the package and qualified name for a named test.
  - `description`: Rove — the assertion's description; FiveAM — the test's docstring
  - `form`: The failing assertion form. Rove and FiveAM print it as the test's own
    package reads it (a test's local is `H`, not `MY-APP/TESTS/FOO::H`); prove prints
    it from the runner's package. A Rove form that is `NIL` is `"NIL"`; an error that
    escaped a Rove test body has none (Rove records the placeholder `T` for it)
  - `values`: Evaluated values (Rove and prove), printed the same way as `form`
  - `reason`: Error message (string); for a condition, `CLASS: message`. For FiveAM this
    is the framework's own message with its blank lines removed, so one mismatch stays
    one short block
  - `signalled` (Rove, present when true): the failure is an error that escaped the test
    body; the summary prints its reason as `Error:`
  - `error_frame` (Rove, with `signalled`, when found): where it was signalled, the first
    frame that is neither the runner's nor the implementation's -- frames are judged by the
    package of the name they run, CL's, SBCL's, ASDF's and cl-mcp's passed over, and Rove's
    first one ends the search -- as
    `NAME`, `NAME (file)` or `NAME (file:line)`, the file relative to the project root;
    the summary prints it as `In:`. Since its 2026-12 release Rove records no file for a
    frame on SBCL, so there it is `NAME` alone
  - `source`: Source location, file and line (**Rove only** — FiveAM records no
    source location for a test, so locate a FiveAM failure by `test_name` and
    `description`)

Example requests:
```json
// Run all tests in a system
{"method":"tools/call","params":{"name":"run-tests","arguments":{"system":"cl-mcp/tests/clhs-test"}}}

// Run a single test
{"method":"tools/call","params":{"name":"run-tests","arguments":{"system":"cl-mcp/tests/clhs-test","test":"cl-mcp/tests/clhs-test::clhs-lookup-symbol-returns-hash-table"}}}

// Force FiveAM and run selected tests
{"method":"tools/call","params":{"name":"run-tests","arguments":{"system":"my-project/tests","framework":"fiveam","tests":["my-project/tests::one-test","my-project/tests::another-test"]}}}
```

Notes:
- **Auto-reloads the test system** before execution (see `system` above for what is loaded again). Files edited via `lisp-edit-form` are automatically picked up — no need to call `load-system` first.
- Auto-detects Rove, FiveAM or prove; anything else falls back to ASDF `test-system` for text capture
- A whole Rove run follows tests when a file moves within the system. Tests from a
  removed component no longer run merely because they share a package with current tests.
  A sibling system that still uses the component keeps its registrations.
  When two packages in separate files use the same symbol as a test name, a
  whole run executes each package's test body. The defining suite's package
  qualifies each `test_id`, including for imported symbols. Pass that ID to
  `test` or `tests` to select the corresponding body. Keep suites in separate
  files because Rove's file index can identify only one package per file.
- If the implementation and tests have separate primary names, such as `app` and
  `app-tests`, the runner also checks local dependencies for edits within the same
  second as compilation. It leaves external and vendored caches alone. To explicitly
  rebuild the implementation, call `load-system` with `system="app"` and
  `clear_fasls=true`, then call `run-tests` on `app-tests`.
- Rove and FiveAM resolve every `test`/`tests` name after the reload, before running any
  selected test. An unknown name returns `✗ UNRESOLVED` with a single `TEST-RESOLUTION`
  failure. Its reason names the missing target and lists up to 20 registered
  names in the requested package when available
- Test names must be fully qualified with package prefix (e.g., `"package::test-name"`)
- With the worker pool enabled, a worker crash is distinct from a test failure:
  it aborts the in-flight call, resets worker-local Lisp state, and is reported
  as a worker crash rather than as a test-result hash.

## `pool-status`
Return worker pool diagnostic information. No arguments required.

Output fields:
- `pool_running` (boolean): whether the pool health monitor is active
- `total_workers` (integer): workers currently tracked by the pool
- `bound_count` (integer): total minus standby, including a disposable
  `verifying` worker and any crashed worker awaiting removal
- `standby_count` (integer): idle workers available for assignment
- `max_pool_size` (integer): configured maximum worker count
- `warmup_target` (integer): target number of warm standby workers
- `workers` (array): per-worker details including `id`, `state` (the worker's state in lower
  case, normally `bound` or `standby`, or `verifying` for a saved-source check),
  `session` (string or null; longer ids are cut to 8
  characters plus `...`), `pid`, `tcp_port`, and `leaked_threads` (threads a deadline could
  not stop, as of that worker's last answer; the text shows it when non-zero)
- Bound workers also show `idle_seconds`, whole seconds since the last worker RPC
  answer or assignment, zero during an exchange. HTTP requests handled entirely
  by the parent can keep a session active without resetting this RPC age.
- With per-worker initialization, each assigned worker reports `init_state`
  (`initializing`, `running`, or `failed`) and `last_init_error` (an error message on failure).
  For a bound worker the text changes from `init=initializing` to `init=ready`
  when the hook finishes successfully. Waiting calls proceed automatically.
  Retry only a call that returned `not-executed` because its wait expired.
  Setup continues after that timeout. A failed hook ends the wait immediately.
  In JSON, check for both `state="bound"` and `init_state="running"`.
  A crashed worker can retain its last `init_state`. Its text still shows
  an initialization failure and its reason, but omits stale ready or
  in-progress labels.
- `init_owner_session` identifies the init hook's owner using the same eight-character prefix
  shown for workers. It is null when the hook has no owner. `init_owner_worker`,
  `init_disabled`, and `init_failures` report the worker ID, disabled state, and failure count.

When `pool_running` is false, `workers` is empty and the counts are 0.

Example request:
```json
{"jsonrpc":"2.0","id":4,"method":"tools/call",
 "params":{"name":"pool-status","arguments":{}}}
```

## `pool-kill-worker`
Kill the worker process bound to the current session. All Lisp state (loaded
systems, REPL definitions, packages) in the worker is lost. Use this when a
worker is stuck, has corrupted state, or you want a clean environment.

Each worker compiles project sources into its own FASL cache
(`~/.cache/cl-mcp/worker-fasls/<pid>-<token>/`, or under `$XDG_CACHE_HOME`).
The replacement builds from saved source, so it starts without FASLs that the
old worker compiled with definitions it held only in its image (#317).

Libraries outside the root and vendored sources in a `.qlot/` directory below
it use ASDF's configured output translations. A fresh worker can reuse the
FASLs a qlot shell build compiled for those dependencies. Both `clear_fasls`
and the same-second reload check preserve `.qlot/` dependency outputs for
the project being loaded. Other library directories enclosed by the root,
for example with `$HOME` as the root, can still be compiled into each worker's
cache.

A worker holds a lock on its cache for as long as it runs. The next worker to
start after it has ended removes the cache. The inline server
(`MCP_NO_WORKER_POOL=1`) uses ASDF's configured output translations.

Input:
- `reset` (boolean, default `false`): when `true`, immediately spawn a replacement
  worker after killing the current one; when `false`, defer spawning until the next
  tool call that needs a worker

Output fields:
- `killed` (boolean): whether a worker was actually killed. It is `false`, with the reason in
  the text, when the worker pool is disabled, the session cannot be identified, or no worker is
  bound to the session — or when a spawn still in progress was cancelled instead, which also
  sets `cancelled_spawn`
- `reset` (boolean) reports whether a replacement was spawned. Present when `killed` is true.
- `cancelled_spawn` (boolean|null): true if a pending spawn was cancelled instead of killing a live worker
- `isError` (boolean|null): true when the replacement could not start or its initialization failed
- `worker_id` and `init_state`: when the replacement is bound and its per-worker hook has failed,
  `reset` is true and these fields identify the worker and its `failed` state. Correct the setup
  and use `pool-kill-worker` to replace it.

In both modes, you must call `load-system` again to restore previously loaded systems.

The response also tells any earlier loss of the session's worker that had not
been told yet (see *When a session loses its worker*), so the next request is
not told it again. A request that was running on the killed worker is told
the worker "was stopped by pool-kill-worker", with `execution-unknown`.

Example requests:
```json
// Kill worker, let next tool call spawn a fresh one
{"method":"tools/call","params":{"name":"pool-kill-worker","arguments":{}}}

// Kill and immediately spawn a replacement
{"method":"tools/call","params":{"name":"pool-kill-worker","arguments":{"reset":true}}}
```

## `project-scaffold`

Enable the `scaffold` group or start `cl-mcp/compat` to use this tool.
Generate a minimal Common Lisp project skeleton under the project root. The
generated project uses `package-inferred-system` and ships with
`CLAUDE.md` and `AGENTS.md` instructions. Both use relative `@` includes for the
REPL development and Common Lisp guides. Each guide in the project root's `prompts/`
directory takes precedence. For each missing guide, the tool copies cl-mcp's bundled
version into the generated project's `prompts/` directory and includes the copy in the
file manifest. Its tests are written with Rove by default, or with
FiveAM when `framework` says so. On success, returns the list of created files and
a `next_steps` array with concrete REPL commands the agent can invoke to
register the project with ASDF and run its tests.

Input:
- `name` (string, required): project name in lisp-case. Must match `^[a-z][a-z0-9-]*$` and be 1–64 chars.
- `description` (string, optional): one-line description for `.asd` and `README.md`. No newlines. Defaults to `"A Common Lisp project scaffolded by cl-mcp."`.
- `author` (string, optional): `.asd` `:author`. No newlines. Defaults to `"Unknown"`.
- `license` (string, optional): `.asd` `:license`. No newlines. Defaults to `"MIT"`.
- `destination` (string, optional): parent directory under project root where `<name>/` is created. No absolute paths, no `..` traversal. Defaults to `"scaffolds"`.
- `framework` (string, optional): test framework the generated tests are written with — `"rove"` (default) or `"fiveam"`, matched case-insensitively. Any other name is rejected rather than silently falling back, so a typo cannot produce a Rove project labelled as something else.
- `overwrite` (boolean, optional): replace an unchanged scaffold generated by this
  server process. Defaults to `false`.

`description`, `author` and `license` are interpolated into Lisp string literals in the generated `.asd`, so double quotes and backslashes are rejected along with newlines.

Output fields (on success):
- `created` (boolean): always `true` on success
- `path` (string): directory path relative to project root (e.g. `"scaffolds/foo-lib/"`)
- `absolute_path` (string): fully qualified path
- `files` (array of strings): relative file paths written, in manifest order
- `framework` (string): the resolved test framework, `"rove"` or `"fiveam"`
- `next_steps` (array of strings): human-readable REPL commands to register the system with ASDF, load it, run its tests, and edit it via `lisp-edit-form`
- `warning` (string, optional): the path to the previous scaffold after an overwrite.
  Its system definition is normally saved with an `.asd.backup` suffix.
  If the original `.asd` remains, move the backup before loading the new system.
- `content`: `Scaffolded NAME at PATH (N files, FRAMEWORK tests)`, the absolute path, and the
  steps

The generated directory contains a signed `.cl-mcp-scaffold` manifest with the paths,
sizes, and SHA-256 digests of the generated files. The signature binds the manifest to
the scaffold's resolved destination and directory identity.

Output on failure (an ordinary result, not `isError`):
- `created` (boolean): `false`
- `error` (string): diagnostic message explaining which field was rejected
- `content`: the same message

Behavior:
- Runs inline in the parent process alongside other `fs-*` tools.
- Stages the new tree in a private `.cl-mcp-scaffold-<uuid>/` directory
  next to the destination, then renames it into place.
- `framework` drives the generated `.asd` `:depends-on` entry, its `test-op`
  hook and `tests/main-test.lisp`. A Rove project runs the test system once so
  that suites shared by multiple children run once. The generated `CLAUDE.md`
  shows how to register a second suite directly and verify a deliberate failure
  with both `run-tests` and `asdf:test-system`. A FiveAM project gets a root suite named
  after the primary system — `(def-suite :<name>)` — which is exactly the
  spelling `run-tests`' FiveAM suite matcher looks for, so `run-tests` finds
  and runs it with no further configuration; nest further suites under it with
  `:in :<name>`. `run-tests` detects the framework from the generated
  `:depends-on`, so no `framework` argument is needed there either.
- Fails if the target directory already exists and `overwrite` is false.
- With `overwrite: true`, the server checks the signature and verifies that
  every entry matches its manifest. Added, edited, missing, or linked entries
  cause a refusal that preserves the original directory. The server verifies the
  old tree again after moving it aside and before publishing the replacement.
  A successful overwrite keeps the old tree as a backup, including any writes
  that finish through files opened before the replacement.
- The signing key lives in the server process. Legacy markers, moved scaffolds,
  and scaffolds from an earlier server process are preserved. Use a new name
  or move the existing scaffold before generating at that location again.
- Does NOT load or register the generated `.asd`, and does not switch project
  root. Loading generated code in the parent process would escape worker
  isolation; `load-system` registers the system in the worker instead. The
  caller runs the returned `next_steps`.
- Generated scaffolds live under `<project-root>/scaffolds/<name>/` and are
  accessible to every cl-mcp tool (read, edit, grep, eval) without changing
  `project-root`.

Example request:
```json
{"jsonrpc":"2.0","id":5,"method":"tools/call",
 "params":{"name":"project-scaffold",
           "arguments":{"name":"demo-lib",
                        "description":"A scratch project for testing cl-mcp tools",
                        "author":"Satoshi Imai",
                        "license":"MIT"}}}
```

An example result when the project root supplies neither guide follows.

```json
{"result":{"created":true,
           "path":"scaffolds/demo-lib/",
           "files":["demo-lib.asd","CLAUDE.md","AGENTS.md","README.md",
                    ".gitignore","src/main.lisp","tests/main-test.lisp",
                    "prompts/repl-driven-development.md","prompts/common-lisp-expert.md"],
           "framework":"rove",
           "next_steps":["The generated system is not registered with ASDF yet; run load-system to register it in this session's worker (or (asdf:load-asd \"...\") via repl-eval)",
                         "To load: run load-system with {\"system\": \"demo-lib\"}",
                         "To test: run run-tests with {\"system\": \"demo-lib/tests\"}",
                         "To edit: use lisp-edit-form with paths under scaffolds/demo-lib/"]}}
```

## Server instructions

`initialize` returns an `instructions` string: the base guidance (set the project root first;
read and change Lisp source only with cl-mcp tools, never a shell command, script or
built-in Read/Edit, and `fs-write-file` only for a new file or one that no longer parses;
`load-system` after an edit; run code through `run-tests` and `repl-eval`
rather than a shell `ros`/`sbcl`; the worker pool) and, for each enabled tool group, that
group's guidance (for `cl-spec`: read or first write the contract, check with both
`spec-check` and `run-tests`, change a contract only when asked). It is built from the same
group setting as `tools/list`, so it never names a tool the client cannot see, and it is at
most 2,048 characters for any combination of groups — the length at which Claude Code
truncates it.

Clients read it once per connection. Clients differ in what they do with it: Claude Code,
Gemini CLI (trusted folders only), VS Code/Copilot, Goose, opencode and ChatGPT put it in
the model's context; Codex uses it as the description of the server's tools; Cline,
Continue and Zed ignore it. It is a summary; the full guides are in `prompts/`.

## Optional tool groups

Each built-in optional group ships as a separate ASDF system in this repository.
Loading `cl-mcp` in a fresh image leaves these providers unloaded. During MCP
initialization, the server loads the parent providers for its selected
groups, making their tools available through `tools/list` and `tools/call`. A managed
worker loads its provider on the first call to one of that provider's methods.

| Group | Parent system | Additional tools |
| --- | --- | --- |
| `scaffold` | `cl-mcp/ext/scaffold` | `project-scaffold` |
| `clhs` | `cl-mcp/ext/clhs` | `clhs-lookup` |
| `cl-spec` | `cl-mcp/ext/cl-spec` | `spec-list`, `spec-symbol`, `spec-describe`, `spec-check`, `spec-check-input`, `spec-check-batch` |
| `coalton` | `cl-mcp/ext/coalton/parent` | `coalton-list-instances` and Coalton source support |

ASDF loads the `scaffold` and `clhs` providers as dependencies of `cl-mcp/compat`.
Both profiles use the `cl-mcp` Lisp package. The counts below include the compatibility
profile's two default groups. Inline mode omits `repl-close`, `pool-kill-worker` and
`pool-status` from discovery. Enabling `cl-spec` adds six tools to either profile.

| Profile | Worker pool enabled | Inline mode |
| --- | ---: | ---: |
| `cl-mcp` | 22 | 19 |
| `cl-mcp/compat` | 24 | 21 |

Quicklisp installs Ironclad along with the compatibility profile when you run
`(ql:quickload "cl-mcp/compat")`. To install the standard server with scaffolding,
run `(ql:quickload '("cl-mcp" "cl-mcp/ext/scaffold"))` once in the server's Quicklisp
installation, then enable the `scaffold` group at startup. With plain ASDF, make Ironclad
and its dependencies available in the source registry before enabling scaffolding.

Existing Lisp code can still call `cl-mcp:clhs-lookup` and
`cl-mcp/src/project-scaffold:write-scaffold` directly. Each call loads its implementation
on demand and preserves the selected MCP tool groups.

Enable a group in the server's environment, which is how an MCP client
normally launches cl-mcp:

```json
{ "mcpServers": { "cl-mcp": {
    "command": "ros", "args": ["run", "--", "..."],
    "env": { "MCP_ENABLE_TOOL_GROUPS": "cl-spec" } } } }
```

Several groups are comma or space separated (`"cl-spec, scaffold"`). For embedded
use, every server entry point takes the same setting, with the same
startup precedence as `worker-pool`. Omit the argument to use the environment. An
explicit `:tool-groups nil` clears that selection. The compatibility profile still includes
its two default groups.

```lisp
(cl-mcp:run                      :transport :stdio :tool-groups (list :cl-spec))
(cl-mcp:start-http-server        :port 3000        :tool-groups (list :cl-spec))
(cl-mcp:serve-tcp                :port 4005        :tool-groups (list :cl-spec))
(cl-mcp:start-tcp-server-thread  :port 4005        :tool-groups (list :cl-spec))
(cl-mcp:ensure-tcp-server-thread :port 4005        :tool-groups (list :cl-spec))
```

Calling a known tool in a disabled group returns JSON-RPC error `-32601` with the
group name and how to enable it. Group selection is process-wide. Configure it before
clients connect so each client receives the matching instructions during initialization.

### Registering an extension

An installed Lisp system can register a group before the server starts. Give the
parent and worker systems to ASDF through the installation's normal source registry.
The declaration names the MCP tools and private worker methods each provides. Clients see
the spelling from the tool descriptor. MCP calls accept case, namespace and underscore
aliases, so `my-lookup`, `My_Lookup` and `ns/my-lookup` share one owner. A manifest can
adopt a tool already registered by its own group. Core tools and tools registered by
other groups retain their names and aliases.

```lisp
(asdf:load-system "cl-mcp/extensions")
(cl-mcp/extensions:register-extension
 :my-tools :tools '("my-lookup") :parent-system "my-tools/parent"
 :worker-methods '("worker/my-lookup") :worker-system "my-tools/worker")
```

The parent provider defines its tool with `cl-mcp/server:define-tool` or registers a
descriptor and handler with `cl-mcp/server:register-tool`. Supply `:group :my-tools` in
either form so reloading the provider directly preserves its ownership. It can publish guidance with
`cl-mcp/server:register-tool-group-instructions`. A tool that runs in either execution
mode uses `cl-mcp/server:with-proxy-dispatch`. The worker provider
calls `(cl-mcp/worker:register-worker-handler "worker/my-lookup" #'my-lookup)` when
loaded. Its handler accepts one JSON parameters object and returns the result payload.
A parent-only tool can omit both worker fields from its declaration. Enable the new
group with the same `MCP_ENABLE_TOOL_GROUPS` or `:tool-groups` setting as built-in groups.

Workers receive their method catalog at startup and load the declared provider on the
first authenticated call to its method. Configure declarations before starting the pool
so warm workers and their replacements receive the same catalog. Each tool or worker method has
one owner. An identical declaration can be loaded again. To change the declaration of an
active provider, start a fresh server. The wire tests use a complete example.
[Manifest](../tests/fixtures/extension-manifest.lisp) · [Parent](../tests/fixtures/extension-parent.lisp) · [Worker](../tests/fixtures/extension-worker.lisp)

### Group `coalton`

Enable `coalton` at server startup. To enable Coalton source support for a project,
add `.cl-mcp/coalton.json` to its project root.

```json
{
  "version": 1,
  "systems": ["my-app/src/main"],
  "additional_sources": ["src/draft.ct", "src/interop.lisp"]
}
```

Use `load-system` to register the listed systems in the current REPL. The source
tools then recognize their in-project ASDF `:ct-file` components. List individual
`.ct` and `.lisp` paths in `additional_sources` to include them before loading.
The isolated reader uses the server installation's Coalton library. The project
root and the REPL worker determine which registered sources are visible.

Use `clgrep-search` and `lisp-read-file` to find child definitions in a
`coalton-toplevel` form. Pass the returned form type and name to `lisp-edit-form`
or `lisp-patch-form`. For a guarded `lisp-edit-form` call, expand the Coalton
child with `name_pattern` and pass its printed `[guard: ...]` token as
`guard_token`, or pass the child's `edit_guard` object as `guard`. Each guard line
identifies the form type and name. In mixed files, qualify `form_type` as
`coalton:define` when a Common Lisp form has the same type and name. Each
patch batch targets one language. `code-find` and `code-find-references` accept
package-qualified Coalton names. Reference results cover direct calls recognized
by the source reader, including calls to functions explicitly imported from their
defining package by its primary name when the project index contains a unique
definition. `code-describe` can include a `coalton_type` observed in the current
worker on load. Its freshness is `stale` when that source has
changed and `unverified` when compiled-source identity cannot be checked.

With both `scaffold` and `coalton` enabled, call `project-scaffold` with
`language="coalton"` to generate a `:ct-file` system, its test system, and
the project profile. Set the generated directory as the project root and
use `load-system`, `repl-eval`, and `run-tests` for that project.

#### Testing Coalton

The standard job checks the generated files and project profile even with no
Coalton installed. Discovering a local checkout does not enable compilation.
The optional job runs the generated Rove and FiveAM projects and adds the
reader, edit, search and instance-query suites. On a pull request it runs only the
suites with Coalton tests (`CL_MCP_TEST_PART=coalton`); on `main` it runs every
suite with Coalton present, as the commands below do. When running suites individually,
load `coalton/library` in the image for `cl-mcp/tests/coalton-reader-test`.
The edit and search suites use a separate reader process.

To reproduce CI from the repository root with Roswell, Rove and SBCL 2.5.0,
run each block below in a shell of its own. CI divides the first block's suites
between two jobs (`CL_MCP_TEST_PART=pool` and `rest`). Each preflight prints the actual SBCL and
ASDF versions, the Coalton definition path and its Git revision when available.

```sh
set -eu
export CL_SOURCE_REGISTRY="(:source-registry (:directory \"$PWD/\") :inherit-configuration)"
unset CL_MCP_TEST_PART
export CL_MCP_TEST_TIER=full CL_MCP_TEST_COALTON=0
ros run --load scripts/coalton-preflight.lisp
ros run -e '(sb-ext:disable-debugger)' -e '(ql:quickload (list "cl-mcp" "fiveam"))' -q
rove cl-mcp.asd
```

For the optional job, point `COALTON_DIR` to a checkout of the pinned revision.
The preflight verifies the revision and loads the library in its own process,
so a dependency build failure is visible before any cl-mcp tests start.

```sh
set -eu
test -n "$COALTON_DIR"
export CL_MCP_COALTON_COMMIT=70d0788cf237664ab678a8fc5ddc96e0a6ecf2b6
export CL_SOURCE_REGISTRY="(:source-registry (:directory \"$PWD/\") (:tree \"$COALTON_DIR/\") :inherit-configuration)"
unset CL_MCP_TEST_PART
export CL_MCP_TEST_TIER=full CL_MCP_TEST_COALTON=1
ros run --load scripts/coalton-preflight.lisp
ros run -e '(sb-ext:disable-debugger)' -e '(ql:quickload (list "cl-mcp" "fiveam"))' -q
rove cl-mcp.asd
```

Use `force=false` on `load-system` for setup when the library may already
be loaded. The instance tests accept both `#[:A :B]` and the older
`(TUPLE :A :B)` rendering and require the `Eq` constraint on the second
variable. A separate worker exercises `force=true` after two non-forcing loads.
On the pinned revision clearing the system and loading it again hits the
`COALTON/EXPERIMENTAL/LOOPS` package lock. The test expects that specific
error. Recheck this expectation when changing the pin.

#### `coalton-list-instances`

List the registered instances of one type class in the current Coalton REPL.
Load `coalton/library` or your application with `load-system` in the same session
and `agent_id` before querying. The tool reads the loaded type environment,
including libraries and REPL definitions. The source profile is optional for this tool.

```json
{"class": "COALTON/CLASSES:Functor", "limit": 20, "offset": 0}
```

- `class` (required) is a package-qualified class name.
- `limit` is an integer from 1 to 100 and defaults to 20.
- `offset` is a non-negative integer and defaults to 0.

Each `instances` entry contains a `head` and a `constraints` array. Type variables
use the same names in a head and its constraints. The report includes `total_count`,
`limit`, `offset`, and `has_more`. For the next page, add `limit` to `offset`.
Pages follow the compiler's instance order for the current loaded environment.
The report is in `structuredContent` on MCP 2025-06-18 and later, and in the text
content as JSON on every revision.

`status` is `ok` for a registered class, including one with an empty instance list.
`class-not-found` means the loaded environment has no such class.
`coalton-not-loaded` means the selected REPL has yet to load Coalton.
`unsupported` means its Coalton version lacks the instance inspection API.

### Group `cl-spec`

Fetch the [cl-spec](https://github.com/masatoi/cl-spec) Spec, Property or
function spec registered about a symbol, read one in full, and run it for a
structured counterexample. cl-mcp does not depend on cl-spec: these tools
resolve it at call time and report `cl-spec-not-loaded` when it is absent, and
`unsupported` when the loaded revision lacks the API an operation needs.

A worker loads the cl-spec tool provider on its first call. The caller's time budget
includes waiting for another system to finish loading. If the provider cannot start the
requested operation in time, the tool reports `execution_status="not-executed"` and
`worker_reuse` in its usual result. `spec-check` lists an explicitly requested property
or function as `not-run` with reason `budget-exhausted`. If discovering checks would have
required the worker's registry, `selection_complete` is `false`. When the parent cannot
consult the worker, it reports `null` for `cl_spec_loaded` and `backend_available`.
Invalid arguments that can be diagnosed from the request, such as conflicting
targets or a malformed seed, still return `invalid-arguments`. When `worker_reuse` is
`"safe"`, callers can retry in the same session once loading finishes.

If the provider finishes loading after the execution budget expires, a registry read
reports that it did not start. A concrete check with valid input reports `not-run`.
Malformed input keeps its usual diagnostic, including `INVALID_OBJECT_ID` for an
invalid object handle. The worker can determine these errors without running project code.

With cl-spec's versioned Lisp API, `spec-describe` and completed per-result
`spec-check` records include `core_schema`. Its integer `schema_version` is
independent of the adapter's existing string `schema_version`. It carries
`record_kind`, `entity_kind`, `definition_digest`, `definition_digest_complete`,
`definition_digest_covers`, and `capabilities` (generation, shrinking,
instrumentation). An absent or unsupported core schema is `null`.
The digest covers declarations and registered spec/generator dependencies,
including whole-argument generators; it excludes target/helper implementations,
captured/external state and backend settings. Check results use metadata captured
by cl-spec before execution. Incomplete or unsupported versioned digests remain
unknown when compared. Only older cl-spec records without a schema version use
the legacy adapter digest. Capability `available` means generator/shrinker
construction is supported; it does not guarantee successful draws or reductions.

- `spec-list` — what is registered at all. The entry point when you do not yet
  know a name. Returns names,
  for each property its kind, tags, `(:about ...)` targets and docstring, and for
  each function spec its parameter names and whether it carries a `:returns` —
  not bodies.
  - `kind` (`specs` | `properties` | `function-specs` | `both`, default
    `both`), `package`, `tag`, `limit` (positive integer, default 200),
    `timeout_seconds` (positive whole seconds, default 30)
  - `specs_listable`, `properties_listable`, `function_specs_listable` and
    `tag_filterable` say whether this cl-spec can enumerate each half, and
    whether it can filter by tag at all — facts about the loaded revision, not
    about what this call asked for. `filters.tag_applied` is `null` if the caller
    supplied no `tag`. With a tag it is `true` if the filter ran and `false`
    otherwise. In the latter case `counts.properties` is `null`. A count of `0`
    means the search ran and found no matches. `kind=both` lists the halves it
    can and reports the rest this way.
  - `tag` names a keyword. A tag no loaded code mentions comes back as
    `tag_resolved: "no-such-keyword"` rather than as an empty result — "nothing
    carries this tag" and "this tag does not exist here" are different answers.
  - An empty listing is not evidence that a project has no contracts: it shows
    what is registered in *this worker*.
  - `package_mode="home"` (default) matches each symbol's home package.
    `package_mode="external"` with `package` matches symbols exported by that package,
    including re-exports. `detail="compact"` returns qualified name strings in
    `specs`, `function_specs` and `properties`. Counts and limits apply in both views.
  - `counts` is `null` for a kind that was not requested, and the text omits
    its line. A `0` there would read as "the registry holds none" when it
    means "this call did not look".
- `spec-symbol` — what is registered about a symbol, joined with this image's
  signature, docstring and source location. Property bodies are summarized,
  not inlined.
  - `symbol` (string, required), `package`, `include_runtime` (boolean,
    default true), `timeout_seconds` (positive whole seconds, default 30)
  - An unqualified `symbol` is read in `COMMON-LISP-USER` unless `package` says otherwise;
    so is an unqualified `name` in `spec-describe` and `spec-check`.
- `spec-describe` — one definition in full.
  - For a function spec, `detail="summary"` shows its arguments, outcome, named cases
    and fixture presence. Pass `case` with a case name to expand its guard, outcome and
    postconditions. Use the spelling from the summary when case names differ only
    by letter case. The default `detail="full"` includes the complete declaration.
  - `kind` (`property` | `spec` | `function-spec`, required), `name` (required),
    `package`, `max_chars` (positive integer, default 8000),
    `timeout_seconds` (positive whole seconds, default 30)
  - `function-spec` projects the contract: the spec of each argument, the spec
    of the return value, and the `:pre` / `:post` forms. It answers
    `unsupported` for three different reasons, and `message` says which: the
    loaded cl-spec exports no `function-spec-data` — a statement about that
    revision, not about whether a contract exists — or it answered a record
    under a schema version this cl-mcp does not know, or it answered a record
    that failed validation. The last two are the short-circuit described under
    `core_record` below.
  - `:pre` and `:post` are cut at `max_chars` with the cut reported, like
    `body` and `source_form`.
  - `function-spec` also carries, beyond the argument and return specs above:
    each argument's `kind` (`required` / `optional` / `key` / `rest` — an
    absent `kind` on a v1 record is normalized to `required`, since cl-spec
    omits that key for required arguments rather than sending it),
    `supplied_p`, `keyword`, `argument_generator`, `argument_schema`,
    `signals`, `post_value_variables`, `capture`, `state_post`,
    `case_selection`, and the ordered `cases` (each with its own `guard`,
    `outcome`, `returns` / `signals`, `postconditions` and `state_post`).
    Reading a contract runs none of it — no target call, no `:pre`, no capture
    form, no case guard, no post form.
  - `state_post` is one form, not the bare list of forms it was declared as:
    several clauses print as `(and ...)`, so what you read can be pasted back.
    It is cut at `max_chars` like every other form here, and carries
    `state_post_complete` / `state_post_omitted_chars` beside it — at the
    contract root and inside each case — so a cut clause cannot be mistaken
    for the whole condition.
  - `core_record` carries cl-spec's own versioned definition record, under
    the same `availability` / `schema_supported` / `field_availability` /
    `unknown_keys` / `projection` transport metadata `spec-check`'s
    `core_result` uses — see that entry below for the shared rules. It never
    carries `schema_supported: false`: `spec-describe` validates the schema
    *before* projecting anything, so a schema version this adapter does not
    know (or a malformed record) short-circuits the whole call into a
    top-level `status: "unsupported"` response with `name` and `message`
    instead — no `core_record`, no `arguments`, no `cases`, nothing
    projected. When `core_record` is present at all, the v1-only
    normalizations above (such as an absent `kind` meaning `required`)
    always apply to it.
- `spec-check` — run one property, every property registered `(:about
  <symbol>)`, or one function spec against its function.
  - `property` **or** `symbol` **or** `function` (exactly one), `package`,
    `profile` (default `normal`), `trials` (positive integer, max 1,000,000),
    `seed` (decimal digits **as a string**, for example `{"seed":"42"}`),
    `expect_definition_digest`,
    `timeout_seconds` (positive number, default 60 for the whole call),
    `max_value_chars` (positive integer, default 2000)
  - `function` runs the contract. A `symbol` selection does **not** include it
    — `:about` covers properties only — and the response names the contract it
    left alone rather than letting the verdict read as full coverage. The
    reverse holds too: `function=` runs the contract and none of the properties
    registered about the symbol. Both directions are reported in three places —
    the headline qualifier, `selection.contract_not_run` /
    `selection.properties_not_run`, and `verification_gaps`
    (`contract-not-run` / `properties-not-run`) — so neither has to be read
    out of prose.
  - `trials` sizes a contract run and `profile` sizes a property run; each is
    **refused**, not ignored, against the other. A contract has no `:trials`
    table for a profile to select from, and `run-property` takes no trial
    override, so honouring either would report a setting the run did not use.
  - A contract run reports `rejected` and `effective_trials`: cl-spec's checker
    refuses inputs `:pre` does not admit, and a trial count that includes them
    overstates the work. Raise `trials` — and `timeout_seconds` with it — when
    `effective_trials` comes back small. `rejection-counts-unmeasured` is left
    off a contract run only when the count is actually usable; a run that timed
    out, never started, or whose reader failed still carries it.
  - `effective_trials` is **null**, never 0, when it could not be derived.
    `rejected_measured` false means no refused count came back — this cl-spec
    exports no reader for it, or the reader signalled; `rejected_overcounted`
    true means cl-spec reported more refusals than trials (its counter keeps
    running when the function signals); `rejected_contradicted` true means
    refusals were reported for a contract with no `:pre`; `has_precondition`
    false means the contract has no `:pre`, so nothing could be refused, and
    `null` means the definition could not be read. `rejected_usable` is the
    single flag answering whether the count may be subtracted with. A 0 in
    `effective_trials` would read as "never called".
  - A contract run whose effective count is unknown is not evidence:
    `verified` is false and `verification_gaps` carries
    `effective-trials-unknown` (plus `rejection-counts-unmeasured` when the
    refusal count is the reason). The raw trial count is never used as a
    fallback — it is the number the refusal count exists to correct, and a
    `:pre` that admits nothing would otherwise read as a hundred trials.
  - `verification_gaps` values are listed in the tool's own description, not
    duplicated here: `tests/spec-tools-test.lisp` pins that description to
    the code's `+verification-gap-values+` list (plus every result status
    that is not a verdict), so the two cannot drift the way a copy kept here
    already had — the set has grown five times in one branch, most recently
    with `cases-never-called`, `case-coverage-unknown`,
    `generation-incomplete`, `core-schema-unsupported` and
    `contract-schema-unsupported`, none of which this bullet used to name.
  - `selection.properties_not_run` is `null`, not `[]`, for a selection that
    never looks — `property=` and `symbol=` leave the symbol's other
    registrations unrun without reporting which.
  - `verified` is true only when at least one property was selected, all of
    them passed, and each evaluated at least one trial. Zero properties,
    a timeout, a generator failure and a zero-trial budget are each reported
    as themselves. The full per-property and whole-call status sets are listed
    in the tool's own description rather than duplicated here — that
    description is checked against the code's status list by
    `tests/spec-tools-test.lisp`, and a second copy would only drift.
  - `detail="summary"` shows each status, executed trial count, measured case counts,
    related checks outside the selection and input-domain coverage. For a measured
    contract, `results[].case_coverage` gives `reached`, `declared` and each case's
    `called` count. `detail="full"` (default) includes the underlying result record.
  - The seed is text because a cl-spec seed exceeds JSON's safe integer range;
    a JSON number is refused rather than silently ignored.
  - `results[].core_result` carries cl-spec's own versioned result record.
    `data` is that record and holds no field cl-mcp added — its keys are
    cl-spec's own names (`outcome`, `value`, `case`, not renamed to something
    more readable). `availability`, `schema_supported`, `field_availability`,
    `unknown_keys` and `projection` sit beside `data`, never inside it, and
    are cl-mcp's transport metadata: what cl-mcp could get, not what cl-spec
    reported. `field_availability` distinguishes a key that is **absent**
    (this revision never sent it) from one whose value is **`null`**
    (cl-spec measured it and the answer is null) — this matters most for
    `failure_phase`, where `null` means an ordinary target observation, not
    missing data. `projection.issues` names every place a long or deep value
    was cut, so a short list can be told from a truncated one, and
    `unknown_keys` names a key this schema version does not recognize
    without guessing what it means. `schema_supported: false` means this
    cl-mcp cannot read that schema version at all — `data` is then `null`,
    and it is not usable evidence regardless of what a legacy field
    elsewhere in the response says: `verified` is false and
    `core-schema-unsupported` (or `contract-schema-unsupported`, for the
    Function Spec declaration) is in `verification_gaps`.
  - Generated fixture checks use result schema version 2. `data.input_kind` is
    `fixture-recipe`. `data.fixture` describes the recipe and hooks. A failure
    records the recipe in `arguments`, the setup and cleanup in `lifecycle`,
    and snapshots of the actual call in `call_evidence`. Each snapshot records
    its availability. An aborting fixture error appears in `run_error`, which
    can accompany a counterexample found before a shrink candidate aborted.
    A named-case check needs one measured row for each declared case. The
    adapter checks each outcome count against the call count, the zero-call
    rows against `never_called`, and a passed run’s calls against its total
    trials minus refusals. Missing or inconsistent measurements produce
    `case-coverage-unknown`. Display limits still allow verification from
    the full saved record.
  - Four rules decide how one value inside `data` is rendered, and each one
    exists because a shape cl-spec did not declare must never be invented.
    A field cl-spec declares and did not measure is **`null`**, never `{}`:
    `result-data` emits every key on every run, so `data.failure` and
    `data.shrunk_failure` are `null` on a passing run rather than an empty
    record whose fields all happen to be missing. An **empty collection stays
    `[]`** — that one was measured empty. A **seed is always a decimal
    string**, `data.seed` included, because a cl-spec seed exceeds JSON's
    exact integer range. And a field cl-spec defines as two-valued —
    `definition_digest_complete`, an explanation's `valid` — is JSON `true` or
    `false`; every other `nil` is `null`, and `field_availability` is what
    tells a measured `null` from an absent key.
  - `projection.issues` carries a `reason` of `length-limit` when a list was
    cut, `depth-limit` when the walk stopped descending, `char-limit` when a
    long string leaf (a `condition_report`, a docstring) was cut, and
    `atom-for-container` when cl-spec's record did not have the shape this
    adapter's descriptor predicted. `omitted_items` counts list elements for
    the first and characters for the third. `omitted_items_exact` says whether
    that count is the true total: `true` for a measured cut, `false` when the
    value was longer than the adapter will walk to count (the count is then a
    lower bound, and `false` is JSON `false`, never `null`). An issue with no
    omitted count — `depth-limit` — carries neither key.
  - cl-spec v1's `state.capture.values` is an array of tagged availability
    records, and `data` mirrors them: `{"name": ..., "availability":
    "collected", "value": ...}` for a value that was frozen, or `{"name": ...,
    "availability": "unavailable", "reason": "opaque-value", "type": ...}` for
    one that was not. Only `collected` treats `value` as application data, and
    an `unavailable` record has no `value` and no `object_id` — the two are
    decided by the record's own `availability`, never by the shape of a value,
    so a legal application value that happens to look like cl-spec metadata is
    still data. A diagnostic `type` is ordinary data: a named type symbol,
    `{"kind": "anonymous-class", "metaclass": ...}`, or the string `"unknown"`.
  - In v1, `data.failure` and `data.shrunk_failure` are observations, themselves a
    projection of cl-spec's own field names. Their `outcome` is **either** an
    object — `{"kind": "returned", "values": [...]}` or `{"kind": "signaled",
    "condition_type": ..., "condition_report": ...}` — **or**, when cl-spec
    recorded none, the bare **string** `"not-collected"`, never `{"kind":
    "not-collected"}`: cl-mcp does not invent a shape cl-spec did not send,
    so a reader must check whether `outcome` is a string before reading
    `.kind`.
  - What `outcome` being `not-collected` **means** depends on what ran, and
    getting this backwards is the single easiest mistake to make reading
    this field. For a **Function Spec (a contract run)**, `not-collected`
    means the target function was never called — case-selection or capture
    failed before it could be reached. For an ordinary **property**,
    `not-collected` appears on every failure regardless of whether the
    target ran: cl-spec's generic `evaluate-trial` returns no target-call
    evidence at all for a property, but the property's body still executed.
    Reading "the target was not called" out of a property's `not-collected`
    result states something false about code that ran.
  - `data.shrink_report` being `"not-collected"` does **not** mean nothing
    was shrunk — the built-in (non-custom) shrinker produces no report at
    all, so `not-collected` covers both "there was no failure to shrink" and
    "shrinking ran normally". `data.shrunk_outcome` (`used` / `none` /
    `different-failure`) is what actually describes ordinary shrinking, and
    is the field to read first. When a `shrink_report` **is** present, its
    `termination` is reported exactly as cl-spec gave it and is never sorted
    into complete or incomplete: there is no `completed` value to contrast
    with, and `exhausted` is the **successful** search — it ran out of
    smaller candidates to try, not out of time. An unrecognized termination
    is shown as text rather than classified. `data.generation_report` has
    its **own**, separately-spelled `termination` field, and its vocabulary
    is different: it **does** include `completed` — the "no `completed`
    value" rule above is specific to `shrink_report` and does not carry over.
  - `data.generation_report.exhaustion_phase` of `shrinking` means the
    failure is already established and only its later reduction ran out of
    budget — this is **not** a verification gap. `exhaustion_phase` of
    `generation` (mirrored by `data.failure_phase` of `generation`) means
    generation itself never reached a verdict, and that **is**
    `generation-incomplete`. The call reports `incomplete` and the item
    reports cl-spec's `error` status.
  - `data.provenance` records the environment the run happened in, captured
    before execution started (backend, Lisp implementation, cl-spec version,
    target revision, and which of those `collection_states` actually got
    recorded — a per-item `"not-collected"` there is likewise a recorded
    value, not an absence). The existing `environment` field reads this
    image right now, at response-building time. Neither overwrites the
    other, and the two may legitimately disagree — for example if the
    worker was restarted between the run and reading the result.

- `spec-check-input` checks one invocation of `function`. Supply exactly one of
  `arguments` (a JSON array, including `[]`) or `recipe` (one JSON value).
  Strings and numbers are literals, arrays become Lisp lists, and JSON null and
  false both denote NIL. Use `{"symbol":"my-app:register"}`, `{"keyword":"new"}`
  or `{"object_id":"…"}` for an existing symbol, keyword or object in this worker.
  Lookup failures use the same codes as `inspect-object`. For `OBJECT_NOT_FOUND`,
  the status distinguishes `unissued-object-id` and `evicted-object-id`.
  `check-call` uses caller-owned arguments, so a function can mutate those objects.
  `check-fixture` sets up and cleans up its own state. Both responses report the
  selected case, outcome and failure phase. Pass `selected_case_selector` back as
  the `case` argument of `spec-describe` to inspect that case. Recipes also report
  lifecycle evidence and the availability of snapshots. A timeout reports `worker_reuse="unsafe"`
  if the evaluation thread is still running, and `"unknown"` if it stopped.
  This example checks a new registration after loading `cl-spec/specs`.

  ```json
  {"function":"cl-spec:registry-register-property","recipe":{"keyword":"new"}}
  ```

- `spec-check-batch` runs a symbol's contract and its directly registered properties
  in one request. Alternatively, pass arrays of `functions` and/or `properties`
  to select an exact set in a worker with other registrations. Each distinct
  definition runs once. `trials` controls contracts, `profile` controls properties,
  and an optional decimal-string `seed` is passed to each item.

  ```json
  {"symbol":"cl-spec:validate","trials":50,"profile":"smoke","seed":"42"}
  ```

  Read each item's `status`, `seed`, `definition_digest` and `replay`. Pass the
  replay object to `spec-check` to repeat that item. One positive `timeout_seconds` budget
  covers the batch. Completed results stay available and selected items that did
  not start have status `not-run`. `selection_complete` indicates whether discovery
  finished before the deadline.

Pass `around_function` to any of these three check tools to run the request
inside a project-provided environment. Its value is a package-qualified name
such as `"my-app/tests:call-with-test-env"`. Load the function into the
session's worker first. It receives a zero-argument thunk and calls it once,
synchronously, in the desired dynamic extent. A batch uses a single wrapper
invocation. Setup, checks, shrinking and teardown share the request deadline.
The replay instructions include the wrapper name when supplied. A
fixture's `:isolation :around` can still establish a separate transaction for
each trial within that request.

All tools use the session's worker. Load the system defining the declarations first.
Generated runs also require a generator backend such as `cl-spec/check-it`.
