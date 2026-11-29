# Phase 1 · Optional tool systems

The first part of RFC #486 separates the cl-spec MCP adapter, project scaffolding
and HyperSpec lookup from the core. A fresh server and a fresh worker must be
able to run a core request without compiling any of the three implementations.

## Baseline

Each row below came from a separate fresh Roswell SBCL at `ffb8a96`. ASDF
resolved the same checkout in all five. The count includes only systems whose
name starts with `cl-mcp/src/`. Existing per-file entry points stand in for
the five proposed ASDF entry points.

| Entry point | Internal systems loaded | Optional code observed |
| --- | ---: | --- |
| `cl-mcp/src/wire/framing` | 1 | None of the three extensions |
| `cl-mcp/src/cst` | 39 | None of the three extensions |
| `cl-mcp/src/worker/main` | 47 | cl-spec worker adapter |
| `cl-mcp/src/run` | 92 | cl-spec adapter, scaffold, HyperSpec and Ironclad |
| `cl-mcp/src/http` | 91 | cl-spec adapter, scaffold, HyperSpec and Ironclad |

An actual stdio server listed 24 tools by default and 30 with cl-spec enabled.
The wire call to a disabled `spec-list` returned the existing group-specific
JSON-RPC error. The scaffold, HyperSpec, spec-tools and protocol Rove suites
passed 51, 16, 22 and 40 tests respectively.

With the extensions separated, a fresh SBCL loaded 1 internal system for
`cl-mcp/wire`, 2 for `cl-mcp/source`, 39 for `cl-mcp/worker`, 78 for
`cl-mcp/server` and 79 for `cl-mcp/http`. The public source layer exposes
the source reader. The older CST entry in the baseline also loads file tooling.
All five new entry points excluded the optional implementations and Ironclad.
The 24- and 30-tool compatibility catalogs matched the archived descriptors
by name and JSON schema. The standard 22-tool server dispatched a REPL call
through a managed worker. A clean cache with an explicit empty selection and
`MCP_ENABLE_TOOL_GROUPS=cl-spec` contained no compiled extension implementation.

## Distribution and entry points

This design proposes independent ASDF systems in this repository. A single
checkout supplies the core, the three extensions and the compatibility entry
point. Each system can be loaded with a normal ASDF source registry. This
keeps the initial extraction independently verifiable in this repository.
Moving an extension to its own repository would also require a release
dependency, an installation path and cross-repository CI.

Give the core public ASDF entry points `cl-mcp/wire`, `cl-mcp/source`,
`cl-mcp/worker`, `cl-mcp/server` and `cl-mcp/http`. The server starts stdio or TCP using core tools.
HTTP adds its transport to the core server. The managed worker starts from
the worker system. Preserve existing per-file system names where callers use
them. Keep `cl-mcp/specs` as the opt-in system that runs cl-mcp's own
contracts.

The standard `cl-mcp` startup exposes 22 core tools. The compatibility
entry point `cl-mcp/compat` includes `project-scaffold` and `clhs-lookup`,
preserving the previous set of 24. Enabling `cl-spec` adds its six tools
to either profile. Users can also enable scaffold and HyperSpec independently.

## Registration and activation

The `:scaffold`, `:clhs` and `:cl-spec` groups use the ASDF parent systems
`cl-mcp/ext/scaffold`, `cl-mcp/ext/clhs` and `cl-mcp/ext/cl-spec`.
The worker system `cl-mcp/ext/cl-spec/worker` supplies its six handlers. Scaffold and
HyperSpec run wholly in the parent. Load `ironclad` through the scaffold
system, and retain the lookup tool's on-demand loading of HyperSpec data.

Use the existing parent tool registry and instruction registration. A small
extension catalog identifies the group, its ASDF systems and the tool names
needed for the existing disabled-group diagnostic. A trusted Lisp extension
can publish its catalog entry through a registration function and install
parent tools and worker handlers without editing core dispatch. A test-only
provider in a separate ASDF system exercises this path. The worker receives
its declarations from trusted startup code. MCP tool arguments cannot name
ASDF systems to load. Turning on a group loads
its parent entry point before publishing the catalog or instructions.
Re-enabling and reloading an extension must give one entry per tool. Preserve
the documented precedence of an explicit `:tool-groups` argument over
`MCP_ENABLE_TOOL_GROUPS`, including the empty selection. The compatibility
profile supplies its two ordinary tools independently of the v3 optional
cl-spec selection. Group selection remains process-wide and is configured
before a client connects. Defer optional system loading until the effective
selection is known, so a startup override can supersede the environment.

Remove the cl-spec imports from the core worker handler table. An enabled
worker extension registers its methods through the normal authenticated
worker dispatch and uses the existing per-request FASL isolation wrapper.
The parent must communicate the effective selection to the worker it
actually assigns, including an existing warm worker and a replacement.
Keep a session's Lisp definitions, object IDs and project root when
enabling a group on an existing worker. Load only extension systems named
in the installed catalog. Disabling a group affects discovery and dispatch
in that server configuration. A previously loaded Lisp system can remain
in memory. The clean-image checks cover physical independence.

## Compatibility

Keep existing MCP names, schemas, replies, instructions, validation and
timeouts. Disabling a known spec tool retains the error that identifies the
group and tells the caller how to enable it. Keep the Lisp package
`cl-mcp` and its exported symbols in the compatibility entry point.
A fresh v3 image makes `cl-mcp:clhs-lookup` callable. It also exports
`project-scaffold` and all six `spec-*` symbols, whose implementation
packages own their identities. The latter seven symbols have no function
binding on the baseline. Tests should check the actual symbol identities,
including across reloads, and preserve the existing callable CLHS signature.

The spec adapter continues to operate on the target image's cl-spec API.
Enabling it does not by itself install or load a version of the cl-spec
library into a session. The server's own contract bundle can load the code
it tests without adding the bundle to the server startup graph.

## Acceptance

- Start the core server and a managed worker from clean caches. Exercise
  initialization, a core REPL request and a ping. Inspect ASDF's compiled
  and loaded systems for the wire, source, worker, server and HTTP entry
  points. Wire and source exclude worker and server code. Worker excludes
  parent-side tool registration, proxy and HTTP. The server can load without
  HTTP. All five exclude the optional implementations when disabled. Use
  compile-operation observations or a private empty FASL destination as well
  as the loaded-system graph to distinguish symbol packages from code.
- Test minimal, single-extension and combined configurations in fresh
  processes. Check the full set of advertised names and the instructions.
  Run a scaffold generation in a temporary project and a HyperSpec lookup
  with a local fixture. Exercise all six spec tools with the pinned cl-spec
  through the existing wire and contract suites. Include a real spec call both
  in an attached image and through the pool.
- Exercise the environment and the Lisp startup argument, plus a prewarmed
  worker and a replacement. A minimal startup with `MCP_ENABLE_TOOL_GROUPS=cl-spec`
  and explicit `:tool-groups nil` must leave the adapter uncompiled and unloaded.
  Verify disabled calls, public Lisp symbols,
  stable tool results and the documented compatibility startup.
- Run the focused Rove suites, the full process tier, the separate cl-spec
  checks and repository lint. Record resource and catalog measurements on
  the tested checkout.

The design leaves source parsing, the execution-backend redesign, transport
migration and public tool consolidation to their own Phase 2 and Phase 3
trackers. The extension distribution, startup commands and compatibility
matrix belong in the user documentation before any default is switched.

[Phase 1 acceptance](https://github.com/cl-ai-project/cl-mcp/issues/488) ·
[RFC #486](https://github.com/cl-ai-project/cl-mcp/issues/486)
