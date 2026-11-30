# Phase 1 optional tool systems

Implement the startup profiles selected in the [design](../specs/2026-11-30-phase-1-tool-extensions-design.md). The default has 22 tools and the v3 compatibility profile has 24.

1. Capture the expected catalogs, cold dependency boundaries, and public Lisp symbols in regression tests. Use a fresh parent and worker for startup assertions so earlier suites cannot pre-load the extensions.
2. Add the wire, source, worker, server, HTTP and compatibility entry points. Extract the three optional parent systems. Keep the package and function identities used by existing Lisp code.
3. Add a trusted catalog for parent and worker providers. Resolve the active parent systems before discovery, instructions or a tool call. Give known disabled tools their existing enabling guidance.
4. Move the six spec worker handlers into their own provider. Resolve each provider from the authenticated method, using the installed catalog and preserving the session and per-request caches.
5. Exercise a separately packaged extension with an already running worker. Verify replacement workers, explicit empty selection, and the six cl-spec calls with the CI-pinned dependencies. Document both startup commands and their catalog differences.
6. Run the focused suites, full process tier, contract checks and lint. Compare cold loads and the full compatibility catalog to the previous revision.
