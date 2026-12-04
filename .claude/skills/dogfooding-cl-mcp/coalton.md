# Dogfooding in Coalton

Use this mode to build a disposable Coalton project and exercise the source tools
and `coalton-list-instances` against the same loaded project.

## Start and verify the connection

Enable the `scaffold` and `coalton` groups in **the cl-mcp server's startup
environment**. Keep any other groups needed for the run. When Codex launches the
stdio server, use the overrides below from the checkout containing the implementation
under test. For an independently launched server, apply the groups and ASDF source
registry to that server's launch settings before restarting it.

```bash
checkout=$(pwd -P)
codex -C "$checkout" \
  -c 'mcp_servers.cl-mcp.env.MCP_ENABLE_TOOL_GROUPS="cl-spec,scaffold,coalton"' \
  -c "mcp_servers.cl-mcp.env.CL_SOURCE_REGISTRY=\"$checkout/:\""
```

Reconnect to cl-mcp and confirm `project-scaffold` and `coalton-list-instances`
appear in the MCP tool list. Resolve both tool schemas if discovery is deferred,
including the integer `limit` and `offset` arguments. Use `repl-eval` to check
`(asdf:system-source-directory "cl-mcp")` against the selected checkout. A server
started without the group, or with an older checkout, is a setup issue. Record
the observed catalog and ASDF path before attributing the absence to a tool bug.

## Scaffold, then work from the experiment root

1. Set the project root to the cl-mcp checkout. Check the candidate name with
   `repl-eval` as in the main workflow.
2. Call `project-scaffold` with `name`, `destination: "experiments"`,
   `language: "coalton"`, and `framework: "rove"` or `"fiveam"`. Record the
   returned `absolute_path`, `files`, and `framework`.
3. Set the project root to the returned `absolute_path`. Keep it there for the
   build and the source scans so cl-mcp reads the generated `.cl-mcp/coalton.json`.
   All file paths are now relative to the experiment. If you add a source file,
   register it as an ASDF `:ct-file` or add it to the profile's `additional_sources`
   as appropriate.
4. Run `load-system` for the generated application and check the resolved `.asd`
   path. Use the same session and `agent_id` for loads, evaluation, navigation,
   instance queries, and tests.

When a package-inferred test imports a package defined in a `:ct-file`, register
that package with its application system in the `.asd`. Place the mapping before
the system definitions. ASDF can then resolve the `:import-from` dependency to the
application that owns the component.

```lisp
(asdf:register-system-packages "my-app"
  '(:my-app/src/pricing :my-app/src/main))
```

## Exercise the Coalton tools

Build on the generated `.ct` sources and test scaffold. Include a typed
definition and a call from another definition so there is a direct reference
to find.

- Read and search inside a `coalton-toplevel` form using `lisp-read-file` and
  `clgrep-search`. Expand a child with `name_pattern` and pass its printed
  `[guard: ...]` token as `guard_token` to `lisp-edit-form`. Match the form type
  and name on the guard line when a declaration and a definition share a name. Clients that expose
  `forms[].edit_guard` can pass that object as `guard`. Qualify the form type as
  `coalton:define` when a Common Lisp definition has the same type and name.
- Run `code-find`, `code-find-references`, and `code-describe` on a package-qualified
  project symbol. Record the source position and `coalton_type.freshness` when
  available. An `unverified` type is an observation from the worker. If you edit
  the source after loading, compare what the tools report before and after reloading.
- Call `coalton-list-instances` with
  `{"class":"COALTON/CLASSES:Functor","limit":1}` after loading the project.
  Check `status`, the returned `head` and `constraints`, and `total_count`.
  When `has_more` is true, repeat with `offset: 1` and check that a different
  instance appears. Query an absent class in the same REPL to check
  `class-not-found`. In a fresh worker, the known class should yield
  `coalton-not-loaded` until Coalton is loaded.
- If an instance result appears wrong, compare it in the same worker using
  `repl-eval` with `(coalton:print-instance-db "COALTON/CLASSES")`. Record the
  query arguments, both outputs, and the loaded system when logging the discrepancy.
- Run `<name>/tests` after editing. Exercise one passing and one deliberate
  failing assertion, then restore the passing assertion and check again.

Restore the cl-mcp checkout root after the experiment. Use the shared triage,
feedback ledger, and cleanup in [the main skill](SKILL.md).
