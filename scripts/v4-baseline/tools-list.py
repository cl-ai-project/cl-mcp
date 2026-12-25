"""Measure tools/list for each startup profile, in a fresh SBCL per profile.

Usage: python3 -I tools-list.py OUT_DIR

Each profile starts the public stdio entry point with no standby worker
(CL_MCP_WORKER_POOL_WARMUP=0), sends initialize, notifications/initialized and
tools/list with request id 1, and reports the tool count and the UTF-8 size of
the tools/list reply line (JSON-RPC envelope included, newline excluded).
CL_SOURCE_REGISTRY and XDG_CACHE_HOME come from the caller's environment.
"""
import json
import os
import subprocess
import sys

PROFILES = [  # (system, MCP_ENABLE_TOOL_GROUPS, worker pool)
    (system, groups, pool)
    for pool in ("t", "nil")
    for system in ("cl-mcp", "cl-mcp/compat")
    for groups in ("", "cl-spec")
]

REQUESTS = "\n".join(json.dumps(r) for r in [
    {"jsonrpc": "2.0", "id": 0, "method": "initialize",
     "params": {"protocolVersion": "2025-11-25", "capabilities": {},
                "clientInfo": {"name": "v4-baseline", "version": "0"}}},
    {"jsonrpc": "2.0", "method": "notifications/initialized"},
    {"jsonrpc": "2.0", "id": 1, "method": "tools/list"},
]) + "\n"


def measure(system, groups, pool, out_dir):
    env = dict(os.environ, MCP_ENABLE_TOOL_GROUPS=groups, CL_MCP_WORKER_POOL_WARMUP="0")
    # fs-set-project-root's descriptor names the starting root, so an inherited
    # MCP_PROJECT_ROOT would change the byte count.
    env.pop("MCP_PROJECT_ROOT", None)
    command = ["ros", "run", "-e", "(sb-ext:disable-debugger)",
               "-e", f'(asdf:load-system "{system}")',
               "-e", f"(cl-mcp:run :transport :stdio :worker-pool {pool})",
               "-e", "(uiop:quit)"]
    raw = subprocess.run(command, input=REQUESTS.encode(), env=env,
                         stdout=subprocess.PIPE, stderr=subprocess.DEVNULL, check=True).stdout
    name = f"tools-list-{system.replace('/', '_')}-{groups or 'none'}-pool_{pool}.jsonl"
    with open(os.path.join(out_dir, name), "wb") as f:
        f.write(raw)
    line = next(l for l in raw.split(b"\n")
                if l.startswith(b"{") and json.loads(l).get("id") == 1)
    tools = json.loads(line)["result"]["tools"]
    sizes = sorted(((len(json.dumps(t, ensure_ascii=False, separators=(",", ":")).encode()),
                     t["name"]) for t in tools), reverse=True)
    top = ", ".join(f"{n} {b}" for b, n in sizes[:5])
    pool_label = "pooled" if pool == "t" else "inline"
    print(f"TOOLS_LIST {system} groups={groups or '-'} {pool_label} "
          f"tools={len(tools)} bytes={len(line)} "
          f"annotations={sum(1 for t in tools if t.get('annotations'))} "
          f"output_schema={sum(1 for t in tools if t.get('outputSchema'))} largest: {top}",
          flush=True)


def main():
    out_dir = sys.argv[1]
    os.makedirs(out_dir, exist_ok=True)
    for profile in PROFILES:
        measure(*profile, out_dir)


if __name__ == "__main__":
    main()
