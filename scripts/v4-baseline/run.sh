#!/bin/bash
# Measure the v4 baseline (docs/v4-baseline.md) for one revision of cl-mcp.
#
# Usage: scripts/v4-baseline/run.sh REV OUT_DIR
#
# REV is exported with git archive into OUT_DIR/src, and every Lisp process --
# the servers under test and the workers they spawn -- loads that copy through
# CL_SOURCE_REGISTRY, with an empty FASL cache of its own under OUT_DIR. The
# working tree, its uncommitted changes and the shared FASL cache are not used.
# Results go to OUT_DIR/results.txt; raw replies stay in OUT_DIR.
set -euo pipefail

REV=${1:?revision}
OUT=$(realpath -m "${2:?output directory}")
HERE=$(cd "$(dirname "$0")" && pwd)
REPO=$(git -C "$HERE" rev-parse --show-toplevel)

# git archive stamps every file with the commit time, so FASLs left from an
# earlier run would look newer than the sources and be loaded as they are.
if [ -e "$OUT" ] && [ -n "$(ls -A "$OUT")" ]; then
  echo "$OUT is not empty: give a new directory for each run" >&2
  exit 2
fi
mkdir -p "$OUT/src" "$OUT/cache" "$OUT/worker-cache"
git -C "$REPO" archive "$REV" | tar -x -C "$OUT/src"
export XDG_CACHE_HOME="$OUT/cache"
export CL_SOURCE_REGISTRY="(:source-registry (:directory \"$OUT/src/\") :inherit-configuration)"
# No server or worker setting is inherited: an MCP_PROJECT_ROOT, a log level,
# a worker init hook or an output translation would change what is measured.
# No standby worker anywhere, so a timed call does not share the machine with
# one spawning.
for v in $(compgen -e | grep -E '^(MCP_|CL_MCP_)' || true); do unset "$v"; done
unset ASDF_OUTPUT_TRANSLATIONS
export CL_MCP_WORKER_POOL_WARMUP=0

lisp() { ros run -e '(sb-ext:disable-debugger)' -e '(setf *print-right-margin* 100000)' "$@" < /dev/null; }

{
  echo "REVISION $(git -C "$REPO" rev-parse "$REV") $(date -u +%Y-%m-%dT%H:%M:%SZ)"
  echo "LISP $(ros run -e '(princ (lisp-implementation-version))' -e '(uiop:quit)' < /dev/null)"
  # Compile once so the timings below do not include the parent's own build.
  source=$(lisp -e '(asdf:load-system "cl-mcp")' -e '(format t "~&SOURCE ~A~%" (asdf:system-source-directory "cl-mcp"))' -e '(uiop:quit)' 2>/dev/null | grep '^SOURCE')
  echo "$source"
  if [ "$source" != "SOURCE $OUT/src/" ]; then
    echo "cl-mcp was not loaded from $OUT/src/" >&2
    exit 1
  fi
  python3 -I "$HERE/static.py" "$OUT/src"
  python3 -I "$HERE/tools-list.py" "$OUT"
  CLOSURE_SYSTEM=cl-mcp lisp -l "$HERE/load-closure.lisp" 2>/dev/null | grep '^CLOSURE'
  CLOSURE_SYSTEM=cl-mcp/worker lisp -l "$HERE/load-closure.lisp" 2>/dev/null | grep '^CLOSURE'
  WORKER_CACHE="$OUT/worker-cache" lisp -l "$HERE/worker-startup.lisp" 2>/dev/null | grep '^STARTUP'
  BASELINE_OUT="$OUT" lisp -l "$HERE/rpc-count.lisp" 2>"$OUT/rpc-count.stderr" | grep '^RPC'
  python3 -I "$HERE/source-matrix.py" "$OUT"
} | tee "$OUT/results.txt"
