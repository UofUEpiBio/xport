#!/bin/sh

set -e

trace=$(mktemp -t xport-trace.XXXXXX)
trap 'rm -f "$trace"' EXIT

dune test --force --trace-file "$trace" "$@"
dune trace cat --chrome-trace --trace-file "$trace" | python3 -I -c '
import json, sys
limit = float(sys.argv[1])
for ev in json.load(sys.stdin):
    args = ev.get("args", {})
    if ev.get("cat") != "process" or ev.get("dur", 0) / 1e6 <= limit:
        continue
    secs = ev["dur"] / 1e6
    prog, where = args.get("prog", ""), args.get("dir", "")
    if "inline-test-runner" in prog or "/tests" in where:
        print(f"slow test ({secs:.1f}s): {prog} {where}")
' "${XPORT_SLOW_S:-3}"
