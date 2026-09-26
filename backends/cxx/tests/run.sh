#!/bin/sh
# Small batched check of the LibTooling wiring: one header with <vector>/<memory> parses cleanly,
# and a broken header makes the tool fail (so a silent pass is impossible).
# The SDK (C library headers) is found by Clang from SDKROOT or an explicit -isysroot, never hard-coded here.
set -eu
build=${1:-_build/cxx}
here=$(dirname "$0")
tool=$build/xport-cxx-parse-check
sdk=${SDKROOT:-$(xcrun --show-sdk-path 2>/dev/null || true)}
set --
[ -n "$sdk" ] && set -- -isysroot "$sdk"

"$tool" "$here/headers/stdlib.hpp" -- "$@" 2>&1 | grep -v 'duplicate -rpath' || true
"$tool" "$here/headers/stdlib.hpp" -- "$@" > /dev/null 2>&1 || { echo "FAIL: stdlib.hpp should parse"; exit 1; }
if "$tool" "$here/headers/broken.hpp" -- "$@" > /dev/null 2>&1; then
	echo "FAIL: broken.hpp should not parse"
	exit 1
fi
echo "ok: cxx parse check"
