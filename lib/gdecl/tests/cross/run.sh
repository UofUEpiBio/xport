#!/bin/sh
set -eu
root=$(cd "$(dirname "$0")/../../../.." && pwd)
here=$root/lib/gdecl/tests/cross
llvm=$("$root/scripts/llvm_prefix.sh")
sdk=${SDKROOT:-$(xcrun --show-sdk-path 2> /dev/null || true)}
build=$root/_build/gdecl-cxx
gen=$root/_build/default/lib/gdecl/tests/cross
cd "$root"

dune build lib/gdecl/tests/cross/check_cbor.exe lib/gdecl/tests/cross/toy.hpp lib/gdecl/tests/cross/trees.hpp
cmake -S "$here" -B "$build" -G Ninja -DGDECL_RT_DIR="$root/lib/gdecl/runtime/cxx" -DGDECL_GENERATED_DIR="$gen" > /dev/null
cmake --build "$build" > /dev/null

"$build/write_toy" > "$build/toy.cbor"
"$gen/check_cbor.exe" toy "$build/toy.cbor" | diff - "$here/expected.sexp"
"$build/write_trees" > "$build/trees.cbor"
"$gen/check_cbor.exe" trees "$build/trees.cbor" | diff - "$here/expected_trees.sexp"
"$build/read_back"

cbor_src=$build/_deps/libcbor-src/src
cbor_build=$build/_deps/libcbor-build
"$here/check_typesafety.sh" "$here/typesafety.cpp" "$gen" "$root/lib/gdecl/runtime/cxx" "$cbor_src" "$cbor_build"

for f in write_toy write_trees read_back; do
	"$llvm/bin/clang++" -std=c++23 -fsyntax-only -fno-exceptions -Wall -Wextra -Werror -Wmissing-field-initializers \
		-nostdinc++ -isystem "$llvm/include/c++/v1" ${sdk:+-isysroot "$sdk"} \
		-I "$gen" -I "$root/lib/gdecl/runtime/cxx" -I "$cbor_src" -I "$cbor_build" -I "$cbor_build/src" "$here/$f.cpp"
done
echo "ok: gdecl cxx writer and reader"
