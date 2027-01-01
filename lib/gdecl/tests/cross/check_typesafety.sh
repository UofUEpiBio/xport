#!/bin/sh
set -u
src=$1 gen=$2 rt=$3 cbor_src=$4 cbor_build=$5
cxx=${CXX:-c++}
flags="-std=c++23 -fsyntax-only -fno-exceptions -Werror=unused-result -I$gen -I$rt -I$cbor_src -I$cbor_build -I$cbor_build/src"
$cxx $flags -DCASE=0 "$src" || { echo "FAIL: the valid case does not compile"; exit 1; }
cases=$(sed -n 's/^#elif CASE == \([0-9]*\).*/\1/p' "$src")
for n in $cases; do
	if $cxx $flags -DCASE="$n" "$src" > /dev/null 2>&1; then
		echo "FAIL: typesafety case $n compiles but must be rejected"
		exit 1
	fi
done
