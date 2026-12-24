#!/bin/sh
# Prints the LLVM 23 install prefix. Set LLVM to choose one.
set -eu
if [ -n "${LLVM:-}" ]; then
	echo "$LLVM"
	exit
fi

# Debian and Ubuntu suffix the version; Homebrew keeps llvm@23 off PATH.
if command -v llvm-config-23 > /dev/null; then
	llvm-config-23 --prefix
	exit
fi

if command -v brew > /dev/null; then
	prefix=$(brew --prefix llvm@23)
	if [ -d "$prefix" ]; then
		echo "$prefix"
		exit
	fi
fi

if command -v llvm-config > /dev/null; then
	case $(llvm-config --version) in
	23.*)
		llvm-config --prefix
		exit
		;;
	esac
fi

echo "LLVM 23 not found; set LLVM to its install prefix" >&2
exit 1
