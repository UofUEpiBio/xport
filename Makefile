# Umbrella over dune (OCaml) and CMake (C++ backend). Needs the `xport` opam switch: eval $(opam env --switch=xport)
LLVM := $(shell brew --prefix llvm)
CXX_BUILD := _build/cxx

.PHONY: default build build-ocaml build-cxx test test-ocaml test-cxx test-pkg fmt clean

default: test

build: build-ocaml build-cxx

build-ocaml:
	dune build

build-cxx:
	cmake -S backends/cxx -B $(CXX_BUILD) -G Ninja -DCMAKE_PREFIX_PATH=$(LLVM) -DCMAKE_CXX_COMPILER=$(LLVM)/bin/clang++ > /dev/null
	cmake --build $(CXX_BUILD)

test: test-ocaml test-cxx

# Runs every OCaml test and reports any that took over ~3 s.
test-ocaml:
	scripts/test_timed.sh

test-cxx: build-cxx
	backends/cxx/tests/run.sh $(CXX_BUILD)

# Per-package, e.g. `make test-pkg PKG=gdecl`.
test-pkg:
	dune test $(PKG)

fmt:
	dune fmt
	find abi backends -name '*.h' -o -name '*.hpp' -o -name '*.c' -o -name '*.cpp' | xargs clang-format -i

clean:
	dune clean
	rm -rf $(CXX_BUILD)
