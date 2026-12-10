LLVM ?= $(shell scripts/llvm_prefix.sh)
CLANG_FORMAT ?= $(LLVM)/bin/clang-format
CXX_BUILD := _build/cxx

.PHONY: default build test fmt clean
default: test

build:
	@test -d "$(LLVM)"
	dune build
	cmake -S xport/frontends/cxx -B $(CXX_BUILD) -G Ninja -DCMAKE_PREFIX_PATH=$(LLVM) \
		-DCMAKE_C_COMPILER=$(LLVM)/bin/clang -DCMAKE_CXX_COMPILER=$(LLVM)/bin/clang++ \
		-DXPORT_GENERATED_DIR=$(CURDIR)/_build/default/xport/gad > /dev/null
	cmake --build $(CXX_BUILD)

test: build
	scripts/test_timed.sh
	LLVM=$(LLVM) xport/frontends/cxx/tests/run.sh $(CXX_BUILD)
	LLVM=$(LLVM) gdecl/tests/cross/run.sh
	sandbox/basic/check.sh
	Rscript xport/backends/r/tests/overload.R

fmt:
	dune fmt
	find xport/abi xport/frontends xport/backends -name '*.h' -o -name '*.hpp' -o -name '*.c' -o -name '*.cpp' | xargs "$(CLANG_FORMAT)" -i

clean:
	dune clean
	rm -rf $(CXX_BUILD) _build/gdecl-cxx
