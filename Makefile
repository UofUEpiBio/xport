LLVM ?= $(shell scripts/llvm_prefix.sh)
CLANG_FORMAT ?= $(LLVM)/bin/clang-format
CXX_BUILD := _build/cxx

.PHONY: default
default: build

.PHONY: configure
configure:
	@test -d "$(LLVM)"
	dune build xport/gad/gad.hpp xport/gad/config.hpp
	cmake -S xport/frontends/cxx -B $(CXX_BUILD) -G Ninja -DCMAKE_PREFIX_PATH=$(LLVM) \
		-DCMAKE_C_COMPILER=$(LLVM)/bin/clang -DCMAKE_CXX_COMPILER=$(LLVM)/bin/clang++ \
		-DXPORT_GENERATED_DIR=$(CURDIR)/_build/default/xport/gad > /dev/null

.PHONY: build
build: configure
	dune build
	cmake --build $(CXX_BUILD)

.PHONY: test
test: build
	scripts/test_timed.sh
	ctest --test-dir $(CXX_BUILD) --output-on-failure --parallel
	LLVM=$(LLVM) gdecl/tests/cross/run.sh
	Rscript xport/backends/r/tests/overload.R

.PHONY: fmt
fmt:
	dune fmt
	find xport/abi xport/frontends xport/backends tracefile/runtime -name '*.h' -o -name '*.hpp' -o -name '*.c' -o -name '*.cpp' | xargs "$(CLANG_FORMAT)" -i

.PHONY: clean
clean:
	dune clean
	rm -rf $(CXX_BUILD) _build/gdecl-cxx compile_commands.json

compile_commands.json: configure
	ln -sfn $(CXX_BUILD)/compile_commands.json compile_commands.json