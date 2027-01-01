LLVM ?= $(shell scripts/llvm_prefix.sh)
CLANG_FORMAT ?= $(LLVM)/bin/clang-format
CXX_BUILD := _build/cxx

.PHONY: default
default: build

.PHONY: configure
configure:
	@test -d "$(LLVM)"
	dune build lib/gad/gad.hpp lib/gad/config.hpp
	cmake -S bin/xport-frontend-cxx -B $(CXX_BUILD) -G Ninja -DCMAKE_PREFIX_PATH=$(LLVM) \
		-DCMAKE_C_COMPILER=$(LLVM)/bin/clang -DCMAKE_CXX_COMPILER=$(LLVM)/bin/clang++ \
		-DXPORT_GENERATED_DIR=$(CURDIR)/_build/default/lib/gad > /dev/null

.PHONY: build
build: configure
	dune build
	cmake --build $(CXX_BUILD)

.PHONY: test
test: build
	scripts/test_timed.sh
	ctest --test-dir $(CXX_BUILD) --output-on-failure --parallel
	LLVM=$(LLVM) lib/gdecl/tests/cross/run.sh
	Rscript lib/bindgen/backends/r/tests/overload.R

.PHONY: fmt
fmt:
	dune fmt
	find bin lib/frontend lib/bindgen support -name '*.h' -o -name '*.hpp' -o -name '*.c' -o -name '*.cpp' | xargs "$(CLANG_FORMAT)" -i

.PHONY: clean
clean:
	dune clean
	rm -rf $(CXX_BUILD) _build/gdecl-cxx compile_commands.json

compile_commands.json: configure
	ln -sfn $(CXX_BUILD)/compile_commands.json compile_commands.json