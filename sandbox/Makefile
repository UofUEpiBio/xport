LLVM ?= $(shell brew --prefix llvm)
ROOT := $(abspath ..)
XPORT ?= $(ROOT)/_build/default/xport/bin/xport.exe
XPORT_CXX ?= $(ROOT)/_build/cxx/xport-frontend-cxx

EXAMPLES := $(patsubst %/,%,$(dir $(wildcard */*.toml)))

.PHONY: all clean $(EXAMPLES)
all: $(EXAMPLES)

$(EXAMPLES):
	rm -rf out/$@ && mkdir -p out/$@
	$(XPORT) gen --config $@/$@.toml --set frontend.exe=$(XPORT_CXX) --set output.emit_gad=true $(XPORT_FLAGS) > out/$@.tar || { rm -f out/$@.tar; exit 1; }
	tar -xvf out/$@.tar -C out/$@
	rm out/$@.tar

clean:
	rm -rf out
