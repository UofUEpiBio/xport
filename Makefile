.PHONY: default build test fmt clean

default: test

build:
	dune build

test:
	dune test

fmt:
	dune fmt

clean:
	dune clean
