# Project rules

xport generates bindings from a provider language library to a consumer language through a language-agnostic API description. MVP: C++ provider, R consumer.

## Environment

OCaml 5.4.1 in the opam switch `xport`: `eval $(opam env --switch=xport)`. LLVM/Clang 21 from Homebrew. `make build`, `make test`, `make fmt`, `make clean`; one package: `dune test <dir>`. Do not hard-code an Xcode or SDK path anywhere.

## Tests are unit tests. Keep them small and fast.

A test checks a small thing or how a few small things hook together. Small tests should catch larger problems. If a large behaviour is wrong and no small test noticed, add a small test for the cause.

A test must **not**:
- run a whole pipeline over a real-sized library, or the CLI end to end over a real-sized run;
- reuse an example or experiment config;
- be a golden or statistical study.

- A second or so per test is fine; tens of seconds is not. Shrink inputs, never assertions. No expensive module-level fixtures or work at import time.
- `ppx_expect` for exact output on **tiny** inputs. Never expect-test a large generated file: use a property or a compile check.
- `base_quickcheck` for "for every X, Y holds". Default 20 trials; `XPORT_QC=thorough` for 500, `XPORT_QC=N` for N. Draw a seed so failures replay and shrink.
- Cross-boundary checks are small and batched: one compiler or `Rscript` call checks several things.

## The test kit (`testkit/`)

`testkit/qc` is the one place tests share: `Qc` (the property driver, `testkit_qc`). It imports nothing else in this repository; only tests may use it (`test_boundaries` checks).

## No legacy paths

Remove superseded code instead of keeping flags or fallbacks for it.

## Style

- OCaml: `ocamlformat` (`dune fmt`).
- C and C++: LLVM's clang-format 21 with `.clang-format`. C uses the WebKit-derived style (tabs); C++ uses LLVM style with the same indentation. Both use a 100-column limit. Mark C headers with `/* clang-format Language: C */`.
- Prefer explicit names over abbreviations, small single-purpose functions, and obvious ownership and lifetimes in C.
