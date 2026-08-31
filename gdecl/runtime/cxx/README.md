# GDecl C++ runtime: TODO (not implemented)

Deferred by decision (D-20). The C++ side of GDecl (reader, `gdecl gen --lang cxx`, builder, validator) is a stub.
`gdecl gen --lang cxx` exits with a message pointing at D-20.

When it is built (plan §4.5 and Phase 1c):

- CBOR comes from an existing C++ library, vendored or fetched through CMake (D-21), not a hand-written codec.
  Candidates: nlohmann/json (has CBOR), jsoncons, libcbor. Pick one then; the wire format is in `docs/GDECL.md`.
- The runtime must read the same document form as the OCaml one: the untyped `Value` tree, the embedded schema sexp, the validator's exact messages (the OCaml tests in `gdecl/tests` are the reference).
- Still owed from the plan: the OCaml→CBOR→C++→SEXP→OCaml round trip (§4.6) and the OCaml/C++ evaluator agreement test.
