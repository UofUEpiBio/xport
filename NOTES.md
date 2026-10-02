# scratch notes

- gdecl is imported from bindgen (parser/checker/printer) and dyb (value + codecs). Don't rewrite, adapt.
- evaluator in gdecl is dead weight here, drop it
- frontend: libclang? no, use clang tooling directly, RecursiveASTVisitor
- contracts: ownership / pointer / direction / exception / consume
- r backend: generate .R wrappers + .c glue, runtime header shared

TODO
- [ ] abi header
- [ ] extract.cpp
- [ ] gad schema
- [ ] figure out how to name overloads
- [x] abi header
- [ ] callbacks: who owns the closure?
- [ ] move abi/ and backends/cxx under xport/ once it builds
- shim_emit is getting huge, split by form?
