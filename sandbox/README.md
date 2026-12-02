# sandbox

Things to run by hand or end to end, kept out of the packages' unit tests (which must stay small and fast). Run `make build` at the repo root first.

- `make <dir>` runs xport on `<dir>/<dir>.toml` and extracts the archive into `out/<dir>/`. `make` generates every example.
- `basic/` demonstrates scalars, UTF-8 strings, structs, enums, optionals, variants, pairs, nullable in/out parameters, typed errors, and R6 handles. `basic/check.sh` builds the generated bindings with R's toolchain and calls them from R. It requires the R package `R6` and also runs as part of the root `make test`.
- `epiworld/` binds the epiworld 1.0.0 header. Run `sh sandbox/epiworld/check.sh` to generate, compile, and exercise the R bindings in strict mode.

Run these commands from the repository root after building:

```sh
make -C sandbox basic
less sandbox/out/basic/gad.sexp
_build/default/xport/bin/xport.exe explain --gad sandbox/out/basic/gad.cbor basic::Counter::view
sandbox/basic/check.sh
```

The sandbox Makefile enables GAD export for every example. When running `xport gen` directly, pass `--set output.emit_gad=true` to include both `gad.cbor` and the readable `gad.sexp` in the tar stream.

With the generated bindings loaded in R, create a counter, increment it by the default step, and read its snapshot. When sourcing the example directly, load `R/00-xport-runtime.R` before `R/basic.R`.

```r
counter <- basic_Counter$new(2L, "Visits")
counter$change(NA_integer_)        # 3
reading <- counter$snapshot()      # S3 value with label, value, and mode
summary(reading)                    # handwritten method in basic/methods.R
restored <- basic_counter_from_reading(reading)
restored$release()
view <- counter$view()             # read-only borrowed handle
rm(counter)
invisible(gc())
view$value                         # 3, with the parent still alive
view$release()
```

`basic.h` annotates `Reading` as a value. `basic.toml` declares how to extract it from and reconstruct a `Counter`, and enables S3 for values. Load `basic/methods.R` alongside the generated bindings to use the handwritten summary method.

Generation fails if the C++ frontend or R backend cannot bind a selected declaration.
To inspect partial bindings, pass `--set output.allow_partial=true` to `xport gen`,
or set `allow_partial = true` under `[output]` in a local config. Unsupported
declarations are then reported as warnings. To run the epiworld smoke test
with this opt-in, use:

```sh
XPORT_FLAGS='--set output.allow_partial=true' sh sandbox/epiworld/check.sh
```


In R, ambiguous variants carry their one-based alternative index and payload in
`list(index = 1L, value = ...)`. Variants with distinguishable alternatives
continue to use the R value directly.
