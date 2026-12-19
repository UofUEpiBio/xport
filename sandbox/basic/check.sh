#!/bin/sh
set -eu
root=$(cd "$(dirname "$0")/../.." && pwd)
here=$root/sandbox/basic
xport=${XPORT:-$root/_build/default/xport/bin/xport.exe}
frontend=${XPORT_CXX:-$root/_build/cxx/xport-frontend-cxx}
work=$(mktemp -d "${TMPDIR:-/tmp}/xport-slice.XXXXXX")
trap 'rm -rf "$work"' EXIT
cd "$work"

set -- --config "$here/basic.toml" --set frontend.exe="$frontend" --set output.emit_gad=true
"$xport" gen "$@" > out.tar
"$xport" gen "$@" | cmp - out.tar || { echo "FAIL: the archive is not deterministic"; exit 1; }
mkdir out && tar -xf out.tar -C out
for f in gad.cbor gad.sexp runtime/xport_abi.h runtime/export/xport.h runtime/export/xport_cxx.hpp runtime/import/xport_r.h export/xp_basic.h export/xp_basic.cpp r/NAMESPACE r/R/00-xport-runtime.R r/R/basic.R r/src/basic_shim.c; do
	[ -f "out/$f" ] || { echo "FAIL: the archive lacks $f"; exit 1; }
done
"$xport" dump-gad out/gad.cbor | cmp - out/gad.sexp
"$xport" annotation-header | cmp - out/runtime/export/xport.h
"$xport" explain --gad out/gad.cbor basic::Reading | grep -F 'decided by: inline (annotated as a value aggregate)'
"$xport" explain --gad out/gad.cbor basic::Counter::view | grep -F 'borrowed from the object it came from'
"$xport" explain --gad out/gad.cbor basic::Counter > counter.txt
grep -F 'extract value: basic::Counter::snapshot' counter.txt
grep -F 'reconstruct from value: basic::counter_from_reading' counter.txt

# The provider is built as part of the shared library, with the header (the user's build system's job).
cp out/export/* out/r/src/* .
PKG_CPPFLAGS="-I. -Iout/runtime -Iout/runtime/export -Iout/runtime/import -I$here" PKG_CXXFLAGS="-std=c++20" R CMD SHLIB -o basic.so xp_basic.cpp basic_shim.c > build.log 2>&1 || { cat build.log; exit 1; }

cat > check.R <<'RSCRIPT'
dyn.load("basic.so")
options(warn = 2)
source("out/r/R/00-xport-runtime.R")
source("out/r/R/basic.R")
source(file.path(commandArgs(trailingOnly = TRUE)[1], "methods.R"))
stopifnot(grepl("useDynLib(basic, .registration = TRUE)", readLines("out/r/NAMESPACE"), fixed = TRUE)[2])
stopifnot(identical(basic_add(2, 3.5), 5.5))
stopifnot(identical(basic_add(1L, 2L), 3))          # integers widen
stopifnot(identical(basic_count(), 42L))
e <- tryCatch(basic_add("x", 1), error = function(e) e)
stopifnot(inherits(e, "xport_error_invalid_argument"), inherits(e, "xport_error"), grepl("argument 'a'", conditionMessage(e)))
e <- tryCatch(basic_add(NA_real_, 1), error = function(e) e)
stopifnot(inherits(e, "xport_error"), grepl("must not be NA", conditionMessage(e)))
e <- tryCatch(basic_add(c(1, 2), 1), error = function(e) e)
stopifnot(grepl("single value", conditionMessage(e)))
e <- tryCatch(basic_fail(), error = function(e) e)
stopifnot(inherits(e, "xport_error_exception"), grepl("boom", conditionMessage(e)), grepl("runtime_error", e$type_name))
stopifnot(identical(basic_flip(TRUE), FALSE))
e <- tryCatch(basic_scale(3.5), error = function(e) e)
stopifnot(grepl("whole number", conditionMessage(e)))
stopifnot(identical(basic_scale(3), 6L))
stopifnot(identical(basic_kind(1L), "int"), identical(basic_kind(1.5), "double"))
stopifnot(identical(basic_kind(3), "double"), identical(basic_kind("a"), "string"))
e <- tryCatch(basic_kind(TRUE), error = identity)
stopifnot(inherits(e, "xport_error"), grepl("no matching overload", conditionMessage(e)))
for (bad in list(function() basic_double_rows(list(1:2, "x")),
                 function() basic_label_counts(c("Visits", NA)),
                 function() basic_double_rows(matrix(list(1, 2), 1)))) {
  e <- tryCatch(bad(), error = identity)
  stopifnot(inherits(e, "xport_error_invalid_argument"))
}
stopifnot(identical(basic_apply_twice(function(v) v + 1L, 3L), 5L))
stopifnot(identical(basic_apply_twice(function(v) v * 2, 3L), 12L))
stopifnot(identical(basic_join_labels(function(s) paste0("<", s, ">"), c("a", "b")), "<a><b>"))
e <- tryCatch(basic_apply_twice(function(v) stop("from R"), 1L), error = identity)
stopifnot(inherits(e, "error"), grepl("from R", conditionMessage(e)))
e <- tryCatch(basic_apply_twice(function(v) "x", 1L), error = identity)
stopifnot(inherits(e, "xport_error"))
stopifnot(identical(basic_apply_twice(NULL, 1L) |> tryCatch(error = function(e) "none"), "none"))
stopifnot(identical(basic_adjust(function(v) list(arg1 = v + 1L), 5L), 6L))
stopifnot(identical(basic_tens(3L), 60L))
e <- tryCatch(basic_tens(0L), error = identity)
stopifnot(inherits(e, "xport_error_constraint"), grepl("basic::tens(): argument 'n' violates", conditionMessage(e), fixed = TRUE))
e <- tryCatch(basic_tens(6L), error = identity)
stopifnot(inherits(e, "xport_error_result_constraint"), grepl("the result violates", conditionMessage(e)))

counter <- basic_Counter$new(2L, "Café")
stopifnot(identical(counter$change(NA_integer_), 3L))
counter$label <- "Visits"
reading <- counter$snapshot()
stopifnot(inherits(reading, "basic.basic_Reading"))
stopifnot(identical(unclass(reading), list(label = "Visits", value = 3L, mode = structure("Manual", value = 0L))))
stopifnot(identical(reading, basic_Reading("Visits", 3, "Manual")))
e <- tryCatch(basic_Reading("Visits", 3.5, "Manual"), error = identity)
stopifnot(inherits(e, "xport_error_invalid_argument"))
stopifnot(grepl("<basic.basic_Reading>", capture.output(print(reading))[1], fixed = TRUE))
stopifnot(identical(summary(reading), list(label = "Visits", value = 3L, mode = "Manual")))
registrations <- parseNamespaceFile("r", "out")$S3methods
stopifnot(any(registrations[, 1] == "print" & registrations[, 2] == "basic.basic_Reading"))
restored <- basic_counter_from_reading(reading)
stopifnot(identical(restored$snapshot(), reading))
restored$release()
e <- tryCatch(restored$snapshot(), error = identity)
stopifnot(inherits(e, "xport_error_null_deref"), grepl("released", conditionMessage(e)))
e <- tryCatch(basic_counter_from_reading(basic_Reading("Visits", 3L, "Automatic")), error = identity)
stopifnot(inherits(e, "xport_error_exception"), identical(e$type_name, "std::invalid_argument"))
stopifnot(identical(basic_describe(reading), list("Visits", 3L)))
stopifnot(identical(basic_format(3L), "3"), identical(basic_format("Visits"), "Visits"))
stopifnot(identical(basic_increment(3L), list(value = 4L)))
stopifnot(identical(basic_increment(NULL), list(value = NA_integer_)))

view <- counter$view()
e <- tryCatch({ view$value <- 99L }, error = identity)
stopifnot(inherits(e, "xport_error_invalid_argument"))
rm(counter)
invisible(gc())
stopifnot(identical(view$value, 3L))
view$release()
source(file.path(commandArgs(trailingOnly = TRUE)[1], "collections.R"))
cat("ok: R sandbox example\n")
RSCRIPT
Rscript check.R "$here"
