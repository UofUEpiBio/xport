source(file.path(Sys.getenv("XPORT_RUNTIME", "xport/backends/r/runtime"), "xport_r.R"))

num <- function(x) {
  if (is.numeric(x) && length(x) == 1L && !is.na(x)) 0 else Inf
}

chr <- function(x) {
  if (is.character(x) && length(x) == 1L && !is.na(x)) 0 else Inf
}

calls <- 0L
counting <- function(x) {
  calls <<- calls + 1L
  num(x)
}

spec <- function(cacheable) {
  function() {
    list(
      cacheable = cacheable,
      candidates = list(
        list(formals = c("a", "b"), scorers = list(num, chr), receiver = 0L),
        list(formals = c("a", "b"), scorers = list(chr, counting), receiver = 0L),
        list(formals = "a", scorers = list(num), receiver = 0L)))
  }
}

invoke <- function(i) {
  switch(i, function(a, b) "num,chr", function(a, b) "chr,num", function(a) "num")
}

run <- function(table, ...) {
  .xp_overload("f", list(...), table, invoke)
}

for (cacheable in c(FALSE, TRUE)) {
  table <- .xp_table(paste0("t", cacheable), spec(cacheable))
  stopifnot(run(table, 1) == "num",
            run(table, 1, "x") == "num,chr",
            run(table, "x", 2) == "chr,num",
            run(table, b = "x", a = 1) == "num,chr",   # names reorder the values
            run(table, "x", b = 2) == "chr,num")       # a positional fills the free formal
  stopifnot(inherits(tryCatch(run(table, "x"), error = identity), "xport_error"),
            inherits(tryCatch(run(table, 1, 2, 3), error = identity), "xport_error"),
            inherits(tryCatch(run(table, a = 1, c = "x"), error = identity), "xport_error"))
}

calls <- 0L
stopifnot(run(.xp_table("t1", spec(TRUE)), "x", 2) == "chr,num")
calls <- 0L
invisible(.xp_overload("f", list(1, 2), list(candidates = list(list(formals = c("a", "b"),
  scorers = list(chr, counting), receiver = 0L)), by_arity = list(`2` = 1L), cacheable = FALSE),
  function(i) function(a, b) NULL) |> tryCatch(error = identity))

stopifnot(calls == 0L)

table <- .xp_table("t1", spec(TRUE))
before <- length(table$cache)
invisible(run(table, 3, "y")); invisible(run(table, 4, "z"))
stopifnot(length(table$cache) == before + 1L)
calls <- 0L
invisible(run(table, "x", 5L)); invisible(run(table, "x", 6L))
stopifnot(calls == 1L)               # the second call was a cache hit and did not score
stopifnot(!.xp_table("t0", spec(FALSE))$cacheable)

by_type <- c(logical = Inf, integer = 1, double = 2)
for (x in list(1:3, c(1, NaN), integer(), c(TRUE, FALSE), "s")) {
  slow <- .xp_collection_score(x, "numeric", FALSE, NULL, function(e) by_type[[typeof(e)]])
  fast <- .xp_collection_score(x, "numeric", FALSE, NULL, function(e) stop("scored"), by_type)
  stopifnot(identical(slow, fast))
}

# A real NA element is rejected by the element scorer, so it must reach it.
na_score <- function(e) {
  if (is.na(e)) Inf else 0
}

stopifnot(.xp_collection_score(c(1, NA), "numeric", FALSE, NULL, na_score, by_type) == Inf)
cat("ok: R overload runtime\n")
