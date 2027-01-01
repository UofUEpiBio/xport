dll <- dyn.load("toy.so")
for (r in getDLLRegisteredRoutines(dll)$.Call) assign(r$name, r)
source("toy.R")

refused <- function(x, wanted) {
  said <- tryCatch({ echo(x); "nothing" }, error = conditionMessage)
  if (!grepl(wanted, said, fixed = TRUE)) stop("expected '", wanted, "', got: ", said)
}

rows <- data.frame(id = 1:2, score = c(1.5, 2), label = c("a", "é"), hue = c("Blue", "Red"), ok = c(TRUE, FALSE))
stopifnot(identical(echo(rows), rows))
stopifnot(identical(echo(rows[0, ]), rows[0, ]))
stopifnot(identical(echo(rows[5:1][, 5:1]), rows))
factors <- transform(rows, label = factor(label), hue = factor(hue))
stopifnot(identical(echo(factors), rows))
stopifnot(identical(echo(.mapply(list, rows, NULL)), rows))

refused(rows[-2], "must have a field named 'score'")
refused(cbind(rows, extra = 1), "must have 5 columns, not 6")
refused(transform(rows, id = factor(id)), "rows$id")
refused(transform(rows, id = c(1.5, 2)), "rows$id")
refused(transform(rows, label = 1:2), "rows$label")
refused(transform(rows, label = c("a", NA)), "rows$label")
refused(transform(rows, hue = c("Red", "Green")), "rows$hue")
refused(transform(rows, ok = c(TRUE, NA)), "rows$ok")

# strings R has not made yet, with a collection at every allocation
lazy <- rows
lazy$label <- as.character(1:2)
gctorture(TRUE)
out <- echo(lazy)
gctorture(FALSE)
stopifnot(identical(out$label, c("1", "2")))
