stopifnot(identical(basic_cumulative_totals(c(1.5, 2, 4)), c(1.5, 3.5, 7.5)))
stopifnot(identical(basic_ordered_limits(c(8L, 2L)), c(2L, 8L)))
bad_extent <- tryCatch(basic_ordered_limits(8L), error = identity)
stopifnot(inherits(bad_extent, "xport_error_invalid_argument"))

samples <- c(2, 5, 8)
adjusted <- basic_apply_offset(samples, 0.5)
stopifnot(identical(adjusted, list(values = c(2.5, 5.5, 8.5))))
stopifnot(identical(samples, c(2, 5, 8)))

grid <- matrix(1:6, nrow = 2)
stopifnot(identical(basic_double_rows(grid), grid * 2L))
stopifnot(identical(basic_double_rows(list(1:2, 3L)), list(c(2L, 4L), 6L)))

counts <- basic_label_counts(c("Visits", "Sales", "Visits"))
stopifnot(identical(counts, list(list("Sales", 1L), list("Visits", 2L))))

stopifnot(identical(basic_record_latest(1:3, 4L), list(recent = 2:4)))

series <- basic_Samples$new(c(4, 9))
snapshot <- series$values()
series$append(16)
stopifnot(identical(series$values(), c(4, 9, 16)))
series$release()
stopifnot(snapshot[[2L]] == 9)
stopifnot(identical(writeBin(snapshot, raw()), writeBin(c(4, 9), raw())))
