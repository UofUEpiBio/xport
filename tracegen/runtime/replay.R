xp_replay <- new.env()
xp_replay$failures <- character()
xp_replay$uncalled <- list()

# Remembered as well as raised: an error inside a callback can be caught on the way out.
xp_mismatch <- function(...) {
  message <- paste0(...)
  xp_replay$failures <- c(xp_replay$failures, message)
  stop(message, call. = FALSE)
}

xp_plain <- function(x) {
  attr(x, "value") <- NULL
  if (is.list(x)) lapply(unclass(x), xp_plain) else x
}

xp_show <- function(x) paste(deparse(x, nlines = 5L), collapse = " ")

xp_same <- function(actual, expected, where) {
  actual <- xp_plain(actual)
  if (!identical(actual, expected)) {
    xp_mismatch(where, ": expected ", xp_show(expected), ", got ", xp_show(actual))
  }
}

xp_length <- function(actual, expected, where) {
  if (length(actual) != expected) {
    xp_mismatch(where, ": expected ", expected, " elements, got ", length(actual))
  }
}

xp_fails <- function(expr, kind, type_name, text, where) {
  error <- tryCatch({
    expr
    NULL
  }, error = function(e) e)

  if (is.null(error)) {
    xp_mismatch(where, ": expected an error of kind ", kind)
  }

  if (!inherits(error, paste0("xport_error_", kind)) || !identical(error$type_name, type_name) ||
      (nzchar(text) && !grepl(text, conditionMessage(error), fixed = TRUE))) {
    xp_mismatch(where, ": expected ", kind, " '", text, "', got '", conditionMessage(error), "'")
  }
}

xp_stub <- function(name, ...) {
  calls <- list(...)
  used <- 0L
  xp_replay$uncalled[[name]] <- function() length(calls) - used

  function(...) {
    used <<- used + 1L
    if (used > length(calls)) {
      xp_mismatch(name, ": called more often than recorded")
    }

    calls[[used]](...)
  }
}

xp_release <- function(name, envir = parent.frame()) {
  if (exists(name, envir = envir)) {
    rm(list = name, envir = envir)
  }

  invisible(gc())
}

xp_finish <- function() {
  invisible(gc())
  for (name in names(xp_replay$uncalled)) {
    left <- xp_replay$uncalled[[name]]()
    if (left > 0L) {
      xp_replay$failures <- c(xp_replay$failures, paste0(name, ": ", left, " recorded calls never happened"))
    }
  }

  if (length(xp_replay$failures)) {
    stop(paste(c("replay failed", xp_replay$failures), collapse = "\n"), call. = FALSE)
  }
}
