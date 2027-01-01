source(file.path(Sys.getenv("XPORT_RUNTIME"), "xport_r.R"))
dyn.load("toy.so")
for (routine in getDLLRegisteredRoutines("toy")$.Call) assign(routine$name, routine)
source("toy.R")

mine <- structure(class = c("mine", "error", "condition"), list(message = "custom", call = NULL))
fail <- function(x) stop(mine)
failure <- function(expr) tryCatch(expr, error = identity)

stopifnot(apply(function(x) x + 1, 1) == 2)

before <- returned()
stopifnot(identical(failure(apply(fail, 1)), mine), returned() == before + 1L)
stopifnot(identical(failure(echo(fail)(1)), mine))
stopifnot(identical(failure(apply(function(x) apply(fail, x), 1)), mine))
stopifnot(apply(function(x) tryCatch(apply(fail, x), mine = function(e) 7), 1) == 7)
stopifnot(identical(failure(apply_then(fail, function(y) recover(function(z) z, y), 1)), mine))
stopifnot(inherits(failure(apply(function(x) "a", 1)), "xport_error_invalid_argument"))

stopifnot(recover(fail, 1) == -1, inherits(failure(apply(3, 1)), "xport_error_invalid_argument"))

warned <- messaged <- FALSE
value <- withCallingHandlers(apply(function(x) { warning("w"); message("m"); x }, 1),
  warning = function(w) { warned <<- TRUE; invokeRestart("muffleWarning") },
  message = function(m) { messaged <<- TRUE; invokeRestart("muffleMessage") })
stopifnot(value == 1, warned, messaged)

# A restart or an interrupt goes through even when the provider recovers.
leave <- function(x) invokeRestart("out", 5)
stopifnot(withRestarts(apply(leave, 1), out = identity) == 5)
stopifnot(withRestarts(recover(leave, 1), out = identity) == 5)
interrupt <- function(x) { tools::pskill(Sys.getpid(), tools::SIGINT); Sys.sleep(5); x }
stopifnot(tryCatch(recover(interrupt, 1), interrupt = function(i) "interrupted") == "interrupted")

gctorture(TRUE)
tortured <- failure(apply(fail, 1))
gctorture(FALSE)
stopifnot(identical(tortured, mine))

for (i in 1:2000) failure(apply(fail, 1))
stopifnot(apply(function(x) x, 3) == 3)
