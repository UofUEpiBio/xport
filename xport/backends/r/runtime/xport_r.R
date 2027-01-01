.xp_ptr <- function(x) {
  if (inherits(x, "R6")) .subset2(x, ".ptr") else x
}

.xp_wrap <- function(generator, handle) {
  if (is.null(handle)) NULL else generator$new(.handle = handle)
}

# TODO(liv): this signature cache came from when scoring ran as R closures. Scoring is a C call now, and
# it is unclear whether the cache is still worth its complexity for speed.
.xp_tables <- new.env(parent = emptyenv())

.xp_table <- function(id, build) {
  table <- .xp_tables[[id]]
  if (is.null(table)) {
    spec <- build()
    arity <- vapply(spec$candidates, function(candidate) length(candidate$formals), 0L)
    table <- list(candidates = spec$candidates,
                  by_arity = split(seq_along(spec$candidates), arity),
                  cacheable = spec$cacheable && any(duplicated(arity)),
                  cache = new.env(parent = emptyenv()))

    assign(id, table, envir = .xp_tables)
  }

  table
}

.xp_sketch <- function(x) {
  if (is.null(x)) {
    return("N")
  }

  n <- length(x)
  na <- if (!is.atomic(x)) {
    FALSE
  } else if (typeof(x) == "double") {
    anyNA(x) && any(is.na(x) & !is.nan(x))
  } else {
    anyNA(x)
  }

  paste(typeof(x), paste(oldClass(x), collapse = "/"), !is.null(dim(x)), if (n > 1L) 2L else n, na)
}

.xp_signature <- function(args, supplied, read_only) {
  paste(read_only, paste(supplied, collapse = ","),
        paste(vapply(args, .xp_sketch, ""), collapse = ","), sep = "|")
}

.xp_arrange <- function(supplied, formals) {
  positions <- match(supplied, formals)
  named <- nzchar(supplied)
  if (anyNA(positions[named]) || anyDuplicated(positions[named])) {
    return(NULL)
  }

  positions[!named] <- setdiff(seq_along(formals), positions[named])
  match(seq_along(formals), positions)
}

.xp_cost <- function(scorers, values) {
  total <- 0
  for (j in seq_along(scorers)) {
    cost <- scorers[[j]](values[[j]])
    if (cost == Inf) {
      return(Inf)
    }

    total <- total + cost
  }

  total
}

.xp_overload <- function(label, args, table, invoke, receiver = NULL) {
  read_only <- isTRUE(attr(receiver, "xport_read_only", exact = TRUE))
  supplied <- names(args)
  if (!is.null(supplied) && !any(nzchar(supplied))) {
    supplied <- NULL
  }

  key <- NULL
  if (table$cacheable) {
    key <- .xp_signature(args, supplied, read_only)
    hit <- table$cache[[key]]
    if (!is.null(hit)) {
      return(do.call(invoke(hit$index), unname(args[hit$order])))
    }
  }

  candidates <- table$candidates
  scores <- rep.int(Inf, length(candidates))
  orders <- vector("list", length(candidates))
  const_twins <- logical(length(candidates))
  positional <- seq_along(args)
  for (i in table$by_arity[[as.character(length(args))]]) {
    candidate <- candidates[[i]]
    if (read_only && candidate$receiver == 1L) {
      next
    }

    order <- if (is.null(supplied)) positional else .xp_arrange(supplied, candidate$formals)
    if (is.null(order)) {
      next
    }

    scores[i] <- .xp_cost(candidate$scorers, unname(args[order]))
    const_twins[i] <- candidate$receiver == -1L
    orders[[i]] <- order
  }

  best <- which(is.finite(scores) & scores == min(scores))
  if (!read_only) {
    best <- best[!const_twins[best]]
  }

  if (length(best) != 1L) {
    reason <- if (length(best)) "ambiguous overload" else "no matching overload"
    .xp_invalid_argument(paste0(label, "(): ", reason))
  }

  if (!is.null(key) && length(table$cache) < 256L) {
    assign(key, list(index = best, order = orders[[best]]), envir = table$cache)
  }

  do.call(invoke(best), unname(args[orders[[best]]]))
}

.xp_map_optional <- function(x, map) {
  if (is.null(x)) NULL else map(x)
}

.xp_map_members <- function(x, maps) {
  if (!is.list(x)) {
    return(x)
  }

  fields <- names(maps)
  if (is.null(fields)) {
    fields <- seq_along(maps)
  }

  for (i in intersect(fields, if (is.character(fields)) names(x) else seq_along(x))) {
    if (is.function(maps[[i]])) {
      x[i] <- list(maps[[i]](x[[i]]))
    }
  }

  x
}

.xp_map_variant <- function(x, maps) {
  if (!is.list(x) || length(x) != 2L || !setequal(names(x), c("index", "value"))) {
    return(x)
  }

  i <- x$index
  if (is.integer(i) && length(i) == 1L && !is.na(i) && 1L <= i && i <= length(maps) &&
      is.function(maps[[i]])) {
    x["value"] <- list(maps[[i]](x$value))
  }

  x
}

.xp_wrap_callback <- function(fn, map_arguments, map_result) {
  if (!is.function(fn)) {
    return(fn)
  }

  force(map_arguments)
  force(map_result)
  function(...) {
    args <- list(...)
    if (!is.null(map_arguments)) {
      args <- map_arguments(args)
    }

    result <- do.call(fn, args)
    if (is.null(map_result)) {
      result
    } else {
      map_result(result)
    }
  }
}

.xp_callback <- function(handle, routine, arity, library, map_arguments = NULL, map_result = NULL) {
  if (is.null(handle)) {
    return(NULL)
  }

  force(routine)
  force(library)
  force(map_arguments)
  force(map_result)
  function(...) {
    if (nargs() != arity) {
      .xp_invalid_argument("incorrect callback arity")
    }

    if (is.null(map_arguments)) {
      result <- .Call(routine, handle, ..., PACKAGE = library)
    } else {
      args <- map_arguments(list(...))
      result <- do.call(".Call", c(list(routine, handle), unname(args), list(PACKAGE = library)))
    }

    if (is.null(map_result)) {
      result
    } else {
      map_result(result)
    }
  }
}

.xp_overrides <- function(overrides, methods) {
  if (!is.null(overrides) && (!is.list(overrides) ||
      (length(overrides) && (is.null(names(overrides)) ||
       anyDuplicated(names(overrides)) || !all(names(overrides) %in% methods))))) {
    .xp_invalid_argument("overrides must be a named list of virtual methods")
  }

  result <- setNames(vector("list", length(methods)), paste0(".override.", methods))
  if (length(overrides)) {
    result[paste0(".override.", names(overrides))] <- overrides
  }

  result
}

.xp_invalid_argument <- function(message) {
  stop(structure(list(message = message, call = NULL, type_name = ""),
                 class = c("xport_error_invalid_argument", "xport_error", "error", "condition")))
}
