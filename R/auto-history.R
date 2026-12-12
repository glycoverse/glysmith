# Session-local timings only. Never retain an experiment, a step closure or
# the contents of a filter expression in the history.
.auto_history <- new.env(parent = emptyenv())

.auto_keys <- function(nodes, exp) {
  # Bound the sample and avoid realizing delayed assays just for planning.
  x <- SummarizedExperiment::assay(exp, withDimnames = FALSE)
  missing <- if (is.matrix(x) && is.numeric(x) && length(x)) {
    i <- seq.int(1, length(x), length.out = min(length(x), 4096L))
    sum(is.na(x[i]))
  }
  groups <- SummarizedExperiment::colData(exp)[["group"]]
  keys <- c(
    root = rlang::hash(list(
      class(exp),
      dim(exp),
      tabulate(as.factor(groups)),
      missing
    ))
  )
  for (node in nodes) {
    step <- node$step
    # Reuse estimates across seeds without evaluating constructor arguments.
    signature <- step$signature
    if (
      startsWith(step$id, "impute_") && grepl("seed =", signature, fixed = TRUE)
    ) {
      args <- tryCatch(as.list(str2lang(signature)), error = function(e) NULL)
      if (length(args)) {
        args$seed <- NULL
        signature <- args
      }
    }
    # Include the upstream transformations, independent of route names and
    # node indices. A subset and its unfiltered input need distinct costs.
    keys[[node$id]] <- rlang::hash(list(
      keys[[node$parent]],
      step$id,
      signature,
      step$packages
    ))
  }
  unname(keys[-1L])
}

.auto_record <- function(key, elapsed, result, kind, input_mb) {
  if (result$status != "success") {
    return(invisible(NULL))
  }
  records <- .auto_history$records
  entry <- records[[key]]
  entry[[kind]] <- utils::tail(c(entry[[kind]], elapsed), 5L)
  entry$plots <- length(result$plots) > 0L
  entry$input_mb <- input_mb
  # Move a refreshed entry to the end before evicting the oldest keys.
  records[[key]] <- NULL
  records[[key]] <- entry
  .auto_history$records <- utils::tail(records, 256L)
  invisible(NULL)
}

.auto_estimate <- function(nodes, exp, pool, keys) {
  if (!length(nodes)) {
    return(list(
      workers = 1L,
      reason = "all steps cached",
      serial = 0,
      parallel = NA_real_,
      saving = 0
    ))
  }
  parents <- match(purrr::map_chr(nodes, "parent"), names(nodes), nomatch = 0L)
  history <- lapply(keys, function(key) .auto_history$records[[key]])
  recent <- function(entry, field) {
    if (!length(entry[[field]])) {
      return(NA_real_)
    }
    stats::median(entry[[field]])
  }
  duration <- vapply(history, recent, 0, field = "local")
  # Don't inspect resources or measure the entire input when there is
  # no opportunity to parallelize, or no serial baseline to compare with.
  if (!anyDuplicated(parents) || anyNA(duration)) {
    return(.auto_plan(parents, duration, 1L, 0))
  }
  setup <- .auto_setup(pool)
  input_mb <- .auto_input_mb(exp)
  limit <- .auto_limit(nodes, exp, pool, input_mb)
  # A first use can include loading large optional packages. Keep those
  # observations separate from steady state and match the concurrency.
  ids <- purrr::map_chr(nodes, c("step", "id"))
  first <- !ids %in% pool$seen
  remote <- matrix(NA_real_, length(nodes), 3L)
  for (k in 2:4) {
    for (kind in c("first", "warm")) {
      take <- if (kind == "first") first else !first
      remote[take, k - 1L] <- vapply(
        history[take],
        recent,
        0,
        field = paste0(kind, k)
      )
    }
  }
  # Plot environments can dominate transfer costs. Require an observed
  # round trip before estimating savings for a plot-producing step.
  plots <- vapply(history, function(x) isTRUE(x$plots), TRUE)
  remote[plots & is.na(remote)] <- Inf
  size <- vapply(history, function(x) x$input_mb %||% 0, 0)
  size[parents == 0L] <- input_mb
  .auto_plan(parents, duration, limit, size, setup, remote)
}

# A new pool pays the full startup cost. An existing pool may still be
# initializing, or may have finished loading while we ran local steps.
.auto_setup <- function(pool) {
  setup <- .auto_history$setup %||% c(spawn = 0.5, init = 8, close = 0.25)
  if (is.null(pool)) {
    return(setup)
  }
  if (
    !length(pool$setup) || !any(vapply(pool$setup, mirai::unresolved, TRUE))
  ) {
    return(NULL)
  }
  setup[c("spawn", "close")] <- 0
  setup["init"] <- max(
    0,
    setup["init"] - (as.numeric(Sys.time()) - pool$launched)
  )
  setup
}
