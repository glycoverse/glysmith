#' Reuse local R workers across analyses
#'
#' Start a pool once and pass it to successive [forge_analysis()] calls.
#' This saves startup time when comparing blueprints or rerunning an analysis
#' with different settings. Each call computes its own results unless you
#' also pass a [forge_cache()] to reuse unchanged steps.
#' Pass both `pool` and `workers = "auto"` to [forge_analysis()] to let
#' glysmith choose how many of the available workers to use for each call.
#'
#' @param workers Number of local R workers to start. Supply an integer of at
#'   least two. Requires the optional package `mirai` (>= 2.6.0).
#' @param pool A pool returned by `forge_pool()`.
#'
#' @details
#' Workers load glysmith and glyexp in the background. The first analysis
#' waits for initialization at its first split. Other packages load as needed.
#' Workers consume memory until you close the pool.
#'
#' Use a pool for one analysis at a time in the R session that created it.
#' Calling `close_pool()` twice is safe. Inside a function, use
#' `on.exit(close_pool(pool), add = TRUE)` to release workers even on error.
#'
#' @returns `forge_pool()` returns a `glysmith_pool` object. `close_pool()`
#'   stops its workers and returns `NULL` invisibly.
#' @examples
#' \dontrun{
#' pool <- forge_pool(2)
#' tryCatch({
#'   exp <- glyexp::real_experiment2
#'   a <- forge_analysis(exp, blueprint_default(), pool = pool)
#'   b <- forge_analysis(exp, blueprint_default(traits = TRUE), pool = pool)
#' }, finally = close_pool(pool))
#' }
#' @export
forge_pool <- function(workers = 2L) {
  workers <- checkmate::assert_int(workers, lower = 2L, coerce = TRUE)
  if (!rlang::is_installed("mirai (>= 2.6.0)")) {
    cli::cli_abort("Install {.pkg mirai} (>= 2.6.0) to run steps in parallel.")
  }

  # A private compute profile keeps other pools and the user's daemons intact.
  pool <- new.env(parent = emptyenv())
  class(pool) <- "glysmith_pool"
  pool$owner <- Sys.getpid()
  pool$workers <- workers
  pool$busy <- FALSE
  pool$profile <- basename(tempfile("glysmith_"))
  on.exit(.release_pool(pool))
  start <- proc.time()[["elapsed"]]
  mirai::daemons(workers, .compute = pool$profile)
  pool$spawn <- proc.time()[["elapsed"]] - start
  pool$launched <- as.numeric(Sys.time())
  pool$setup <- .initialize_workers(pool$profile, workers)
  reg.finalizer(pool, .release_pool, onexit = TRUE)
  on.exit(NULL)
  pool
}

#' @rdname forge_pool
#' @export
close_pool <- function(pool) {
  .check_pool(pool, closing = TRUE)
  .release_pool(pool)
}

.check_pool <- function(pool, closing = FALSE) {
  if (!is.environment(pool) || !inherits(pool, "glysmith_pool")) {
    cli::cli_abort("{.arg pool} must be created by {.fn forge_pool}.")
  }
  if (!identical(pool$owner, Sys.getpid())) {
    cli::cli_abort("This pool belongs to a different R session.")
  }
  if (pool$busy) {
    cli::cli_abort("This pool is already in use.")
  }
  if (!closing) {
    if (is.null(pool$profile)) {
      cli::cli_abort(
        "This pool is closed. Create a new one with {.fn forge_pool}."
      )
    }
    connections <- mirai::info(.compute = pool$profile)[["connections"]]
    if (!isTRUE(connections == pool$workers)) {
      cli::cli_abort(
        "Pool workers are unavailable. Close the pool and create a new one."
      )
    }
  }
}

.release_pool <- function(pool) {
  if (!is.null(pool$profile) && identical(pool$owner, Sys.getpid())) {
    start <- proc.time()[["elapsed"]]
    mirai::daemons(0, .compute = pool$profile)
    if (!is.null(pool$init)) {
      .auto_history$setup <- c(
        spawn = pool$spawn,
        init = pool$init,
        close = proc.time()[["elapsed"]] - start
      )
    }
    pool$profile <- NULL
    pool$setup <- NULL
  }
  invisible(NULL)
}

.await_pool <- function(pool) {
  if (!is.null(pool$setup)) {
    # A failed or interrupted initialization leaves no usable workers.
    on.exit(.release_pool(pool))
    ready <- .await_workers(pool$setup)
    pool$init <- max(0, ready - pool$launched)
    pool$setup <- NULL
    on.exit(NULL)
  }
}

#' @export
print.glysmith_pool <- function(x, ...) {
  state <- if (is.null(x$profile)) {
    "closed"
  } else if (x$busy) {
    "in use"
  } else {
    "open"
  }
  cat(sprintf("<glysmith_pool> %d workers (%s)\n", x$workers, state))
  invisible(x)
}
