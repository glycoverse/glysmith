.evaluate_node <- function(node, wire, group_col) {
  tryCatch(
    .connected_node(node, wire, group_col),
    error = .node_failure
  )
}

.node_failure <- function(e) {
  list(status = "failed", reason = conditionMessage(e))
}

.run_nodes <- function(
  nodes,
  results,
  group_col,
  workers,
  quiet,
  on_progress,
  pool,
  keys,
  auto,
  use_cache
) {
  cached <- names(nodes) %in% names(results)
  progress <- function(index, status, reason = NULL) {
    if (!is.null(on_progress)) {
      node <- nodes[[index]]
      on_progress(c(
        list(id = node$id, index = index, total = length(nodes)),
        .node_metadata(node),
        list(status = status, reason = reason),
        if (use_cache) list(cached = cached[[index]])
      ))
    }
  }

  # Cached producers form a prefix of each route. Keep the original indices
  # for progress and random seeds, even when only one branch needs work.
  for (index in which(cached)) {
    progress(index, "success")
  }
  if (all(cached)) {
    return(results)
  }
  parents <- purrr::map_chr(nodes, "parent")
  children <- split(which(!cached), parents[!cached])
  ready <- which(!cached & parents %in% names(results))
  # Each active subtree contains at least one distinct leaf.
  workers <- min(workers, sum(!cached & !names(nodes) %in% parents))
  running <- list()
  parallel <- FALSE
  started <- numeric(length(nodes))
  if (use_cache) {
    cache_keys <- vector("list", length(nodes))
  }
  seen <- pool$seen
  if (auto || workers > 1L) {
    # Assign seeds by index, before completion order can affect dispatch.
    rng <- RNGkind()
    seeds <- sample.int(.Machine$integer.max, length(nodes))
    if (auto) settings <- sample.int(.Machine$integer.max, length(nodes))
  }
  if (workers > 1L) {
    if (is.null(pool)) {
      pool <- forge_pool(workers)
      on.exit(close_pool(pool), add = TRUE)
    } else {
      # On a callback error or interrupt, cancel this analysis only.
      on.exit(if (length(running)) mirai::stop_mirai(running), add = TRUE)
    }
  }

  start_node <- function(node, wire, index) {
    # Lazy constructor arguments can themselves draw random values. Resolve
    # them under the same seed locally and remotely, before the step's draw.
    if (auto) {
      node$step <- withr::with_seed(settings[[index]], .worker_step(node$step))
    }
    if (!parallel) {
      if (!auto) {
        return(.evaluate_node(node, wire, group_col))
      }
      return(withr::with_seed(
        seeds[[index]],
        .evaluate_node(node, wire, group_col)
      ))
    }
    if (!auto) {
      node$step <- .worker_step(node$step)
    }
    .submit_node(node, wire, group_col, seeds[[index]], rng, pool$profile)
  }

  while (length(ready) || length(running)) {
    # Run the shared prefix here while workers load packages asynchronously.
    if (!parallel && workers > 1L && length(ready) > 1L) {
      .await_pool(pool)
      parallel <- TRUE
    }
    if (length(ready) && length(running) < workers) {
      index <- ready[[1L]]
      ready <- ready[-1L]
      node <- nodes[[index]]
      parent <- results[[node$parent]]
      if (is.null(parent$output)) {
        res <- list(status = "blocked", reason = parent$reason)
      } else {
        progress(index, "running")
        # A file or filter binding could change while a worker is running.
        # Capture its input before dispatch, never on collecting the result.
        if (use_cache) {
          cache_keys[index] <- list(.cache_key(node$step, parent))
        }
        started[[index]] <- proc.time()[["elapsed"]]
        res <- tryCatch(
          start_node(node, parent$output, index),
          error = .node_failure
        )
        if (parallel && mirai::is_mirai(res)) {
          running[[node$id]] <- res
          next
        }
      }
    } else {
      done <- mirai::race_mirai(running, .compute = pool$profile)
      index <- match(names(running)[[done]], names(nodes))
      node <- nodes[[index]]
      res <- running[[done]]$data
      running[[done]] <- NULL
      if (mirai::is_error_value(res)) {
        res <- list(status = "failed", reason = as.character(res))
      }
    }

    if (res$status == "success") {
      elapsed <- proc.time()[["elapsed"]] - started[[index]]
      kind <- "local"
      if (parallel) {
        id <- node$step$id
        kind <- paste0(if (id %in% seen) "warm" else "first", workers)
        pool$seen <- union(pool$seen, id)
      }
      # Avoid walking the full object graph while recording ordinary runs.
      mb <- 8 * prod(dim(results[[node$parent]]$output$exp)) / 1e6
      if (!parallel || workers <= 4L) {
        .auto_record(keys[[index]], elapsed, res, kind, mb)
      }
      if (use_cache) res$key <- cache_keys[[index]]
    }
    results[[node$id]] <- res
    progress(index, res$status, res$reason)
    if (!quiet && res$status != "success") {
      cli::cli_alert_info(
        "{node$id} {node$step$signature} {res$status}: {res$reason}"
      )
    }
    # New children take priority, preserving depth-first serial traversal.
    ready <- c(children[[node$id]], ready)
  }
  results
}
