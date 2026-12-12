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
  exp,
  group_col,
  workers,
  quiet,
  on_progress,
  pool,
  keys,
  auto
) {
  parents <- purrr::map_chr(nodes, "parent")
  children <- split(seq_along(nodes), parents)
  # Each active subtree contains at least one distinct leaf.
  workers <- min(workers, sum(!names(nodes) %in% parents))
  running <- list()
  parallel <- FALSE
  started <- numeric(length(nodes))
  input_mb <- list(root = .auto_input_mb(exp))
  if (auto || workers > 1L) {
    # Assign seeds by index, before completion order can affect dispatch.
    rng <- RNGkind()
    seeds <- sample.int(.Machine$integer.max, length(nodes))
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

  progress <- function(index, status, reason = NULL) {
    if (!is.null(on_progress)) {
      node <- nodes[[index]]
      on_progress(c(
        list(id = node$id, index = index, total = length(nodes)),
        .node_metadata(node),
        list(status = status, reason = reason)
      ))
    }
  }

  results <- list(root = list(output = list(exp = exp)))
  ready <- children[["root"]]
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
        started[[index]] <- proc.time()[["elapsed"]]
        if (!parallel) {
          res <- if (auto) {
            withr::with_seed(
              seeds[[index]],
              .evaluate_node(node, parent$output, group_col)
            )
          } else {
            .evaluate_node(node, parent$output, group_col)
          }
        } else {
          res <- tryCatch(
            .submit_node(
              node,
              parent$output,
              group_col,
              seeds[[index]],
              rng,
              pool$profile
            ),
            error = .node_failure
          )
          if (mirai::is_mirai(res)) {
            running[[node$id]] <- res
            next
          }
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
      if (is.null(input_mb[[node$parent]])) {
        input_mb[[node$parent]] <- .auto_input_mb(
          results[[node$parent]]$output$exp
        )
      }
      .auto_record(
        keys[[index]],
        elapsed,
        res,
        parallel,
        input_mb[[node$parent]]
      )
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
