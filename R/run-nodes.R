.evaluate_node <- function(node, wire, group_col) {
  tryCatch(
    .connected_node(node, wire, group_col),
    error = .node_failure
  )
}

.node_failure <- function(e) {
  list(status = "failed", reason = conditionMessage(e))
}

.run_nodes <- function(nodes, exp, group_col, workers, quiet, on_progress) {
  parents <- purrr::map_chr(nodes, "parent")
  children <- split(seq_along(nodes), parents)
  # Each active subtree contains at least one distinct leaf.
  workers <- min(workers, sum(!names(nodes) %in% parents))
  setup <- NULL
  if (workers > 1L) {
    if (!rlang::is_installed("mirai (>= 2.6.0)")) {
      cli::cli_abort(
        "Install {.pkg mirai} (>= 2.6.0) to run steps in parallel."
      )
    }
    # Assign seeds by index, before completion order can affect dispatch.
    rng <- RNGkind()
    seeds <- sample.int(.Machine$integer.max, length(nodes))
    profile <- basename(tempfile("glysmith_"))
    mirai::daemons(workers, .compute = profile)
    on.exit(mirai::daemons(0, .compute = profile), add = TRUE)
    setup <- .initialize_workers(profile, workers)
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
  running <- list()
  while (length(ready) || length(running)) {
    # Run the shared prefix here while workers load packages asynchronously.
    if (!is.null(setup) && length(ready) > 1L) {
      .await_workers(setup)
      setup <- NULL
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
        if (workers == 1L || !is.null(setup)) {
          res <- .evaluate_node(node, parent$output, group_col)
        } else {
          res <- tryCatch(
            .submit_node(
              node,
              parent$output,
              group_col,
              seeds[[index]],
              rng,
              profile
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
      done <- mirai::race_mirai(running, .compute = profile)
      index <- match(names(running)[[done]], names(nodes))
      node <- nodes[[index]]
      res <- running[[done]]$data
      running[[done]] <- NULL
      if (mirai::is_error_value(res)) {
        res <- list(status = "failed", reason = as.character(res))
      }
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
