#' Compose a tree of analytical steps
#'
#' Use the native R pipe (`|>`) to pass a route as the first argument of the
#' next step, and name analysis options. Each top-level route starts on the
#' experiment supplied to [forge_analysis()]. A branch starts on its producer's
#' output. Comma-separated routes in `blueprint()` run independently.
#' Use [fork()] to share one producer among sibling routes and [br()] to
#' continue the main route after a side analysis. See `vignette("blueprint")`.
#'
#' @param ... One or more routes, optionally named. A trailing comma is allowed.
#' @returns `blueprint()` returns a validated blueprint. Printing it draws each
#'   analysis step beneath its producer and shows its result ID.
#' @examples
#' blueprint(
#'   step_preprocess() |>
#'   step_dea_limma() |>
#'   fork(
#'     step_volcano(),
#'     step_filter_sig_vars() |> step_heatmap()
#'   )
#' )
#' blueprint(
#'   scores = step_pca(),
#'   differential = step_dea_limma()
#' )
#' @export
blueprint <- function(...) {
  routes <- rlang::list2(...)
  if (!length(routes)) {
    cli::cli_abort("A blueprint needs at least one route.")
  }
  if (any(vapply(routes, inherits, logical(1), "glysmith_fork"))) {
    cli::cli_abort(
      "Supply independent entry routes directly to blueprint(). A fork fragment needs an upstream route."
    )
  }
  bp <- structure(routes, class = "glysmith_blueprint", format_version = 4L)
  .compile_blueprint(bp)
  bp
}

connect_step <- function(.upstream, step) {
  if (is.null(.upstream)) {
    return(step)
  }
  if (!.connected_route(.upstream)) {
    cli::cli_abort(
      "{.arg .upstream} must be an analytical route. Name the analysis arguments."
    )
  }
  # A step's analysis closures can retain the route passed to its constructor.
  # Store the link by reference so saving a blueprint writes each prefix once.
  route <- list2env(
    list(upstream = .upstream, step = step),
    parent = emptyenv()
  )
  class(route) <- "glysmith_sequence"
  lockEnvironment(route, bindings = TRUE)
  .compile_route(route, c("exp", "filtered_exp", "contrast", "omnibus"))
  route
}

# Read a chain from its inlet to its outlet without recursing per step.
.sequence_items <- function(route) {
  items <- list()
  while (inherits(route, "glysmith_sequence")) {
    items[[length(items) + 1L]] <- route$step
    route <- route$upstream
  }
  rev(c(items, list(route)))
}

#' Save or Load a Blueprint
#'
#' - `write_blueprint()` saves a blueprint to a RDS file.
#' - `read_blueprint()` loads a blueprint from a RDS file.
#'
#' @param bp A [blueprint()].
#' @param file A character string giving the name of the file to save to or load from.
#'
#' @returns Invisibly returns the blueprint object.
#' @examples
#' bp <- blueprint(
#'   step_preprocess() |>
#'   fork(step_pca(), step_dea_limma())
#' )
#' write_blueprint(bp, tempfile(fileext = ".rds"))
#' @export
write_blueprint <- function(bp, file) {
  .assert_blueprint(bp)
  saveRDS(bp, file)
}

#' @rdname write_blueprint
#' @export
read_blueprint <- function(file) {
  x <- readRDS(file)
  .assert_blueprint(x)
  x
}

.assert_blueprint <- function(x) {
  if (
    !inherits(x, "glysmith_blueprint") ||
      !identical(attr(x, "format_version"), 4L)
  ) {
    cli::cli_abort(
      "Incompatible blueprint. Rebuild it with blueprint() and the native R pipe."
    )
  }
}

.run_blueprint_run_once <- function(step, ctx) {
  tryCatch(
    {
      new_ctx <- NULL
      logs_warning <- list()
      logs_output <- utils::capture.output(
        {
          logs_message <- utils::capture.output(
            {
              new_ctx <- withCallingHandlers(
                step$run(ctx),
                warning = function(w) {
                  logs_warning[[length(logs_warning) + 1]] <<- w
                  invokeRestart("muffleWarning")
                }
              )
            },
            type = "message"
          )
        },
        type = "output"
      )

      list(
        status = "success",
        new_ctx = new_ctx,
        logs = list(
          output = logs_output,
          message = logs_message,
          warning = logs_warning
        )
      )
    },
    error = function(e) {
      list(status = "error", error = e)
    }
  )
}

#' Fan out from the current blueprint output
#'
#' Each branch receives the output of the same upstream route. A fork ends
#' the main route. Use [br()] to continue from the producer after a side route.
#'
#' @param .upstream The route supplying all branches. Use `NULL` to create
#'   a fork fragment to attach inside another branch. Supply independent
#'   top-level routes directly to [blueprint()].
#' @param ... One or more steps, route fragments or reusable blueprints.
#'   Argument names label the corresponding branches.
#' @returns A fork specification to use in a blueprint.
#' @examples
#' summaries <- fork(NULL, scores = step_pca(), qc = step_plot_qc())
#' blueprint(step_preprocess() |> fork(summaries, step_dea_limma()))
#' @export
fork <- function(.upstream, ...) {
  if (missing(.upstream)) {
    cli::cli_abort("Supply the upstream route as the first argument to fork().")
  }
  routes <- rlang::list2(...)
  if (
    !length(routes) ||
      !all(vapply(routes, .connected_route, logical(1)))
  ) {
    stop(
      "fork() needs one or more analytical routes.",
      call. = FALSE
    )
  }
  connect_step(.upstream, structure(routes, class = "glysmith_fork"))
}

.connected_route <- function(x) {
  inherits(
    x,
    c(
      "glysmith_step",
      "glysmith_sequence",
      "glysmith_blueprint",
      "glysmith_fork",
      "glysmith_branch"
    )
  )
}

.compile_blueprint <- function(blueprint) {
  .assert_blueprint(blueprint)
  .compile_route(blueprint, "exp")
}

# A reusable sequence can start at a fit. Its siblings must all accept the
# same inlet. A complete blueprint binds that inlet to the original experiment.
.compile_route <- function(route, inlet) {
  nodes <- list()
  visit <- function(item, wire, labels) {
    if (!length(wire$type)) {
      cli::cli_abort(
        "No output follows a terminal step or fork at this position."
      )
    }
    if (inherits(item, "glysmith_sequence")) {
      for (child in .sequence_items(item)) {
        wire <- visit(child, wire, labels)
      }
      return(wire)
    }
    if (inherits(item, "glysmith_branch")) {
      visit(item$route, wire, c(labels, item$name))
      return(wire)
    }
    if (inherits(item, c("glysmith_blueprint", "glysmith_fork"))) {
      blueprint <- inherits(item, "glysmith_blueprint")
      if (blueprint) {
        .assert_blueprint(item)
      }
      for (j in seq_along(item)) {
        tail <- visit(item[[j]], wire, c(labels, names(item)[j]))
      }
      if (blueprint && length(item) == 1L) {
        return(tail)
      }
      # Forks and multi-entry blueprints expose no single branch output.
      wire$type <- character()
      return(wire)
    }
    if (!inherits(item, "glysmith_step") || is.null(item$connected)) {
      cli::cli_abort(
        "Each route must contain steps with declared inputs and outputs."
      )
    }
    contract <- item$connected
    available <- if (wire$parent == "root") inlet else wire$type
    accepted <- intersect(available, contract$accepts)
    if (!length(accepted)) {
      cli::cli_abort(
        "{item$signature} requires {contract$accepts}, received {available} from {wire$parent}."
      )
    }
    if (wire$parent == "root") {
      inlet <<- accepted
    }
    id <- paste0("node_", length(nodes) + 1L)
    nodes[[id]] <<- list(
      id = id,
      parent = wire$parent,
      step = item,
      route = paste(labels[nzchar(labels)], collapse = "/")
    )
    wire$parent <- id
    wire$type <- contract$produces
    if (length(wire$type) && wire$type %in% c("exp", "filtered_exp")) {
      wire$main_exp <- id
    }
    wire
  }
  root <- list(parent = "root", type = inlet, main_exp = "root")
  tail <- visit(route, root, character())
  list(nodes = nodes, accepts = inlet, main_exp = tail$main_exp)
}

#' @export
print.glysmith_blueprint <- function(x, ...) {
  plan <- .compile_blueprint(x)
  ids <- c("root", names(plan$nodes))
  parents <- purrr::map_chr(plan$nodes, "parent")
  root_label <- sprintf(
    "%s (root accepts %s)",
    cli::style_bold("Blueprint"),
    paste(plan$accepts, collapse = " or ")
  )
  labels <- purrr::map_chr(plan$nodes, function(n) {
    label <- if (nzchar(n$route)) {
      cli::col_yellow(paste0(" [", n$route, "]"))
    } else {
      ""
    }
    type <- n$step$connected$produces %||% "terminal"
    outlet <- switch(
      type,
      contrast = ,
      omnibus = cli::col_magenta(type),
      terminal = cli::style_dim(type),
      cli::col_green(type)
    )
    sprintf(
      " %s  %s%s (%s)",
      cli::style_dim(n$id),
      cli::col_cyan(paste(n$step$signature, collapse = "\n")),
      label,
      outlet
    )
  })
  tree <- tibble::tibble(
    id = ids,
    children = split(names(plan$nodes), factor(parents, levels = ids)),
    label = c(root_label, labels)
  )
  print(cli::tree(tree, width = .Machine$integer.max))
  invisible(x)
}

# The key names below are local to a single invocation of a step. They adapt
# the existing analysis code to a single wire without sharing mutable context.
.exp_port <- function(output = NULL) {
  list(
    accepts = c("exp", "filtered_exp"),
    produces = if (!is.null(output)) "exp",
    key = output
  )
}

.fit_port <- function(
  produces = NULL,
  key = NULL,
  accepts = c("contrast", "omnibus")
) {
  list(accepts = accepts, produces = produces, key = key)
}

.connected_node <- function(node, wire, group_col) {
  step <- node$step
  port <- step$connected
  ctx <- new_ctx(wire$exp, wire$group_col %||% group_col)
  if (!is.null(wire$fit)) {
    ctx$data$dea_res <- wire$fit
  }
  ctx$filter_args <- wire$filter_args
  specs <- .dependency_specs(step$packages)
  missing <- specs[!vapply(specs, rlang::is_installed, logical(1))]
  if (length(missing)) {
    cli::cli_abort("Missing step dependencies: {missing}.")
  }
  if (!nrow(wire$exp)) {
    return(list(
      status = "skipped",
      reason = "input experiment has zero variables"
    ))
  }
  if (!is.null(step$condition)) {
    cond <- step$condition(ctx)
    if (!cond$check) return(list(status = "skipped", reason = cond$reason))
  }
  for (i in seq_len(1L + step$retry)) {
    attempt <- .run_blueprint_run_once(step, ctx)
    if (attempt$status == "success") break
  }
  if (attempt$status != "success") {
    stop(attempt$error)
  }
  local <- attempt$new_ctx
  local$exp <- wire$exp
  local$meta$logs[[step$id]] <- attempt$logs
  output <- NULL
  if (!is.null(port$key)) {
    value <- ctx_get_data(local, port$key)
    output <- switch(
      port$produces,
      contrast = ,
      omnibus = list(
        exp = wire$exp,
        fit = value,
        group_col = port$group_col,
        filter_args = port$filter_args
      ),
      filtered_exp = list(
        exp = value,
        fit = wire$fit,
        group_col = wire$group_col
      ),
      exp = list(exp = value)
    )
  }
  content <- if (is.function(step$report)) {
    tryCatch(step$report(local), error = function(e) {
      paste("Report generation failed:", conditionMessage(e))
    })
  }
  list(
    status = "success",
    output = output,
    plots = local$plots,
    tables = local$tables,
    internal = local$data[setdiff(
      names(local$data),
      c(names(ctx$data), port$key)
    )],
    explanation = local$meta$explanation,
    logs = attempt$logs,
    report = content
  )
}

run_blueprint <- function(blueprint, ctx, quiet = FALSE, on_progress = NULL) {
  plan <- .compile_blueprint(blueprint)
  ctx$data$root <- ctx$data$exp
  wires <- list(root = list(exp = ctx$data$root))
  report_progress <- function(status, reason = NULL) {
    if (is.null(on_progress)) {
      return(invisible(NULL))
    }
    event <- c(
      list(id = id, index = index, total = length(plan$nodes)),
      metadata,
      list(status = status, reason = reason)
    )
    on_progress(event)
  }
  for (index in seq_along(plan$nodes)) {
    node <- plan$nodes[[index]]
    id <- node$id
    metadata <- list(
      step = node$step$signature,
      label = node$step$label,
      parent = node$parent,
      route = node$route
    )
    upstream <- wires[[node$parent]]
    if (is.null(upstream)) {
      res <- list(
        status = "blocked",
        reason = ctx$meta$nodes[[node$parent]]$reason
      )
    } else {
      report_progress("running")
      res <- tryCatch(
        .connected_node(node, upstream, ctx$group_col),
        error = function(e) {
          list(status = "failed", reason = conditionMessage(e))
        }
      )
    }
    ctx$meta$nodes[[id]] <- c(
      metadata,
      list(status = res$status, reason = res$reason)
    )
    report_progress(res$status, res$reason)
    if (res$status != "success") {
      if (!quiet) {
        cli::cli_alert_info(
          "{id} {node$step$signature} {res$status}: {res$reason}"
        )
      }
      next
    }
    wires[[id]] <- res$output
    if (!is.null(res$output)) {
      ctx$data[[id]] <- if (
        node$step$connected$produces %in% c("contrast", "omnibus")
      ) {
        res$output$fit
      } else {
        res$output$exp
      }
    }
    prefix <- paste0(id, "__")
    for (kind in c("plots", "tables", "internal")) {
      field <- if (kind == "internal") "data" else kind
      for (key in names(res[[kind]])) {
        name <- paste0(prefix, key)
        ctx[[field]][[name]] <- res[[kind]][[key]]
        ctx$meta$explanation[[paste0(
          field,
          "$",
          name
        )]] <- res$explanation[[paste0(field, "$", key)]]
      }
    }
    ctx$meta$steps <- c(ctx$meta$steps, id)
    ctx$meta$logs[[id]] <- res$logs
    ctx$meta$reports[[id]] <- res$report
  }
  ctx$data["exp"] <- list(wires[[plan$main_exp]]$exp)
  ctx
}
