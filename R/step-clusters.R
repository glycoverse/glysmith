#' Cluster abundance profiles with k-means
#'
#' Store feature or sample assignments in `kmeans` and plot cluster sizes.
#' Connect [step_filter_cluster()] to retain selected clusters.
#' @inheritParams glystats::gly_kmeans
#' @inheritParams stats::kmeans
#' @param seed Nonnegative integer seed for reproducible initialization.
#' @param plot_width,plot_height Plot dimensions in inches.
#' @template step-route
#' @examples
#' blueprint(step_kmeans(centers = 3, seed = 42) |> step_filter_cluster(clusters = 1))
#' @export
step_kmeans <- function(
  .upstream = NULL,
  ...,
  on = "variable",
  centers = 3,
  scale = TRUE,
  add_info = TRUE,
  log_transform = NULL,
  iter.max = 10L,
  nstart = 1L,
  algorithm = "Hartigan-Wong",
  seed = 1L,
  plot_width = 6,
  plot_height = 4
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_int(seed, lower = 0)
  args <- list(
    on = on,
    centers = centers,
    scale = scale,
    add_info = add_info,
    log_transform = log_transform,
    iter.max = iter.max,
    nstart = nstart,
    algorithm = algorithm
  )
  .cluster_step(
    .upstream,
    "kmeans",
    "K-means",
    args,
    .step_signature(match.call()),
    plot_width,
    plot_height,
    seed
  )
}

#' Cluster abundance profiles hierarchically
#'
#' Export merge heights, dendrogram coordinates and assignments for each
#' requested cut. Use `k` in [step_filter_cluster()] to select a cut.
#' @inheritParams glystats::gly_hclust
#' @param dist.method Distance metric for [stats::dist()].
#' @param hclust.method Linkage method for [stats::hclust()].
#' @param p Power for Minkowski distance.
#' @param plot_width,plot_height Plot dimensions in inches.
#' @template step-route
#' @examples
#' blueprint(step_hclust(on = "sample") |> step_filter_cluster(k = 3, clusters = 1:2))
#' @export
step_hclust <- function(
  .upstream = NULL,
  ...,
  on = "variable",
  k_values = c(2, 3, 4, 5),
  scale = TRUE,
  add_info = TRUE,
  log_transform = NULL,
  dist.method = "euclidean",
  hclust.method = "complete",
  p = 2,
  plot_width = 8,
  plot_height = 5
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_integerish(
    k_values,
    lower = 2,
    any.missing = FALSE,
    unique = TRUE,
    null.ok = TRUE
  )
  args <- list(
    on = on,
    k_values = k_values,
    scale = scale,
    add_info = add_info,
    log_transform = log_transform,
    dist.method = dist.method,
    hclust.method = hclust.method,
    p = p
  )
  .cluster_step(
    .upstream,
    "hclust",
    "Hierarchical clustering",
    args,
    .step_signature(match.call()),
    plot_width,
    plot_height
  )
}

#' Map profiles to a self-organizing grid
#'
#' Store assignments, distances and exclusions in `som`. The `som_units`
#' table and map show the number of profiles assigned to every grid unit.
#' @inheritParams glystats::gly_som
#' @param seed Nonnegative integer seed for training and tie breaking.
#' @param plot_width,plot_height Plot dimensions in inches.
#' @template step-route
#' @examples
#' blueprint(step_som(grid = c(3, 3)) |> step_filter_cluster(clusters = c(1, 2)))
#' @export
step_som <- function(
  .upstream = NULL,
  ...,
  on = "variable",
  grid = NULL,
  topology = "rectangular",
  rlen = 100L,
  scale = TRUE,
  seed = 1L,
  add_info = TRUE,
  log_transform = NULL,
  plot_width = 6,
  plot_height = 5
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_int(seed, lower = 0)
  args <- list(
    on = on,
    grid = grid,
    topology = topology,
    rlen = rlen,
    scale = scale,
    seed = seed,
    add_info = add_info,
    log_transform = log_transform
  )
  .cluster_step(
    .upstream,
    "som",
    "Self-organizing map",
    args,
    .step_signature(match.call()),
    plot_width,
    plot_height
  )
}

.cluster_step <- function(
  .upstream,
  method,
  label,
  args,
  signature,
  plot_width,
  plot_height,
  seed = NULL
) {
  checkmate::assert_choice(args$on, c("variable", "sample"))
  step(
    .upstream = .upstream,
    id = method,
    label = label,
    signature = signature,
    packages = c(
      "glystats",
      switch(method, som = "kohonen", hclust = "ggdendro")
    ),
    connected = .model_port(
      "cluster",
      filter_args = list(on = args$on, k_values = args$k_values)
    ),
    run = function(ctx) {
      fit <- switch(
        method,
        kmeans = withr::with_seed(
          seed,
          rlang::exec(glystats::gly_kmeans, ctx$data$exp, !!!args)
        ),
        hclust = rlang::exec(glystats::gly_hclust, ctx$data$exp, !!!args),
        som = rlang::exec(glystats::gly_som, ctx$data$exp, !!!args)
      )
      ctx <- ctx_add_data(ctx, "dea_res", fit)
      if (method == "hclust") {
        for (key in names(fit$tidy_result)) {
          ctx <- ctx_add_table(
            ctx,
            paste0("hclust_", key),
            fit$tidy_result[[key]],
            paste("Hierarchical clustering", key)
          )
        }
      } else {
        ctx <- ctx_add_table(
          ctx,
          method,
          fit$tidy_result,
          paste(label, "assignments by", args$on)
        )
      }
      if (method == "som") {
        ctx <- ctx_add_table(
          ctx,
          "som_units",
          fit$diagnostics$units,
          "Profile counts per map unit."
        )
      }
      plot <- .cluster_plot(method, fit, args$on)
      if (!is.null(plot)) {
        ctx <- ctx_add_plot(
          ctx,
          method,
          plot,
          paste(label, "by", args$on),
          plot_width,
          plot_height
        )
      }
      ctx
    },
    report = function(x) {
      n <- if (args$on == "sample") ncol(x$exp) else nrow(x$exp)
      sprintf("%s was applied to %d input %s profiles.", label, n, args$on)
    }
  )
}

.cluster_plot <- function(method, fit, on) {
  title <- if (on == "sample") "Samples" else "Variables"
  if (method == "som") {
    units <- fit$diagnostics$units
    if (!nrow(units)) {
      return(NULL)
    }
    p <- ggplot2::ggplot(units, ggplot2::aes(.data$x, .data$y)) +
      ggplot2::geom_point(
        ggplot2::aes(size = .data$n_profiles),
        colour = "#70BAC0"
      ) +
      ggplot2::geom_text(ggplot2::aes(label = .data$unit), size = 3) +
      ggplot2::scale_size_continuous(name = title, range = c(3, 13)) +
      ggplot2::coord_equal() +
      ggplot2::labs(x = NULL, y = NULL, subtitle = "Numbers identify map units")
  } else if (method == "hclust") {
    segments <- fit$tidy_result$dendrogram
    if (!nrow(segments) || !"x" %in% names(segments)) {
      return(NULL)
    }
    labels <- fit$tidy_result$labels
    p <- ggplot2::ggplot(segments) +
      ggplot2::geom_segment(
        ggplot2::aes(
          x = .data$x,
          xend = .data$xend,
          y = .data$y,
          yend = .data$yend
        ),
        colour = "#285577"
      ) +
      ggplot2::labs(x = title, y = "Merge height") +
      ggplot2::scale_x_continuous(
        breaks = if (nrow(labels) <= 40) labels$x else NULL,
        labels = if (nrow(labels) <= 40) labels$label else NULL
      )
  } else {
    tbl <- fit$tidy_result
    tbl <- tbl[!is.na(tbl$cluster), , drop = FALSE]
    if (!nrow(tbl)) {
      return(NULL)
    }
    p <- ggplot2::ggplot(tbl, ggplot2::aes(factor(.data$cluster))) +
      ggplot2::geom_bar(fill = "#287F8A", width = 0.7) +
      ggplot2::labs(x = "Cluster", y = title)
  }
  p <- p + ggplot2::theme_minimal()
  if (method == "hclust") {
    p <- p +
      ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 90, hjust = 1))
  }
  p
}

#' Retain selected clusters or map units
#'
#' Filter the original rows or columns along the fitted axis, keeping input
#' order. Profiles without assignments are excluded.
#' @param clusters Positive integer cluster or map-unit identifiers.
#' @param k Hierarchical tree cut, required if several cuts were fitted.
#' @template step-route
#' @examples
#' blueprint(step_hclust(k_values = 3) |> step_filter_cluster(clusters = 2))
#' @export
step_filter_cluster <- function(
  .upstream = NULL,
  ...,
  clusters = 1L,
  k = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_integerish(
    clusters,
    lower = 1,
    min.len = 1,
    any.missing = FALSE
  )
  checkmate::assert_int(k, lower = 2, null.ok = TRUE)
  step(
    .upstream = .upstream,
    id = "filter_cluster",
    label = "Select clusters",
    connected = .fit_port("exp", "selected", "cluster"),
    signature = .step_signature(match.call()),
    run = function(ctx) {
      fit <- ctx$data$dea_res
      tbl <- fit$tidy_result
      axis <- ctx$filter_args$on
      if (inherits(fit, "glystats_hclust_res")) {
        cuts <- ctx$filter_args$k_values
        cut <- k %||% cuts
        if (length(cut) != 1L || !cut %in% cuts) {
          cli::cli_abort("Select one fitted hierarchical cut with {.arg k}.")
        }
        tbl <- tbl$clusters
        key <- paste0("cluster_k", cut)
      } else {
        if (!is.null(k)) {
          cli::cli_abort("{.arg k} applies only to hierarchical clustering.")
        }
        key <- if (inherits(fit, "glystats_som_res")) "unit" else "cluster"
      }
      ids <- tbl[[.stats_id_column(fit, axis)]][tbl[[key]] %in% clusters]
      keep <- fit$identifiers[[axis]]$data$id %in% ids
      exp <- ctx$data$exp
      selected <- if (axis == "sample") exp[, keep] else exp[keep, ]
      ctx_add_data(ctx, "selected", selected)
    }
  )
}
