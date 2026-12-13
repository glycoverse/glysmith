#' Step: Principal Component Analysis (PCA)
#'
#' Run PCA using `glystats::gly_pca()` and plot it with `glyvis::plot_pca()`.
#' Loading plot for glycoproteomics data can be crowded with too many variables.
#' Ignore the resulting plot if it is not informative.
#' The upstream step supplies the experiment.
#'
#' @details With `loadings = TRUE`, `label` can mix sample IDs for the scores
#'   and variable IDs for the loadings. Selected variables must be among the
#'   arrows retained by `top_n`.
#'
#' @param plot_width Width of plots in inches. Default is 5.
#' @param plot_height Height of plots in inches. Default is 5.
#' @param loadings Logical indicating whether to generate the loading plot.
#'   Default is `FALSE` since loading plots for glycoproteomics data can be crowded.
#' @param screeplot Logical indicating whether to generate the screeplot.
#'   Default is `TRUE`.
#' @inheritParams glystats::gly_pca
#'
#' @inheritParams glyvis::plot_pca
#' @template step-route
#' @examples
#' step_pca()
#' step_pca(loadings = TRUE, label = c("S1", "V2"))
#' @seealso [glystats::gly_pca()], [glyvis::plot_pca()]
#' @export
step_pca <- function(
  .upstream = NULL,
  ...,
  center = TRUE,
  scale = TRUE,
  loadings = FALSE,
  screeplot = TRUE,
  plot_width = 5,
  plot_height = 5,
  add_info = TRUE,
  log_transform = NULL,
  groups = NULL,
  label = FALSE,
  add_ellipse = FALSE,
  point_size = 2,
  alpha = 0.8,
  group_col = NULL,
  axes = c(1L, 2L),
  top_n = NULL,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  if (!is.null(group_col) && !is.null(groups)) {
    cli::cli_abort(
      "Supply only one of {.arg group_col} and {.arg groups} for plot coloring."
    )
  }
  if (!is.null(top_n) && !loadings) {
    cli::cli_abort("{.arg top_n} requires {.code loadings = TRUE}.")
  }
  plot_args <- list(
    groups = groups,
    label = label,
    add_ellipse = add_ellipse,
    point_size = point_size,
    alpha = alpha,
    group_col = group_col,
    axes = axes,
    top_n = top_n,
    title = title,
    width = width,
    height = height,
    fontsize = fontsize,
    family = family,
    palette = palette
  )
  signature <- .step_signature(match.call())
  pca_args <- list(add_info = add_info, log_transform = log_transform)
  id <- "pca"
  step(
    .upstream = .upstream,
    id = id,
    connected = .exp_port(),
    label = "Principal component analysis",
    run = function(ctx) {
      .run_pca(
        ctx,
        id = id,
        center = center,
        scale = scale,
        loadings = loadings,
        screeplot = screeplot,
        plot_width = plot_width,
        plot_args = plot_args,
        plot_height = plot_height,
        pca_args = pca_args
      )
    },
    packages = c("glystats", "glyvis"),
    signature = signature
  )
}

#' Run PCA
#'
#' @param ctx Analysis context.
#' @param id Step identifier.
#' @inheritParams step_pca
#' @param pca_args Additional arguments passed to `glystats::gly_pca()`.
#'
#' @returns Updated analysis context.
#' @noRd
.run_pca <- function(
  ctx,
  id,
  center,
  scale,
  loadings,
  screeplot,
  plot_width,
  plot_height,
  pca_args,
  plot_args = list()
) {
  exp <- ctx$data$exp
  pca_res <- rlang::exec(
    glystats::gly_pca,
    exp,
    center = center,
    scale = scale,
    !!!pca_args
  )
  ctx <- ctx_add_table(
    ctx,
    paste0(id, "_samples"),
    glystats::get_tidy_result(pca_res, "samples"),
    paste0("PCA scores for each sample of the input experiment.")
  )
  ctx <- ctx_add_table(
    ctx,
    paste0(id, "_variables"),
    glystats::get_tidy_result(pca_res, "variables"),
    paste0("PCA loadings for each variable of the input experiment.")
  )
  ctx <- ctx_add_table(
    ctx,
    paste0(id, "_eigenvalues"),
    glystats::get_tidy_result(pca_res, "eigenvalues"),
    paste0("PCA eigenvalues of the input experiment.")
  )
  views <- .score_loading_args(pca_res, plot_args, loadings)
  p_scores <- rlang::exec(
    glyvis::plot_pca,
    pca_res,
    type = "individual",
    !!!views$scores
  )
  ctx <- ctx_add_plot(
    ctx,
    paste0(id, "_scores"),
    p_scores,
    paste0("PCA score plot colored by group of the input experiment."),
    width = plot_width,
    height = plot_height
  )
  if (loadings) {
    p_loadings <- rlang::exec(
      glyvis::plot_pca,
      pca_res,
      type = "variables",
      !!!views$loadings
    )
    ctx <- ctx_add_plot(
      ctx,
      paste0(id, "_loadings"),
      p_loadings,
      paste0("PCA loading plot of the input experiment."),
      width = plot_width,
      height = plot_height
    )
  }
  if (screeplot) {
    p_screeplot <- rlang::exec(
      glyvis::plot_pca,
      pca_res,
      type = "screeplot",
      !!!plot_args
    )
    ctx <- ctx_add_plot(
      ctx,
      paste0(id, "_screeplot"),
      p_screeplot,
      paste0("PCA screeplot of the input experiment."),
      width = plot_width,
      height = plot_height
    )
  }
  ctx
}

# Each glyvis view validates labels against its own set of fitted IDs.
# Check the union first so a misspelled ID cannot disappear during the split.
.score_loading_args <- function(fit, args, loadings = TRUE) {
  views <- list(scores = args, loadings = args)
  label <- args$label
  if (!loadings || !is.character(label)) {
    return(views)
  }
  samples <- fit$tidy_result$samples[[.stats_id_column(fit, "sample")]]
  variables <- fit$tidy_result$variables[[.stats_id_column(fit)]]
  checkmate::assert_subset(label, choices = c(samples, variables))
  select <- function(ids) {
    keep <- intersect(label, ids)
    if (length(keep)) keep else FALSE
  }
  views$scores$label <- select(samples)
  views$loadings$label <- select(variables)
  views
}

#' Step: t-SNE
#'
#' Perform t-SNE analysis using `glystats::gly_tsne()` and
#' plot a t-SNE plot using `glyvis::plot_tsne()`.
#' Note that the result of t-SNE largely depends on the `perplexity` parameter.
#' Usually it's a trial-and-error process to find the best value iteratively.
#' If you are not satisfied with the result,
#' manually call `glyvis::plot_tsne()` with different `perplexity` values
#' to find the best one.
#' The upstream step supplies the experiment.
#'
#' @param plot_width Width of the plot in inches. Default is 5.
#' @param plot_height Height of the plot in inches. Default is 5.
#' @inheritParams glystats::gly_tsne
#'
#' @inheritParams glyvis::plot_tsne
#' @template step-route
#' @examples
#' step_tsne()
#' step_tsne(perplexity = 30)
#' @seealso [glystats::gly_tsne()], [glyvis::plot_tsne()]
#' @export
step_tsne <- function(
  .upstream = NULL,
  ...,
  dims = 2,
  perplexity = 30,
  plot_width = 5,
  plot_height = 5,
  add_info = TRUE,
  log_transform = NULL,
  groups = NULL,
  label = FALSE,
  add_ellipse = FALSE,
  point_size = 2,
  alpha = 0.8,
  group_col = NULL,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  if (!is.null(group_col) && !is.null(groups)) {
    cli::cli_abort(
      "Supply only one of {.arg group_col} and {.arg groups} for plot coloring."
    )
  }
  plot_args <- list(
    groups = groups,
    label = label,
    add_ellipse = add_ellipse,
    point_size = point_size,
    alpha = alpha,
    group_col = group_col,
    title = title,
    width = width,
    height = height,
    fontsize = fontsize,
    family = family,
    palette = palette
  )
  signature <- .step_signature(match.call())
  tsne_args <- list(add_info = add_info, log_transform = log_transform)
  id <- "tsne"

  step(
    .upstream = .upstream,
    id = id,
    connected = .exp_port(),
    label = "t-SNE",
    run = function(ctx) {
      .run_tsne(
        ctx,
        id = id,
        dims = dims,
        perplexity = perplexity,
        plot_width = plot_width,
        plot_args = plot_args,
        plot_height = plot_height,
        tsne_args = tsne_args
      )
    },
    packages = c("glystats", "glyvis", "Rtsne"),
    signature = signature
  )
}

#' Run t-SNE
#'
#' @param ctx Analysis context.
#' @param id Step identifier.
#' @inheritParams step_tsne
#' @param tsne_args Additional arguments passed to `glystats::gly_tsne()`.
#'
#' @returns Updated analysis context.
#' @noRd
.run_tsne <- function(
  ctx,
  id,
  dims,
  perplexity,
  plot_width,
  plot_height,
  tsne_args,
  plot_args = list()
) {
  exp <- ctx$data$exp
  tsne <- rlang::exec(
    glystats::gly_tsne,
    exp,
    dims = dims,
    perplexity = perplexity,
    !!!tsne_args
  )
  ctx <- ctx_add_table(
    ctx,
    id,
    glystats::get_tidy_result(tsne),
    paste0("t-SNE result of the input experiment.")
  )
  p <- rlang::exec(glyvis::plot_tsne, tsne, !!!plot_args)
  ctx_add_plot(
    ctx,
    id,
    p,
    paste0("t-SNE plot of the input experiment."),
    width = plot_width,
    height = plot_height
  )
}

#' Step: UMAP
#'
#' Perform UMAP analysis using `glystats::gly_umap()` and
#' plot a UMAP plot using `glyvis::plot_umap()`.
#' Note that the result of UMAP largely depends on the `n_neighbors` parameter.
#' Usually it's a trial-and-error process to find the best value iteratively.
#' If you are not satisfied with the result,
#' manually call `glyvis::plot_umap()` with different `n_neighbors` values
#' to find the best one.
#' The upstream step supplies the experiment.
#'
#' @param plot_width Width of the plot in inches. Default is 5.
#' @param plot_height Height of the plot in inches. Default is 5.
#' @inheritParams glystats::gly_umap
#'
#' @inheritParams glyvis::plot_umap
#' @template step-route
#' @examples
#' step_umap()
#' step_umap(n_neighbors = 15)
#' @seealso [glystats::gly_umap()], [glyvis::plot_umap()]
#' @export
step_umap <- function(
  .upstream = NULL,
  ...,
  n_neighbors = 15,
  n_components = 2,
  plot_width = 5,
  plot_height = 5,
  add_info = TRUE,
  log_transform = NULL,
  groups = NULL,
  label = FALSE,
  add_ellipse = FALSE,
  point_size = 2,
  alpha = 0.8,
  group_col = NULL,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  if (!is.null(group_col) && !is.null(groups)) {
    cli::cli_abort(
      "Supply only one of {.arg group_col} and {.arg groups} for plot coloring."
    )
  }
  plot_args <- list(
    groups = groups,
    label = label,
    add_ellipse = add_ellipse,
    point_size = point_size,
    alpha = alpha,
    group_col = group_col,
    title = title,
    width = width,
    height = height,
    fontsize = fontsize,
    family = family,
    palette = palette
  )
  signature <- .step_signature(match.call())
  umap_args <- list(add_info = add_info, log_transform = log_transform)
  id <- "umap"

  step(
    .upstream = .upstream,
    id = id,
    connected = .exp_port(),
    label = "UMAP",
    run = function(ctx) {
      .run_umap(
        ctx,
        id = id,
        n_neighbors = n_neighbors,
        n_components = n_components,
        plot_width = plot_width,
        plot_args = plot_args,
        plot_height = plot_height,
        umap_args = umap_args
      )
    },
    packages = c("glystats", "glyvis", "uwot"),
    signature = signature
  )
}

#' Run UMAP
#'
#' @param ctx Analysis context.
#' @param id Step identifier.
#' @inheritParams step_umap
#' @param umap_args Additional arguments passed to `glystats::gly_umap()`.
#'
#' @returns Updated analysis context.
#' @noRd
.run_umap <- function(
  ctx,
  id,
  n_neighbors,
  n_components,
  plot_width,
  plot_height,
  umap_args,
  plot_args = list()
) {
  exp <- ctx$data$exp
  umap <- rlang::exec(
    glystats::gly_umap,
    exp,
    n_neighbors = n_neighbors,
    n_components = n_components,
    !!!umap_args
  )
  ctx <- ctx_add_table(
    ctx,
    id,
    glystats::get_tidy_result(umap),
    paste0("UMAP result of the input experiment.")
  )
  p <- rlang::exec(glyvis::plot_umap, umap, !!!plot_args)
  ctx_add_plot(
    ctx,
    id,
    p,
    paste0("UMAP plot of the input experiment."),
    width = plot_width,
    height = plot_height
  )
}

#' Step: Partial Least Squares Discriminant Analysis (PLS-DA)
#'
#' Perform PLS-DA using `glystats::gly_plsda()` and plot it with `glyvis::plot_plsda()`.
#' PLS-DA is a supervised method that finds components maximizing covariance between
#' predictors and the response variable (group membership).
#' The upstream step supplies the experiment.
#'
#' @param ncomp Number of components to include. Default is 2.
#' @param scale Logical indicating whether to scale the data. Default is TRUE.
#' @param plot_width Width of plots in inches. Default is 5.
#' @param plot_height Height of plots in inches. Default is 5.
#'
#' @inheritParams glystats::gly_plsda
#' @inheritParams glyvis::plot_plsda
#' @param groups Optional sample-named vector for plot colors. By default the scores use the model's grouping column.
#' @details Two-dimensional scores and loadings require the second plotted component in the fit. Variance and VIP plots also support one-component fits.
#'   `label` can mix sample IDs for the scores and variable IDs for the
#'   loading arrows retained by `top_n`.
#' @template step-route
#' @examples
#' step_plsda()
#' step_plsda(ncomp = 3)
#' @seealso [glystats::gly_plsda()], [glyvis::plot_plsda()]
#' @export
step_plsda <- function(
  .upstream = NULL,
  ...,
  ncomp = 2,
  scale = TRUE,
  plot_width = 5,
  plot_height = 5,
  group_col = "group",
  add_info = TRUE,
  log_transform = NULL,
  groups = NULL,
  label = FALSE,
  add_ellipse = FALSE,
  point_size = 2,
  alpha = 0.8,
  top_n = NULL,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  plot_args <- list(
    groups = groups,
    label = label,
    add_ellipse = add_ellipse,
    point_size = point_size,
    alpha = alpha,
    top_n = top_n,
    title = title,
    width = width,
    height = height,
    fontsize = fontsize,
    family = family,
    palette = palette
  )
  signature <- .step_signature(match.call())
  plsda_args <- list(
    group_col = group_col,
    add_info = add_info,
    log_transform = log_transform
  )
  id <- "plsda"

  step(
    .upstream = .upstream,
    id = id,
    connected = .exp_port(),
    label = "Partial least squares discriminant analysis",
    run = function(ctx) {
      .run_plsda(
        ctx,
        id = id,
        ncomp = ncomp,
        scale = scale,
        plot_width = plot_width,
        plot_args = plot_args,
        plot_height = plot_height,
        plsda_args = plsda_args
      )
    },
    packages = c("glystats", "glyvis", "ropls"),
    signature = signature,
    report = function(x) {
      .report_plsda(x, id = id)
    }
  )
}

#' Run PLS-DA
#'
#' @param ctx Analysis context.
#' @param id Step identifier.
#' @inheritParams step_plsda
#' @param plsda_args Additional arguments passed to `glystats::gly_plsda()`.
#'
#' @returns Updated analysis context.
#' @noRd
.run_plsda <- function(
  ctx,
  id,
  ncomp,
  scale,
  plot_width,
  plot_height,
  plsda_args,
  plot_args = list()
) {
  exp <- ctx$data$exp
  plsda_res <- rlang::exec(
    glystats::gly_plsda,
    exp,
    ncomp = ncomp,
    scale = scale,
    !!!plsda_args
  )
  if (is.null(plot_args$groups)) {
    plot_args$groups <- rlang::set_names(
      .get_sample_info(exp)[[plsda_args$group_col %||% ctx$group_col]],
      plsda_res$tidy_result$samples[[.stats_id_column(plsda_res, "sample")]]
    )
  }
  tidy_res <- plsda_res$tidy_result
  ctx <- ctx_add_data(
    ctx,
    paste0(id, "_id_column"),
    .stats_id_column(plsda_res)
  )

  ctx <- ctx_add_data(ctx, paste0(id, "_raw_res"), plsda_res$raw_result)
  ctx <- ctx_add_table(
    ctx,
    paste0(id, "_samples"),
    tidy_res$samples,
    paste0("PLS-DA scores for each sample of the input experiment.")
  )
  ctx <- ctx_add_table(
    ctx,
    paste0(id, "_variables"),
    tidy_res$variables,
    paste0("PLS-DA loadings for each variable of the input experiment.")
  )
  ctx <- ctx_add_table(
    ctx,
    paste0(id, "_variance"),
    tidy_res$variance,
    paste0("PLS-DA explained variance of the input experiment.")
  )
  ctx <- ctx_add_table(
    ctx,
    paste0(id, "_vip"),
    tidy_res$vip,
    paste0("PLS-DA VIP scores of the input experiment.")
  )
  ctx <- ctx_add_table(
    ctx,
    paste0(id, "_perm_test"),
    tidy_res$perm_test,
    paste0("PLS-DA permutation test results of the input experiment.")
  )

  if ("p2" %in% names(tidy_res$samples)) {
    views <- .score_loading_args(plsda_res, plot_args)
    p_scores <- rlang::exec(
      glyvis::plot_plsda,
      plsda_res,
      type = "scores",
      !!!views$scores
    )
    ctx <- ctx_add_plot(
      ctx,
      paste0(id, "_scores"),
      p_scores,
      paste0("PLS-DA score plot colored by group of the input experiment."),
      width = plot_width,
      height = plot_height
    )
    p_loadings <- rlang::exec(
      glyvis::plot_plsda,
      plsda_res,
      type = "loadings",
      !!!views$loadings
    )
    ctx <- ctx_add_plot(
      ctx,
      paste0(id, "_loadings"),
      p_loadings,
      paste0("PLS-DA loading plot of the input experiment."),
      width = plot_width,
      height = plot_height
    )
  }
  p_variance <- rlang::exec(
    glyvis::plot_plsda,
    plsda_res,
    type = "variance",
    !!!plot_args
  )
  ctx <- ctx_add_plot(
    ctx,
    paste0(id, "_variance"),
    p_variance,
    paste0("PLS-DA variance plot of the input experiment."),
    width = plot_width,
    height = plot_height
  )
  p_vip <- rlang::exec(
    glyvis::plot_plsda,
    plsda_res,
    type = "vip",
    !!!plot_args
  )
  ctx_add_plot(
    ctx,
    paste0(id, "_vip"),
    p_vip,
    paste0("PLS-DA VIP score plot of the input experiment."),
    width = plot_width,
    height = plot_height
  )
}

#' Report PLS-DA results
#'
#' @param x Analysis context after running PLS-DA.
#' @param id Step identifier.
#'
#' @returns A summary string for the report.
#' @noRd
.report_plsda <- function(x, id) {
  raw_res <- x$data[[paste0(id, "_raw_res")]]
  model_df <- raw_res@modelDF
  r2y <- model_df[["R2Y"]][1]
  r2y_cum <- model_df[["R2Y(cum)"]][1]
  q2 <- model_df[["Q2"]][1]
  q2_cum <- model_df[["Q2(cum)"]][1]

  vip_tbl <- x$tables[[paste0(id, "_vip")]]
  n_vip_gt_1 <- sum(vip_tbl$vip > 1, na.rm = TRUE)

  top5 <- vip_tbl |>
    dplyr::arrange(dplyr::desc(.data$vip)) |>
    dplyr::slice_head(n = 5)
  id_col <- x$data[[paste0(id, "_id_column")]] %||% "variable"
  top5_vars <- top5[[id_col]]

  lines <- c(
    paste0(
      "Partial least squares discriminant analysis (PLS-DA) was performed."
    ),
    paste0(
      "Model fit: R2Y = ",
      round(r2y, 3),
      " (cumulative: ",
      round(r2y_cum, 3),
      "), Q2 = ",
      round(q2, 3),
      " (cumulative: ",
      round(q2_cum, 3),
      ")."
    ),
    paste0("Number of variables with VIP > 1: ", n_vip_gt_1, "."),
    paste0(
      "Top 5 discriminant variables: ",
      paste(top5_vars, collapse = ", "),
      "."
    )
  )
  paste(lines, collapse = "\n")
}

#' Step: Orthogonal Partial Least Squares Discriminant Analysis (OPLS-DA)
#'
#' Perform OPLS-DA using `glystats::gly_oplsda()` and plot it with `glyvis::plot_oplsda()`.
#' OPLS-DA separates variation into predictive (related to group) and orthogonal (unrelated) components.
#' This step only works with binary classification (exactly 2 groups).
#' The upstream step supplies the experiment.
#'
#' @param pred_i Number of predictive components to include. Default is 1.
#' @param ortho_i Number of orthogonal components to include. Default is NA (automatic).
#' @param scale Logical indicating whether to scale the data. Default is TRUE.
#' @param plot_width Width of plots in inches. Default is 5.
#' @param plot_height Height of plots in inches. Default is 5.
#'
#' @inheritParams glystats::gly_oplsda
#' @inheritParams glyvis::plot_oplsda
#' @param groups Optional sample-named vector for plot colors. By default the scores use the model's grouping column.
#' @details Two-dimensional scores and loadings require the second plotted component in the fit. Variance and VIP plots also support one-component fits.
#'   `label` can mix sample IDs for the scores and variable IDs for the
#'   loading arrows retained by `top_n`.
#' @template step-route
#' @examples
#' step_oplsda()
#' step_oplsda(pred_i = 1, ortho_i = 1)
#' @seealso [glystats::gly_oplsda()], [glyvis::plot_oplsda()]
#' @export
step_oplsda <- function(
  .upstream = NULL,
  ...,
  pred_i = 1,
  ortho_i = NA,
  scale = TRUE,
  plot_width = 5,
  plot_height = 5,
  group_col = "group",
  add_info = TRUE,
  log_transform = NULL,
  groups = NULL,
  label = FALSE,
  add_ellipse = FALSE,
  point_size = 2,
  alpha = 0.8,
  top_n = NULL,
  y_type = "o1",
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  plot_args <- list(
    groups = groups,
    label = label,
    add_ellipse = add_ellipse,
    point_size = point_size,
    alpha = alpha,
    top_n = top_n,
    y_type = y_type,
    title = title,
    width = width,
    height = height,
    fontsize = fontsize,
    family = family,
    palette = palette
  )
  signature <- .step_signature(match.call())
  oplsda_args <- list(
    group_col = group_col,
    add_info = add_info,
    log_transform = log_transform
  )
  id <- "oplsda"

  step(
    .upstream = .upstream,
    id = id,
    connected = .exp_port(),
    label = "Orthogonal partial least squares discriminant analysis",
    run = function(ctx) {
      .run_oplsda(
        ctx,
        id = id,
        pred_i = pred_i,
        ortho_i = ortho_i,
        scale = scale,
        plot_width = plot_width,
        plot_args = plot_args,
        plot_height = plot_height,
        oplsda_args = oplsda_args
      )
    },
    packages = c("glystats", "glyvis", "ropls"),
    signature = signature,
    report = function(x) {
      .report_oplsda(x, id = id)
    },
    condition = function(ctx) {
      .condition_oplsda(ctx, group_col)
    }
  )
}

#' Run OPLS-DA
#'
#' @param ctx Analysis context.
#' @param id Step identifier.
#' @inheritParams step_oplsda
#' @param oplsda_args Additional arguments passed to `glystats::gly_oplsda()`.
#'
#' @returns Updated analysis context.
#' @noRd
.run_oplsda <- function(
  ctx,
  id,
  pred_i,
  ortho_i,
  scale,
  plot_width,
  plot_height,
  oplsda_args,
  plot_args = list()
) {
  exp <- ctx$data$exp
  oplsda_res <- rlang::exec(
    glystats::gly_oplsda,
    exp,
    pred_i = pred_i,
    ortho_i = ortho_i,
    scale = scale,
    !!!oplsda_args
  )
  if (is.null(plot_args$groups)) {
    plot_args$groups <- rlang::set_names(
      .get_sample_info(exp)[[oplsda_args$group_col %||% ctx$group_col]],
      oplsda_res$tidy_result$samples[[.stats_id_column(oplsda_res, "sample")]]
    )
  }
  tidy_res <- oplsda_res$tidy_result
  ctx <- ctx_add_data(
    ctx,
    paste0(id, "_id_column"),
    .stats_id_column(oplsda_res)
  )

  ctx <- ctx_add_data(ctx, paste0(id, "_raw_res"), oplsda_res$raw_result)
  ctx <- ctx_add_table(
    ctx,
    paste0(id, "_samples"),
    tidy_res$samples,
    paste0("OPLS-DA scores for each sample of the input experiment.")
  )
  ctx <- ctx_add_table(
    ctx,
    paste0(id, "_variables"),
    tidy_res$variables,
    paste0("OPLS-DA loadings for each variable of the input experiment.")
  )
  ctx <- ctx_add_table(
    ctx,
    paste0(id, "_variance"),
    tidy_res$variance,
    paste0("OPLS-DA explained variance of the input experiment.")
  )
  ctx <- ctx_add_table(
    ctx,
    paste0(id, "_vip"),
    tidy_res$vip,
    paste0("OPLS-DA VIP scores of the input experiment.")
  )
  ctx <- ctx_add_table(
    ctx,
    paste0(id, "_perm_test"),
    tidy_res$perm_test,
    paste0("OPLS-DA permutation test results of the input experiment.")
  )

  if ((plot_args$y_type %||% "o1") %in% names(tidy_res$samples)) {
    views <- .score_loading_args(oplsda_res, plot_args)
    p_scores <- rlang::exec(
      glyvis::plot_oplsda,
      oplsda_res,
      type = "scores",
      !!!views$scores
    )
    ctx <- ctx_add_plot(
      ctx,
      paste0(id, "_scores"),
      p_scores,
      paste0("OPLS-DA score plot colored by group of the input experiment."),
      width = plot_width,
      height = plot_height
    )
    p_loadings <- rlang::exec(
      glyvis::plot_oplsda,
      oplsda_res,
      type = "loadings",
      !!!views$loadings
    )
    ctx <- ctx_add_plot(
      ctx,
      paste0(id, "_loadings"),
      p_loadings,
      paste0("OPLS-DA loading plot of the input experiment."),
      width = plot_width,
      height = plot_height
    )
  }
  p_variance <- rlang::exec(
    glyvis::plot_oplsda,
    oplsda_res,
    type = "variance",
    !!!plot_args
  )
  ctx <- ctx_add_plot(
    ctx,
    paste0(id, "_variance"),
    p_variance,
    paste0("OPLS-DA variance plot of the input experiment."),
    width = plot_width,
    height = plot_height
  )
  p_vip <- rlang::exec(
    glyvis::plot_oplsda,
    oplsda_res,
    type = "vip",
    !!!plot_args
  )
  ctx_add_plot(
    ctx,
    paste0(id, "_vip"),
    p_vip,
    paste0("OPLS-DA VIP score plot of the input experiment."),
    width = plot_width,
    height = plot_height
  )
}

#' Report OPLS-DA results
#'
#' @param x Analysis context after running OPLS-DA.
#' @param id Step identifier.
#'
#' @returns A summary string for the report.
#' @noRd
.report_oplsda <- function(x, id) {
  raw_res <- x$data[[paste0(id, "_raw_res")]]
  model_df <- raw_res@modelDF
  r2y <- model_df[["R2Y"]][1]
  r2y_cum <- model_df[["R2Y(cum)"]][1]
  q2 <- model_df[["Q2"]][1]
  q2_cum <- model_df[["Q2(cum)"]][1]

  vip_tbl <- x$tables[[paste0(id, "_vip")]]
  n_vip_gt_1 <- sum(vip_tbl$vip > 1, na.rm = TRUE)

  top5 <- vip_tbl |>
    dplyr::arrange(dplyr::desc(.data$vip)) |>
    dplyr::slice_head(n = 5)
  id_col <- x$data[[paste0(id, "_id_column")]] %||% "variable"
  top5_vars <- top5[[id_col]]

  lines <- c(
    paste0(
      "Orthogonal partial least squares discriminant analysis (OPLS-DA) was performed."
    ),
    paste0(
      "Model fit: R2Y = ",
      round(r2y, 3),
      " (cumulative: ",
      round(r2y_cum, 3),
      "), Q2 = ",
      round(q2, 3),
      " (cumulative: ",
      round(q2_cum, 3),
      ")."
    ),
    paste0("Number of variables with VIP > 1: ", n_vip_gt_1, "."),
    paste0(
      "Top 5 discriminant variables: ",
      paste(top5_vars, collapse = ", "),
      "."
    )
  )
  paste(lines, collapse = "\n")
}

#' Check whether OPLS-DA should run
#'
#' @param ctx Analysis context.
#'
#' @returns A list with `check` and `reason`.
#' @noRd
.condition_oplsda <- function(ctx, group_col = ctx$group_col) {
  exp <- tryCatch(ctx$data$exp, error = function(e) NULL)
  if (is.null(exp)) {
    return(list(check = FALSE, reason = "Experiment not found."))
  }
  sample_info <- .get_sample_info(exp)
  if (!group_col %in% colnames(sample_info)) {
    return(list(
      check = FALSE,
      reason = paste0("Group column '", group_col, "' not found.")
    ))
  }
  group <- droplevels(as.factor(sample_info[[group_col]]))
  n_groups <- nlevels(group)
  if (n_groups != 2) {
    groups <- levels(group)
    list(
      check = FALSE,
      reason = paste0(
        "OPLS-DA requires exactly 2 groups, but found ",
        n_groups,
        " groups (",
        paste(groups, collapse = ", "),
        ")."
      )
    )
  } else {
    list(check = TRUE, reason = NULL)
  }
}
