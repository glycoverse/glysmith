#' Step: Volcano Plot
#'
#' @description
#' Create a volcano plot from DEA results using `glyvis::plot_volcano()`.
#'
#' This step requires one of the DEA steps to be run:
#' - [step_dea_limma()] (multi-group comparison is also supported)
#' - [step_dea_ttest()]
#' - [step_dea_wilcox()]
#'
#' The step skips results fitted on `"logx"` coordinates, including
#' [step_coda()] output, because the x-axis requires abundance fold changes.
#'
#' @details
#' Data required:
#' - `dea_res`: The DEA results from `glystats::gly_limma()`
#'
#' Plots generated:
#' - `volcano`: A volcano plot
#'
#' @param plot_width Width of the plot in inches. Default is 5.
#' @param plot_height Height of the plot in inches. Default is 6.
#' @inheritParams glyvis::plot_volcano
#'
#' @template step-route
#' @examples
#' step_volcano()
#' step_volcano(log2fc_cutoff = 2)
#' @seealso [glyvis::plot_volcano()]
#' @export
step_volcano <- function(
  .upstream = NULL,
  ...,
  log2fc_cutoff = 1,
  p_cutoff = 0.05,
  p_col = "p_adj",
  plot_width = 5,
  plot_height = 6,
  label = FALSE,
  point_size = 1.5,
  alpha = 0.7,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  signature <- .step_signature(match.call())
  step(
    .upstream = .upstream,
    id = "volcano",
    connected = .fit_port(accepts = "contrast"),
    label = "Volcano plot",
    condition = function(ctx) {
      .condition_volcano(ctx)
    },
    run = function(ctx) {
      .run_volcano(
        ctx,
        log2fc_cutoff = log2fc_cutoff,
        p_cutoff = p_cutoff,
        p_col = p_col,
        plot_width = plot_width,
        plot_height = plot_height,
        label = label,
        point_size = point_size,
        alpha = alpha,
        title = title,
        width = width,
        height = height,
        fontsize = fontsize,
        family = family,
        palette = palette
      )
    },
    packages = c("glystats", "glyvis", "EnhancedVolcano"),
    signature = signature
  )
}

#' Check whether volcano plotting should run
#'
#' @param ctx Analysis context.
#'
#' @returns A list with `check` and `reason`.
#' @noRd
.condition_volcano <- function(ctx) {
  dea_res <- ctx$data$dea_res
  if (.dea_uses_logx(dea_res)) {
    return(list(
      check = FALSE,
      reason = "volcano plots require abundance fold changes, which are undefined on the logx scale"
    ))
  }
  check <- !inherits(dea_res, "glystats_anova_res") &&
    !inherits(dea_res, "glystats_kruskal_res")
  reason <- "volcano plot is not supported for ANOVA or Kruskal-Wallis DEA results."
  list(check = check, reason = reason)
}

#' Run volcano plotting
#'
#' @param ctx Analysis context.
#' @inheritParams step_volcano
#'
#' @returns Updated analysis context.
#' @noRd
.run_volcano <- function(
  ctx,
  log2fc_cutoff,
  p_cutoff,
  p_col,
  plot_width,
  plot_height,
  ...
) {
  dea_res <- ctx_get_data(ctx, "dea_res")
  if (inherits(dea_res, "glystats_limma_res")) {
    .run_step_volcano_limma(
      ctx,
      log2fc_cutoff,
      p_cutoff,
      p_col,
      plot_width,
      plot_height,
      ...
    )
  } else {
    .run_step_volcano_ttest_wilcox(
      ctx,
      log2fc_cutoff,
      p_cutoff,
      p_col,
      plot_width,
      plot_height,
      ...
    )
  }
}

#' Run volcano plots for limma contrasts
#'
#' @param ctx Analysis context.
#' @inheritParams step_volcano
#'
#' @returns Updated analysis context.
#' @noRd
.run_step_volcano_limma <- function(
  ctx,
  log2fc_cutoff,
  p_cutoff,
  p_col,
  plot_width,
  plot_height,
  ...
) {
  dea_res <- ctx_get_data(ctx, "dea_res")
  contrasts <- .get_unique_contrasts(dea_res)
  for (cont in contrasts) {
    plot_name <- paste0("volcano_", cont)
    p <- glyvis::plot_volcano(
      dea_res,
      log2fc_cutoff = log2fc_cutoff,
      p_cutoff = p_cutoff,
      p_col = p_col,
      contrast = cont,
      ...
    )
    ctx <- ctx_add_plot(
      ctx,
      plot_name,
      p,
      paste0("Volcano plot for the comparison of ", cont, "."),
      width = plot_width,
      height = plot_height
    )
  }
  ctx
}

#' Run a volcano plot for t-test or Wilcoxon results
#'
#' @param ctx Analysis context.
#' @inheritParams step_volcano
#'
#' @returns Updated analysis context.
#' @noRd
.run_step_volcano_ttest_wilcox <- function(
  ctx,
  log2fc_cutoff,
  p_cutoff,
  p_col,
  plot_width,
  plot_height,
  ...
) {
  dea_res <- ctx_get_data(ctx, "dea_res")
  p <- glyvis::plot_volcano(
    dea_res,
    log2fc_cutoff = log2fc_cutoff,
    p_cutoff = p_cutoff,
    p_col = p_col,
    ...
  )
  ctx_add_plot(
    ctx,
    "volcano",
    p,
    "Volcano plot",
    width = plot_width,
    height = plot_height
  )
}

#' Get unique contrasts from DEA results
#' @param dea_res DEA results from `glystats::gly_limma()`
#' @noRd
.get_unique_contrasts <- function(dea_res) {
  checkmate::assert_class(dea_res, "glystats_limma_res")
  tidy_res <- glystats::get_tidy_result(dea_res)
  unique(paste0(tidy_res$ref_group, "_vs_", tidy_res$test_group))
}
