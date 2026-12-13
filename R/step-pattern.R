#' Find abundance profiles that follow a group template
#'
#' Correlate each feature with a numeric score assigned to each sample by
#' group. The `pattern_hunter` table includes correlations in both directions.
#' The `pattern_trends` plot compares group means on the input scale in the
#' order of the template names. It shows the strongest absolute correlations.
#' @inheritParams glystats::gly_pattern_hunter
#' @param n_top Number of trends to show. Set to zero to omit the plot.
#' @param plot_width,plot_height Plot dimensions in inches.
#' @template step-route
#' @examples
#' blueprint(step_pattern_hunter(template = c(A = 0, B = 1, C = 2)) |>
#'   step_filter_pattern(cor_cutoff = 0.7) |> step_heatmap())
#' @export
step_pattern_hunter <- function(
  .upstream = NULL,
  ...,
  template = NULL,
  group_col = "group",
  method = "pearson",
  p_adj_method = "BH",
  add_info = TRUE,
  log_transform = NULL,
  n_top = 9L,
  plot_width = 8,
  plot_height = 6
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_count(n_top)
  if (!is.null(template)) {
    checkmate::assert_numeric(
      template,
      min.len = 2L,
      finite = TRUE,
      any.missing = FALSE,
      names = "unique"
    )
  }
  args <- list(
    template = template,
    group_col = group_col,
    method = method,
    p_adj_method = p_adj_method,
    add_info = add_info,
    log_transform = log_transform
  )
  step(
    .upstream = .upstream,
    id = "pattern_hunter",
    label = "Group template correlation",
    packages = "glystats",
    signature = .step_signature(match.call()),
    connected = .model_port("pattern", group_col),
    run = function(ctx) {
      exp <- ctx$data$exp
      if (is.null(args$template)) {
        cli::cli_abort(
          "Supply a named numeric {.arg template} with a score for each group."
        )
      }
      fit <- rlang::exec(glystats::gly_pattern_hunter, exp, !!!args)
      tbl <- glystats::get_tidy_result(fit)
      ctx <- ctx |>
        ctx_add_data("dea_res", fit) |>
        ctx_add_table(
          "pattern_hunter",
          tbl,
          "Signed correlations with the group template."
        )
      top <- utils::head(order(-abs(tbl$cor), na.last = NA), n_top)
      if (length(top)) {
        groups <- .get_sample_info(exp)[[fit$group_col]]
        mat <- SummarizedExperiment::assay(exp)[top, , drop = FALSE]
        feature_ids <- tbl[[.stats_id_column(fit)]][top]
        labels <- names(fit$template)
        means <- do.call(
          cbind,
          lapply(labels, function(g) {
            rowMeans(mat[, groups == g, drop = FALSE], na.rm = TRUE)
          })
        )
        trends <- tibble::tibble(
          group = factor(rep(labels, each = length(top)), levels = labels),
          feature = factor(
            rep(feature_ids, length(labels)),
            levels = feature_ids
          ),
          abundance = as.vector(means)
        )
        p <- ggplot2::ggplot(
          trends,
          ggplot2::aes(.data$group, .data$abundance, group = 1)
        ) +
          ggplot2::geom_line(colour = "#285577", na.rm = TRUE) +
          ggplot2::geom_point(colour = "#147F83", na.rm = TRUE) +
          ggplot2::facet_wrap(ggplot2::vars(.data$feature), scales = "free_y") +
          ggplot2::labs(
            x = NULL,
            y = "Group mean (input scale)",
            subtitle = paste(
              "Template",
              paste(labels, fit$template, sep = " = ", collapse = ", ")
            )
          ) +
          ggplot2::theme_minimal()
        ctx <- ctx_add_plot(
          ctx,
          "pattern_trends",
          p,
          "Top absolute template correlations.",
          plot_width,
          plot_height
        )
      }
      ctx
    },
    report = function(x) {
      r <- x$tables$pattern_hunter$cor
      sprintf(
        "The template had positive correlations with %d variables and negative correlations with %d.",
        sum(r > 0, na.rm = TRUE),
        sum(r < 0, na.rm = TRUE)
      )
    }
  )
}

#' Select features by template correlation
#'
#' Return the original experiment restricted to passing rows. Missing
#' correlations and missing requested p-values are excluded.
#' @param cor_cutoff Minimum absolute correlation, from 0 to 1.
#' @param direction Keep either sign, only positive or only negative correlations.
#' @param p_adj_cutoff,p_val_cutoff Maximum adjusted or raw p-value.
#'   Set either cutoff to `NULL` to disable it.
#' @template step-route
#' @examples
#' blueprint(step_pattern_hunter(template = c(H = 0, C = 1)) |>
#'   step_filter_pattern(direction = "negative"))
#' @export
step_filter_pattern <- function(
  .upstream = NULL,
  ...,
  cor_cutoff = 0.7,
  direction = c("both", "positive", "negative"),
  p_adj_cutoff = 0.05,
  p_val_cutoff = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  direction <- rlang::arg_match(direction)
  checkmate::assert_number(cor_cutoff, lower = 0, upper = 1)
  checkmate::assert_number(p_adj_cutoff, lower = 0, upper = 1, null.ok = TRUE)
  checkmate::assert_number(p_val_cutoff, lower = 0, upper = 1, null.ok = TRUE)
  step(
    .upstream = .upstream,
    id = "filter_pattern",
    label = "Filter template correlations",
    connected = .fit_port("filtered_exp", "selected", "pattern"),
    signature = .step_signature(match.call()),
    run = function(ctx) {
      tbl <- ctx$data$dea_res$tidy_result
      keep <- is.finite(tbl$cor) & abs(tbl$cor) >= cor_cutoff
      if (direction == "positive") {
        keep <- keep & tbl$cor > 0
      }
      if (direction == "negative") {
        keep <- keep & tbl$cor < 0
      }
      if (!is.null(p_adj_cutoff)) {
        if (!"p_adj" %in% names(tbl)) {
          cli::cli_abort(
            "No adjusted p-values. Set {.arg p_adj_cutoff} to NULL."
          )
        }
        keep <- keep & tbl$p_adj <= p_adj_cutoff
      }
      if (!is.null(p_val_cutoff)) {
        keep <- keep & tbl$p_val <= p_val_cutoff
      }
      ctx_add_data(ctx, "selected", ctx$data$exp[which(keep), ])
    }
  )
}
