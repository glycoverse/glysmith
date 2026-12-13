#' Fit a formula-based linear model
#'
#' Fit [glystats::gly_linear_model()] and store one row per feature and term
#' in `linear_model`. Use [step_filter_sig_vars()] with `term` to select a
#' coefficient or named contrast. A model coefficient need not be a fold change.
#'
#' @param formula One-sided formula over sample annotations. A string such as
#'   `"~ group * time + age"` is also accepted for simple model terms.
#' @inheritParams glystats::gly_linear_model
#' @template step-route
#' @examples
#' blueprint(step_linear_model(formula = ~ group + age) |>
#'   step_filter_sig_vars(term = "age"))
#' @export
step_linear_model <- function(
  .upstream = NULL,
  ...,
  formula = ~group,
  contrasts = NULL,
  p_adj_method = "BH",
  add_info = TRUE,
  log_transform = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  if (is.character(formula)) {
    checkmate::assert_string(formula)
    expr <- rlang::parse_expr(formula)
    if (!rlang::is_call(expr, "~", n = 1L)) {
      cli::cli_abort("Supply a one-sided model formula.")
    }
    .check_model_terms(expr[[2L]])
    formula <- stats::as.formula(expr, env = baseenv())
  }
  if (!inherits(formula, "formula") || length(formula) != 2L) {
    cli::cli_abort("Supply a one-sided model formula.")
  }
  # limma evaluates text contrasts. Restrict them to arithmetic on coefficients.
  checkmate::assert_character(contrasts, any.missing = FALSE, null.ok = TRUE)
  for (contrast in contrasts) {
    .check_model_terms(rlang::parse_expr(contrast))
  }
  args <- list(
    formula = formula,
    contrasts = contrasts,
    p_adj_method = p_adj_method,
    add_info = add_info,
    log_transform = log_transform
  )
  step(
    .upstream = .upstream,
    id = "linear_model",
    label = "Linear model",
    connected = .model_port(
      "linear_model",
      filter_args = list(p_adj_cutoff = 0.05, fc_cutoff = NULL)
    ),
    packages = c("glystats", "limma"),
    signature = .step_signature(match.call()),
    run = function(ctx) {
      fit <- rlang::exec(glystats::gly_linear_model, ctx$data$exp, !!!args)
      ctx |>
        ctx_add_data("dea_res", fit) |>
        ctx_add_table(
          "linear_model",
          glystats::get_tidy_result(fit),
          "Estimates and tests for each fitted term or contrast."
        )
    },
    report = function(x) {
      terms <- unique(x$tables$linear_model$term)
      paste0(
        "Linear model results cover ",
        length(terms),
        " terms or contrasts across ",
        nrow(x$exp),
        " variables."
      )
    }
  )
}

.check_model_terms <- function(x) {
  if (is.symbol(x) || is.numeric(x)) {
    return(invisible())
  }
  if (
    is.call(x) &&
      is.symbol(x[[1L]]) &&
      as.character(x[[1L]]) %in% c("+", "-", "*", "/", ":", "^", "(")
  ) {
    lapply(as.list(x)[-1L], .check_model_terms)
    return(invisible())
  }
  cli::cli_abort(
    "Text model terms must use column names, numbers and arithmetic operators only."
  )
}

#' Test correlated sets of variables
#'
#' Fit a two-group Hotelling test to each supplied or automatically constructed
#' set. The tables `set_test_sets` and `set_test_members` describe joint tests
#' and member effects respectively. Significance is defined at the set level.
#' @inheritParams glystats::gly_set_test
#' @template step-route
#' @examples
#' blueprint(step_set_test(threshold = 0.8) |> step_bubble())
#' @export
step_set_test <- function(
  .upstream = NULL,
  ...,
  sets = NULL,
  group_col = "group",
  subject_col = NULL,
  method = "hotelling",
  p_adj_method = "BH",
  threshold = 0.9,
  correlation = "pearson",
  clustering = "connected",
  within = NULL,
  log_transform = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  args <- list(
    sets = sets,
    group_col = group_col,
    subject_col = subject_col,
    method = method,
    p_adj_method = p_adj_method,
    threshold = threshold,
    correlation = correlation,
    clustering = clustering,
    within = within,
    log_transform = log_transform
  )
  step(
    .upstream = .upstream,
    id = "set_test",
    label = "Correlated set test",
    connected = .model_port("set_test", group_col),
    packages = "glystats",
    signature = .step_signature(match.call()),
    run = function(ctx) {
      fit <- rlang::exec(glystats::gly_set_test, ctx$data$exp, !!!args)
      sets <- glystats::get_tidy_result(fit, "sets")
      # Preserve the native estimates in the fit and the member-level table.
      for (key in names(sets)[vapply(sets, is.list, logical(1))]) {
        sets[[key]] <- vapply(
          sets[[key]],
          function(values) {
            paste(values, collapse = ", ")
          },
          character(1)
        )
      }
      ctx |>
        ctx_add_data("dea_res", fit) |>
        ctx_add_table(
          "set_test_sets",
          sets,
          "Joint test statistics, effect sizes and fit status by set."
        ) |>
        ctx_add_table(
          "set_test_members",
          glystats::get_tidy_result(fit, "members"),
          "Marginal estimates and correlations for each member of a tested set."
        )
    },
    report = function(x) {
      tbl <- x$tables$set_test_sets
      sprintf(
        "Joint tests returned finite p-values for %d of %d sets.",
        sum(is.finite(tbl$p_val)),
        nrow(tbl)
      )
    }
  )
}

#' Plot effect size and significance from a fitted analysis
#'
#' Connect to a differential, set, linear model, Cox or correlation fit.
#' [glyvis::plot_bubble()] shows up to ten rows by default. Set `variables`
#' to select identifiers explicitly. Choose `p_col = "p_val"` when fitting
#' without multiple testing adjustment.
#' @inheritParams glyvis::plot_bubble
#' @param plot_width,plot_height Export dimensions in inches. The default
#'   7 by 5 inch page expands along each unspecified dimension to fit the plot.
#' @template step-route
#' @examples
#' blueprint(step_dea_limma() |> step_bubble())
#' @export
step_bubble <- function(
  .upstream = NULL,
  ...,
  variables = NULL,
  p_col = "p_adj",
  alpha = 0.85,
  max_size = 5,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL,
  plot_width = 7,
  plot_height = 5
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_choice(p_col, c("p_adj", "p_val"))
  auto_size <- c(missing(plot_width), missing(plot_height))
  args <- list(
    variables = variables,
    p_col = p_col,
    alpha = alpha,
    max_size = max_size,
    title = title,
    width = width,
    height = height,
    fontsize = fontsize,
    family = family,
    palette = palette
  )
  step(
    .upstream = .upstream,
    id = "bubble",
    label = "Test result bubble plot",
    connected = .fit_port(
      accepts = c(
        "contrast",
        "omnibus",
        "linear_model",
        "set_test",
        "cox",
        "correlation"
      )
    ),
    packages = "glyvis",
    signature = .step_signature(match.call()),
    condition = function(ctx) {
      fit <- ctx$data$dea_res
      if (
        inherits(fit, "glystats_set_test_res") &&
          !any(is.finite(fit$tidy_result$sets$p_val))
      ) {
        return(list(check = FALSE, reason = "No sets have estimable p-values."))
      }
      list(check = TRUE)
    },
    run = function(ctx) {
      plot <- rlang::exec(glyvis::plot_bubble, ctx$data$dea_res, !!!args)
      .add_glyvis_plot(
        ctx,
        "bubble",
        plot,
        "Effect magnitude and significance of fitted results.",
        plot_width,
        plot_height,
        auto_size
      )
    }
  )
}

#' Calculate pairwise abundance fold changes
#'
#' Store pairwise log2 fold changes in `fold_change`. The group order follows
#' the levels of the grouping variable. Log-ratio coordinates are unsupported.
#' @inheritParams glystats::gly_fold_change
#' @template step-route
#' @examples
#' blueprint(step_fold_change())
#' @export
step_fold_change <- function(
  .upstream = NULL,
  ...,
  group_col = "group",
  add_info = TRUE,
  log_transform = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  step(
    .upstream = .upstream,
    id = "fold_change",
    label = "Pairwise fold changes",
    packages = "glystats",
    signature = .step_signature(match.call()),
    condition = function(ctx) {
      list(
        check = !identical(glyexp::get_scale(ctx$data$exp), "logx"),
        reason = "Fold changes are undefined for logx data."
      )
    },
    run = function(ctx) {
      fit <- glystats::gly_fold_change(
        ctx$data$exp,
        group_col = group_col,
        add_info = add_info,
        log_transform = log_transform
      )
      ctx |>
        ctx_add_data("fold_change", fit) |>
        ctx_add_table(
          "fold_change",
          glystats::get_tidy_result(fit),
          "Pairwise log2 fold changes by variable."
        )
    }
  )
}
