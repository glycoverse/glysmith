test_that("every public analysis step enforces its documented named interface", {
  exports <- grep("^step_", getNamespaceExports("glysmith"), value = TRUE)
  topics <- .get_rd_database()
  for (name in exports) {
    constructor <- getExportedValue("glysmith", name)
    options <- names(formals(constructor))
    expect_identical(head(options, 2), c(".upstream", "..."))
    documented <- .get_rd_arguments(topics[[paste0(name, ".Rd")]])
    ai <- .filter_inquire_blueprint_args(name, documented)
    expect_identical(names(ai), options[-(1:2)], info = name)
    expect_error(constructor("mistaken option"), "first positional argument")
    expect_error(constructor(.up = NULL), "full argument name")
    if (!name %in% c("step_filter_row", "step_filter_col")) {
      expect_error(
        constructor(unlisted = 1),
        class = "rlib_error_dots_nonempty"
      )
    }
  }
  expect_error(step_heatmap(clust = FALSE), class = "rlib_error_dots_nonempty")
  expect_error(
    step_zero_to_na() |> step_heatmap(NULL),
    class = "rlib_error_dots_nonempty"
  )
  expect_error(step_pca(scale. = TRUE), class = "rlib_error_dots_nonempty")
  expect_error(
    step_preprocess(normalize_to_try = NULL),
    class = "rlib_error_dots_nonempty"
  )
  expect_error(
    .build_ai_route(quote(step_heatmap(.up = NULL))),
    "Unknown step argument"
  )
  expect_error(
    .build_ai_route(quote(step_heatmap(show_rown = TRUE))),
    "Unknown step argument"
  )
  expect_error(
    .build_ai_route(quote(step_pca(FALSE))),
    "first positional argument"
  )
  expect_identical(
    .build_ai_route(quote(
      step_zero_to_na() |> step_heatmap(scale = "none")
    ))$step$signature,
    (step_zero_to_na() |> step_heatmap(scale = "none"))$step$signature
  )
})

test_that("cleaning options are validated for the selected operation", {
  expect_error(step_impute(method = "zero", by = NULL), "by")
  expect_error(step_impute(method = "min_prob", k = 2), "k")
  expect_error(step_normalize(method = "rlr", n_iter = 2), "n_iter")
  expect_error(step_normalize(group_col = "batch"), "group_col")
  expect_error(step_remove(method = "low_cv", var_cutoff = 0), "var_cutoff")
  expect_error(
    step_correct_batch_effect(method = "limma", batch_col = NULL),
    "batch_col"
  )
  expect_error(step_plot_qc(method = "rle", rep_col = NULL), "rep_col")
  expect_error(step_plot_qc(seed = 123), "seed")
  expect_error(step_plot_qc(method = "rep_scatter"), "rep_col")
})

test_that("auto batch correction distinguishes omission and explicit NULL at execution", {
  skip_if_not_installed("glyclean")
  calls <- list()
  local_mocked_bindings(
    auto_correct_batch_effect = function(
      exp,
      group_col = "group",
      batch_col = "batch"
    ) {
      calls[[length(calls) + 1L]] <<- list(
        missing(batch_col),
        batch_col,
        group_col
      )
      exp
    },
    .package = "glyclean"
  )
  exp <- glyexp::real_experiment2[1:4, 1:6]
  bp <- blueprint(
    step_correct_batch_effect() |>
      step_correct_batch_effect(batch_col = NULL, group_col = NULL)
  )
  res <- suppressMessages(forge_analysis(exp, bp))
  expect_identical(res$meta$nodes$node_2$status, "success")
  expect_identical(
    calls,
    list(list(TRUE, "batch", "group"), list(FALSE, NULL, NULL))
  )
})

test_that("a native ROC route draws the requested fit and a boxplot honors a small cap", {
  skip_if_not_installed("glyvis", "0.11.0")
  skip_if_not_installed("pROC")
  exp <- glyexp::real_experiment2[1:12, 1:12]
  exp$condition <- factor(rep(c("A", "B"), each = 6))
  mat <- withr::with_seed(183, matrix(stats::rlnorm(144), nrow = 12))
  dimnames(mat) <- dimnames(exp)
  SummarizedExperiment::assay(exp) <- mat
  bp <- blueprint(
    step_roc(
      group_col = "condition",
      pos_class = "A",
      log_transform = FALSE,
      add_info = FALSE
    ),
    step_dea_ttest(group_col = "condition", p_adj_method = NULL) |>
      step_filter_sig_vars(p_adj_cutoff = NULL, p_val_cutoff = 1) |>
      step_sig_boxplot(n_top = 3, title = "Three hits", points = FALSE)
  )
  res <- suppressMessages(forge_analysis(exp, bp))
  expect_identical(res$meta$nodes$node_4$status, "success")
  fit <- suppressMessages(glystats::gly_roc(
    exp,
    group_col = "condition",
    pos_class = "A",
    log_transform = FALSE,
    add_info = FALSE
  ))
  expect_equal(res$tables$node_1__roc_auc, fit$tidy_result$auc)
  top <- head(
    fit$tidy_result$auc$.variable[order(-fit$tidy_result$auc$auc)],
    10
  )
  fit$tidy_result$coords <- dplyr::filter(
    fit$tidy_result$coords,
    .data$.variable %in% top
  )
  fit$tidy_result$auc <- dplyr::filter(
    fit$tidy_result$auc,
    .data$.variable %in% top
  )
  expect_equal(
    cast_plot(res, "node_1__roc_curves")$data,
    glyvis::plot_roc(fit)$data
  )
  boxplot <- cast_plot(res, "node_4__sig_boxplot")
  expect_identical(boxplot$labels$title, "Three hits")
  layout <- ggplot2::ggplot_build(boxplot)$layout$layout
  dea <- res$tables$node_2__dea
  expected <- head(dea$.variable[order(dea$p_val)], 3)
  expect_setequal(as.character(layout$.variable), expected)
})

test_that("ROC display options keep the complete AUC table in both views", {
  x <- step_fixture(n = 16, per_group = 6)
  rownames(x) <- paste0("V", seq_len(nrow(x)))
  bp <- blueprint(
    step_roc(show_auc = FALSE),
    step_roc(type = "dotplot", auc_cutoff = 0.8, top_n = 12, show_ci = TRUE),
    step_roc(type = "dotplot", show_ci = FALSE)
  )
  res <- forge_analysis_se(x, bp)
  expect_nodes_ok(res)
  auc <- cast_table(res, "node_1__roc_auc")
  expect_equal(nrow(auc), nrow(x))
  expect_equal(cast_table(res, "node_2__roc_auc"), auc)
  curves <- cast_plot(res, "node_1__roc_curves")
  legend <- ggplot2::ggplot_build(curves)$plot$scales$get_scales("colour")
  expect_setequal(legend$get_labels(), head(auc$.variable[order(-auc$auc)], 10))

  ranked <- cast_plot(res, "node_2__roc_dotplot")
  expect_equal(ranked$data$auc, head(sort(auc$auc, decreasing = TRUE), 12))
  expect_equal(
    ranked$data$candidate == "Selected",
    unname(ranked$data$auc >= 0.8)
  )
  expect_match(ranked$labels$caption, "95%")
  all_vars <- cast_plot(res, "node_3__roc_dotplot")
  expect_equal(nrow(all_vars$data), nrow(x))
  expect_null(all_vars$labels$caption)

  expect_error(step_roc(show_ci = TRUE), "show_ci")
  expect_error(step_roc(type = "dotplot", show_auc = FALSE), "show_auc")
})
