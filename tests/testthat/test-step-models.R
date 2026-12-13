test_that("fit types reject incompatible filters and plots before execution", {
  expect_error(step_set_test() |> step_filter_sig_vars(), "requires")
  expect_error(step_linear_model() |> step_volcano(), "requires")
  expect_error(
    step_dea_ancova() |> step_filter_sig_vars(term = "age"),
    "requires"
  )
  expect_error(step_fold_change() |> step_bubble(), "terminal")
  expect_error(step_linear_model(formula = "y ~ group"), "one-sided")
  expect_error(step_linear_model(formula = "~ fn(age)"), "arithmetic")
  expect_error(step_linear_model(contrasts = c(a = "fn(age)")), "arithmetic")
})

test_that("model term and adjusted group tests pass the right fit to downstream filters", {
  skip_if_not_installed("glystats", "0.16.0")
  skip_if_not_installed("limma")
  x <- step_fixture(groups = 3)
  bp <- blueprint(
    step_linear_model(formula = "~ age + group") |>
      step_filter_sig_vars(term = "age", p_adj_cutoff = 0.8),
    step_dea_ancova(covariate_cols = "age") |> step_filter_sig_vars(),
    step_fold_change()
  )
  res <- forge_analysis(x, bp)
  expect_nodes_ok(res)
  model <- glystats::gly_linear_model(x, ~ age + group)
  expect_equal(res$tables$node_1__linear_model, model$tidy_result)
  expect_equal(
    res$data$node_2,
    glystats::filter_sig_vars(
      x,
      model,
      term = "age",
      p_adj_cutoff = 0.8,
      fc_cutoff = NULL
    )
  )
  ancova <- suppressMessages(glystats::gly_ancova(x, covariate_cols = "age"))
  expect_equal(res$tables$node_3__dea_main_test, ancova$tidy_result$main_test)
  expect_equal(
    res$tables$node_3__dea_post_hoc_test,
    ancova$tidy_result$post_hoc_test
  )
  expect_equal(
    res$data$node_4,
    glystats::filter_sig_vars(x, ancova, fc_cutoff = NULL)
  )
  expect_equal(
    res$tables$node_5__fold_change,
    suppressMessages(glystats::gly_fold_change(x))$tidy_result
  )
})

test_that("set tests retain membership and supply reusable bubble plots", {
  skip_if_not_installed("glystats", "0.16.0")
  skip_if_not_installed("glyvis", "0.11.0")
  x <- step_fixture()
  sets <- list(first = rownames(x)[1:2], second = rownames(x)[3:4])
  res <- forge_analysis(
    x,
    blueprint(
      step_set_test(sets = sets) |>
        fork(step_bubble(), step_bubble(variables = "first")),
      step_dea_ttest(p_adj_method = NULL) |> step_bubble(p_col = "p_val"),
      step_linear_model(formula = ~ age + group) |> step_bubble(),
      step_dea_ancova(covariate_cols = "age") |> step_bubble()
    )
  )
  expect_nodes_ok(res)
  expect_s3_class(res$data$node_1, "glystats_set_test_res")
  expect_equal(
    res$tables$node_1__set_test_members,
    res$data$node_1$tidy_result$members
  )
  expect_equal(nrow(res$tables$node_1__set_test_sets), 2)
  expect_length(res$plots, 5)
  expect_equal(
    nrow(ggplot2::ggplot_build(cast_plot(res, "node_3__bubble"))$data[[1]]),
    1
  )
})

test_that("Cox and correlation fits remain available for bubble plots", {
  skip_if_not_installed("glyvis", "0.11.0")
  skip_if_not_installed("survival")
  x <- step_fixture(n = 6)
  x$time <- seq_len(ncol(x))
  x$event <- rep(c(0, 1, 1, 1), 2)
  result <- forge_analysis(
    x,
    blueprint(
      step_cox() |> step_bubble(),
      step_correlation() |> step_bubble(alpha = 0.4, max_size = 7)
    )
  )
  expect_nodes_ok(result)
  expect_s3_class(result$data$node_1, "glystats_cox_res")
  expect_s3_class(result$data$node_3, "glystats_cor_res")
  expect_true(all(
    c("node_2__bubble", "node_4__bubble") %in% names(result$plots)
  ))
  points <- ggplot2::layer_data(cast_plot(result, "node_4__bubble"))
  expect_equal(unique(points$alpha), 0.4)
  expect_equal(max(points$size), 7)
})
