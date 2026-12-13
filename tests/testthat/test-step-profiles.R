test_that("template scores retain direction and select original data rows", {
  skip_if_not_installed("glystats", "0.16.0")
  x <- step_fixture(groups = 3)
  target <- c(A = 0, C = 0, B = 1)
  res <- forge_analysis(
    x,
    blueprint(
      step_pattern_hunter(template = target, method = "spearman") |>
        fork(
          step_filter_pattern(
            direction = "positive",
            cor_cutoff = 0,
            p_adj_cutoff = NULL
          ),
          step_filter_pattern(
            direction = "negative",
            cor_cutoff = 0,
            p_adj_cutoff = NULL
          )
        )
    )
  )
  expect_nodes_ok(res)
  fit <- glystats::gly_pattern_hunter(x, target, method = "spearman")
  expect_equal(res$tables$node_1__pattern_hunter, fit$tidy_result)
  expect_equal(res$data$node_2, x[which(fit$tidy_result$cor > 0), ])
  expect_equal(res$data$node_3, x[which(fit$tidy_result$cor < 0), ])
  p <- cast_plot(res, "node_1__pattern_trends")
  expect_identical(levels(p$data$group), names(target))
  expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]), 27)
  expect_error(step_pattern_hunter(template = c(1, 2)), "names")
  expect_error(step_pattern_hunter() |> step_volcano(), "requires")
})

test_that("SAM and EBAM carry fitted calls and grids through independent routes", {
  skip_if_not_installed("glystats", "0.16.0")
  skip_if_not_installed("siggenes")
  x <- step_fixture(n = 400, per_group = 3)
  result <- forge_analysis(
    x,
    blueprint(
      step_dea_sam(delta = c(0.5, 1), n_perm = 20) |>
        fork(
          step_filter_calls(threshold = 1),
          step_filter_calls(q_cutoff = 0.1)
        ),
      step_dea_ebam(posterior_threshold = 0.9, n_perm = 20) |>
        step_filter_calls()
    )
  )
  expect_nodes_ok(result)
  sam <- suppressMessages(glystats::gly_sam(x, delta = 1, n_perm = 20))
  ebam <- suppressMessages(glystats::gly_ebam(x, n_perm = 20))
  expect_equal(result$data$node_2, x[which(sam$tidy_result$called), ])
  expect_equal(result$data$node_3, x[which(sam$tidy_result$q_value <= 0.1), ])
  expect_equal(result$data$node_5, x[which(ebam$tidy_result$called), ])
  expect_equal(result$tables$node_4__ebam_thresholds, ebam$thresholds)
  expect_equal(nrow(result$tables$node_1__sam_thresholds), 2)
  expect_error(step_dea_ebam() |> step_filter_calls(q_cutoff = 0.5), "requires")
  expect_error(step_dea_sam() |> step_filter_sig_vars(), "requires")
})
