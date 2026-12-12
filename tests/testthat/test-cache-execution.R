test_that("cached branches need no workers or timing observations", {
  history <- new.env(parent = emptyenv())
  local_mocked_bindings(
    .auto_history = history,
    .auto_capacity = function() stop("unexpected capacity check"),
    forge_pool = function(...) stop("unexpected worker startup")
  )
  exp <- glyexp::real_experiment2[1:4, 1:12]
  bp <- blueprint(step_filter_col(), step_filter_row())
  cache <- forge_cache()
  first <- forge_analysis(exp, bp, cache = cache)
  timings <- history$records

  auto <- forge_analysis(exp, bp, cache = cache, workers = "auto")
  expect_identical(auto$meta$execution$workers, 1L)
  expect_identical(auto$meta$execution$serial, 0)
  expect_identical(auto$meta$execution$reason, "all steps cached")
  expect_identical(auto$data, first$data)
  manual <- forge_analysis(exp, bp, cache = cache, workers = 2L)
  expect_identical(manual$data, first$data)
  expect_identical(history$records, timings)

  # Only a single chain remains, even though the full blueprint forks.
  edited <- blueprint(
    step_filter_row(),
    step_filter_col(NULL, TRUE) |> step_filter_row()
  )
  result <- forge_analysis(exp, edited, cache = cache, workers = 2L)
  expect_true(result$meta$nodes$node_1$cached)
  expect_false(result$meta$nodes$node_2$cached)
  expect_false(result$meta$nodes$node_3$cached)
  expect_identical(result$meta$steps, paste0("node_", 1:3))
  expect_length(history$records, 4L)
})

test_that("automatic planning combines pending children of separate cached parents", {
  history <- new.env(parent = emptyenv())
  local_mocked_bindings(
    .auto_history = history,
    .auto_capacity = function() list(cores = 4L, free_mb = 16000)
  )
  exp <- glyexp::real_experiment2[1:4, 1:12]
  cache <- forge_cache()
  parents <- blueprint(step_filter_col(), step_filter_row())
  bp <- blueprint(
    step_filter_col() |> step_filter_row(TRUE),
    step_filter_row() |> step_filter_col(TRUE)
  )
  # Teach the planner the duration of both children without caching them.
  invisible(forge_analysis(exp, bp))
  invisible(forge_analysis(exp, parents, cache = cache))
  for (key in names(history$records)) {
    history$records[[key]]$local <- 0.1
  }
  result <- forge_analysis(exp, bp, cache = cache, workers = "auto")
  expect_identical(
    unname(vapply(result$meta$nodes, "[[", logical(1), "cached")),
    c(TRUE, FALSE, TRUE, FALSE)
  )
  expect_identical(result$meta$execution$workers, 1L)
  expect_equal(result$meta$execution$serial, 0.2)
  expect_identical(result$data, forge_analysis(exp, bp)$data)
})

test_that("cached outputs feed workers and worker results are reusable locally", {
  skip_on_cran()
  skip_if_not_installed("mirai", minimum_version = "2.6.0")
  exp <- glyexp::real_experiment2[1:6, 1:12]
  exp$group <- rep(c("A", "B"), 6)
  cache <- forge_cache()
  pool <- forge_pool(2L)
  withr::defer(close_pool(pool))
  prefix <- step_filter_row(NULL, !is.na(.variable))
  invisible(forge_analysis(exp, blueprint(prefix), cache = cache))
  bp <- blueprint(
    prefix |>
      fork(
        left = step_filter_col(NULL, group == "A"),
        right = step_filter_col(NULL, group == "B")
      )
  )
  remote <- forge_analysis(exp, bp, cache = cache, pool = pool)
  expect_identical(
    unname(vapply(remote$meta$nodes, "[[", logical(1), "cached")),
    c(TRUE, FALSE, FALSE)
  )
  expect_identical(pool$seen, "filter_col")
  expect_true(all(remote$data$node_2$group == "A"))
  expect_true(all(remote$data$node_3$group == "B"))
  local <- forge_analysis(exp, bp, cache = cache)
  expect_true(all(vapply(local$meta$nodes, "[[", logical(1), "cached")))
  expect_identical(local$data, remote$data)
  expect_identical(local$meta$steps, paste0("node_", 1:3))
})
