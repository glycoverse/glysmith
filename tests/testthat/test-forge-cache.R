cache_hits <- function(x) {
  unname(vapply(x$meta$nodes, "[[", logical(1), "cached"))
}

test_that("rebuilding a blueprint reuses only unchanged routes and prefixes", {
  exp <- glyexp::real_experiment2[1:6, 1:12]
  exp$group <- rep(c("A", "B"), 6)
  cache <- forge_cache()
  expect_s3_class(cache, "glysmith_cache")
  make <- function(group_name) {
    blueprint(
      step_filter_row(NULL, !is.na(.variable)) |>
        fork(
          selection = step_filter_col(NULL, group == group_name) |>
            step_filter_row(),
          summary = step_ident_overview()
        )
    )
  }
  calls <- character()
  evaluate <- .connected_node
  local_mocked_bindings(
    .connected_node = function(node, ...) {
      calls <<- c(calls, node$id)
      evaluate(node, ...)
    }
  )
  ids <- paste0("node_", 1:4)
  first <- forge_analysis(exp, make("A"), cache = cache)
  expect_identical(calls, ids)
  expect_false(any(cache_hits(first)))
  expect_output(print(cache), "4 stored results")

  events <- list()
  calls <- character()
  record <- function(event) events[[length(events) + 1L]] <<- event
  repeat_run <- forge_analysis(
    exp,
    make("A"),
    cache = cache,
    on_progress = record
  )
  expect_length(calls, 0)
  expect_true(all(cache_hits(repeat_run)))
  expect_identical(repeat_run$data, first$data)
  expect_identical(repeat_run$tables, first$tables)
  expect_identical(repeat_run$meta$logs, first$meta$logs)
  expect_identical(repeat_run$meta$reports, first$meta$reports)
  expect_identical(repeat_run$meta$explanation, first$meta$explanation)
  expect_identical(vapply(events, "[[", "", "id"), ids)
  expect_true(all(vapply(events, "[[", logical(1), "cached")))
  expect_identical(vapply(events, "[[", "", "status"), rep("success", 4))

  events <- list()
  edited <- forge_analysis(exp, make("B"), cache = cache, on_progress = record)
  expect_identical(calls, ids[2:3])
  expect_identical(cache_hits(edited), c(TRUE, FALSE, FALSE, TRUE))
  expect_identical(edited$meta$steps, ids)
  expect_true(all(edited$data$node_3$group == "B"))
  expect_true(all(first$data$node_3$group == "A"))
  expect_identical(
    vapply(Filter(function(e) !e$cached, events), "[[", "", "status"),
    rep(c("running", "success"), 2)
  )
  expect_identical(edited$data, forge_analysis(exp, make("B"))$data)
  expect_output(print(cache), "4 stored results")
})

test_that("current node IDs and routes label reused tables and reports", {
  exp <- glyexp::real_experiment2[1:4, 1:12]
  cache <- forge_cache()
  bp <- blueprint(old = step_ident_overview())
  a <- forge_analysis(exp, bp, cache = cache)
  moved <- blueprint(step_filter_col(), renamed = step_ident_overview())
  b <- forge_analysis(exp, moved, cache = cache)
  expect_identical(cache_hits(b), c(FALSE, TRUE))
  expect_identical(b$meta$nodes$node_2$route, "renamed")
  expect_named(b$tables, "node_2__summary")
  expect_identical(b$tables$node_2__summary, a$tables$node_1__summary)
  expect_named(b$meta$explanation, "tables$node_2__summary")
  expect_identical(b$meta$reports$node_2, a$meta$reports$node_1)
  expect_identical(b$exp, b$data$root)

  # Only the previous completed run remains in the cache.
  expect_true(all(cache_hits(forge_analysis(exp, bp, cache = cache))))
  expect_identical(
    cache_hits(forge_analysis(exp, moved, cache = cache)),
    c(FALSE, TRUE)
  )
  expect_invisible(clear_cache(cache))
  expect_output(print(cache), "0 stored results")
  fresh <- forge_analysis(exp, bp, cache = cache)
  expect_false(any(cache_hits(fresh)))
  expect_null(forge_analysis(exp, bp)$meta$nodes$node_1$cached)
})

test_that("cache checks full data, annotations, group column and filter values", {
  exp <- glyexp::real_experiment2[1:6, 1:12]
  exp$group <- exp$other <- rep(c("A", "B"), 6)
  selected <- "A"
  bp <- blueprint(
    step_filter_col(NULL, group == .env$selected) |> step_filter_row()
  )
  cache <- forge_cache()
  run <- function(x = exp, group = "group") {
    forge_analysis(x, bp, group, cache = cache)
  }

  expect_false(any(cache_hits(run())))
  expect_true(all(cache_hits(run())))
  selected <- "B"
  x <- run()
  expect_false(any(cache_hits(x)))
  expect_true(all(x$exp$group == "B"))
  expect_true(all(cache_hits(run())))
  expect_false(any(cache_hits(run(group = "other"))))
  expect_true(all(cache_hits(run(group = "other"))))

  changed <- exp
  SummarizedExperiment::assay(changed)[2, 4] <- 101.75
  expect_false(any(cache_hits(run(changed, "other"))))
  SummarizedExperiment::rowData(changed)$new <- seq_len(nrow(exp))
  expect_false(any(cache_hits(run(changed, "other"))))
  changed$batch <- seq_len(ncol(exp))
  expect_false(any(cache_hits(run(changed, "other"))))
  S4Vectors::metadata(changed)$note <- "updated"
  expect_false(any(cache_hits(run(changed, "other"))))
  expect_true(all(cache_hits(run(changed, "other"))))
})

test_that("errors, skips and dynamic expressions cannot seed a cache hit", {
  exp <- glyexp::real_experiment2[1:4, 1:12]
  cache <- forge_cache()
  attempts <- 0L
  dynamic <- function(x) {
    attempts <<- attempts + 1L
    x
  }
  bp <- blueprint(
    step_filter_row(NULL, FALSE) |> step_filter_col() |> step_filter_row(),
    step_filter_col(NULL, missing_column == 1) |> step_filter_row(),
    step_filter_row(NULL, dynamic(TRUE)) |> step_filter_col()
  )
  run <- function() suppressMessages(forge_analysis(exp, bp, cache = cache))
  a <- run()
  b <- run()
  expect_identical(attempts, 2L)
  expect_identical(cache_hits(b), c(TRUE, rep(FALSE, 6)))
  expect_identical(
    unname(vapply(b$meta$nodes, "[[", "", "status")),
    c(
      "success",
      "skipped",
      "blocked",
      "failed",
      "blocked",
      "success",
      "success"
    )
  )
  expect_identical(a$meta$nodes$node_5$reason, b$meta$nodes$node_5$reason)
})

test_that("a cache is private to one call and survives an interrupted edit", {
  exp <- glyexp::real_experiment2[1:4, 1:12]
  bp <- blueprint(step_filter_col())
  cache <- forge_cache()
  expect_error(forge_analysis(exp, bp, cache = TRUE), "forge_cache")
  expect_error(clear_cache(NULL), "forge_cache")
  expect_false(any(cache_hits(forge_analysis(exp, bp, cache = cache))))
  abort <- function(e) {
    if (e$index == 2L) {
      expect_error(clear_cache(cache), "in use")
      expect_error(forge_analysis(exp, bp, cache = cache), "in use")
      stop("observer error")
    }
  }
  edit <- blueprint(step_filter_row(), step_filter_col(NULL, TRUE))
  expect_error(
    forge_analysis(exp, edit, cache = cache, on_progress = abort),
    "observer error"
  )
  expect_true(all(cache_hits(forge_analysis(exp, bp, cache = cache))))
  cache$owner <- -1L
  expect_error(forge_analysis(exp, bp, cache = cache), "different R session")
})

test_that("explicit imputation seeds distinguish otherwise identical steps", {
  skip_if_not_installed("glyclean", "0.17.1")
  exp <- glyexp::real_experiment2[1:6, 1:12]
  cache <- forge_cache()
  make <- function(seed) {
    blueprint(
      step_filter_row() |>
        step_impute(method = "min_prob", seed = seed) |>
        step_filter_col()
    )
  }
  a <- forge_analysis(exp, make(1), cache = cache)
  b <- forge_analysis(exp, make(1), cache = cache)
  c <- forge_analysis(exp, make(2), cache = cache)
  expect_identical(a$meta$nodes$node_2$step, c$meta$nodes$node_2$step)
  expect_true(all(cache_hits(b)))
  expect_identical(cache_hits(c), c(TRUE, FALSE, FALSE))
  expect_identical(c$exp, forge_analysis(exp, make(2))$exp)
})

test_that("matching does not evaluate lazy calls on blocked steps or before their seeds", {
  cache <- forge_cache()
  exp <- glyexp::real_experiment2[1:4, 1:12]
  invisible(forge_analysis(exp, blueprint(step_filter_col()), cache = cache))
  calls <- 0L
  draw <- function() {
    calls <<- calls + 1L
    stats::runif(1)
  }
  make <- function(option) blueprint(step_ident_overview(count_struct = option))
  local_mocked_bindings(
    .run_ident_overview = function(ctx, count_struct) {
      ctx_add_table(ctx, "summary", data.frame(item = "test", n = count_struct))
    }
  )
  run <- function(cache = NULL) {
    withr::with_seed(
      10L,
      forge_analysis(exp, make(draw()), workers = "auto", cache = cache)
    )
  }
  expect_identical(run(cache)$tables, run()$tables)
  expect_identical(calls, 2L)
  blocked <- blueprint(
    step_filter_row(NULL, missing_col == 0) |>
      step_ident_overview(count_struct = draw())
  )
  b <- suppressMessages(forge_analysis(exp, blocked, cache = cache))
  expect_identical(b$meta$nodes$node_2$status, "blocked")
  expect_identical(calls, 2L)
})
