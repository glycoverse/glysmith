test_that("costs transfer across route names and seeds, with distinct inputs", {
  exp <- glyexp::real_experiment2
  keys <- function(bp, x = exp) .auto_keys(.compile_blueprint(bp)$nodes, x)
  a <- step_impute(method = "miss_forest", seed = 13)
  b <- step_impute(method = "miss_forest", seed = 19)
  c <- step_impute(method = "min_prob", seed = 13)
  original <- keys(blueprint(first = a))
  expect_identical(keys(blueprint(c, second = b))[2], original)
  expect_false(identical(keys(blueprint(c)), original))
  expect_false(identical(
    keys(blueprint(step_remove() |> fork(b)))[2],
    original
  ))
  expect_false(identical(keys(blueprint(a), exp[1:4, ]), original))
  # Planning must not evaluate a quoted predicate or constructor argument.
  lazy <- blueprint(
    step_filter_col(NULL, group == stop("predicate evaluated")),
    step_heatmap(plot_width = stop("argument evaluated"))
  )
  expect_length(keys(lazy), 2L)
})

test_that("recording retains bounded local and remote histories only for success", {
  cache <- new.env(parent = emptyenv())
  local_mocked_bindings(.auto_history = cache)
  record <- function(key, seconds, kind = "local", status = "success") {
    .auto_record(key, seconds, list(status = status), kind, 2)
  }
  for (status in c("failed", "skipped", "blocked")) {
    record("bad", 0, status = status)
  }
  expect_null(cache$records)
  for (i in 1:7) {
    record("a", i)
  }
  record("a", 25, "first2")
  record("a", 9, "warm2")
  expect_identical(cache$records$a$local, 3:7)
  expect_equal(cache$records$a$first2, 25)
  expect_equal(cache$records$a$warm2, 9)
  for (i in 1:255) {
    record(paste0("test", i), 1)
  }
  record("a", 9)
  record("b", 3)
  expect_length(cache$records, 256L)
  expect_null(cache$records[["test1"]])
  expect_equal(cache$records$a$local, 4:7 |> c(9))
})

test_that("successful local analyses inform subsequent automatic decisions", {
  cache <- new.env(parent = emptyenv())
  local_mocked_bindings(.auto_history = cache, .auto_limit = function(...) 2L)
  exp <- glyexp::real_experiment2[1:4, 1:12]
  probe <- step("probe", "Probe", identity)
  bp <- blueprint(probe, probe)
  nodes <- .compile_blueprint(bp)$nodes
  keys <- .auto_keys(nodes, exp)
  decide <- function(pool = NULL) .auto_estimate(nodes, exp, pool, keys)
  expect_true(is.na(decide()$serial))
  # A manual run of a different blueprint supplies the missing step estimate.
  invisible(forge_analysis(exp, blueprint(probe)))
  expect_true(is.finite(decide()$serial))
  # Supply controlled timings, independent of machine load.
  cache$records[[keys[1]]]$local <- 10
  expect_identical(decide()$workers, 1L)
  ready <- list(workers = 2L, setup = NULL, seen = "probe")
  expect_identical(decide(ready)$workers, 2L)
  cache$records[[keys[1]]]$plots <- TRUE
  expect_identical(decide(ready)$workers, 1L)
  cache$records[[keys[1]]]$first2 <- 25
  cache$records[[keys[1]]]$warm4 <- 25
  cache$records[[keys[1]]]$warm2 <- 12
  expect_identical(decide(ready)$workers, 2L)
  expect_identical(decide(list(workers = 2L))$workers, 1L)
  cache$records[[keys[1]]]$warm2 <- 25
  expect_identical(decide(ready)$workers, 1L)
})
