test_that("automatic concurrency respects branches, cores and an existing pool", {
  cores <- 8L
  local_mocked_bindings(.auto_capacity = function() {
    list(cores = cores, free_mb = 16000)
  })
  exp <- glyexp::real_experiment2
  filter <- step_filter_col()
  nodes <- .compile_blueprint(blueprint(
    filter,
    filter,
    filter,
    filter,
    filter
  ))$nodes
  expect_identical(.auto_limit(nodes, exp, NULL), 4L)
  expect_identical(.auto_limit(nodes, exp, list(workers = 2L)), 2L)
  expect_identical(.auto_limit(nodes[1:3], exp, NULL), 3L)
  expect_identical(.auto_limit(nodes[1], exp, NULL), 1L)
  cores <- 2L
  expect_identical(.auto_limit(nodes, exp, NULL), 2L)
  cores <- 1L
  expect_identical(.auto_limit(nodes, exp, NULL), 1L)
})

test_that("automatic limits allow for threads after a split only", {
  local_mocked_bindings(.auto_capacity = function() {
    list(cores = 4L, free_mb = 16000)
  })
  withr::local_envvar(R_RANGER_NUM_THREADS = "2")
  exp <- glyexp::real_experiment2
  mf <- step_impute(method = "miss_forest")
  nodes <- .compile_blueprint(blueprint(mf, mf, mf, mf))$nodes
  expect_identical(.auto_limit(nodes, exp, NULL), 2L)
  withr::local_envvar(R_RANGER_NUM_THREADS = "0")
  expect_identical(.auto_limit(nodes, exp, NULL), 1L)
  filter <- step_filter_col()
  prefix <- .compile_blueprint(blueprint(mf |> fork(filter, filter)))$nodes
  expect_identical(.auto_limit(prefix, exp, NULL), 2L)
})

test_that("unknown or insufficient memory keeps automatic execution local", {
  capacity <- NULL
  local_mocked_bindings(.auto_capacity = function() capacity)
  exp <- glyexp::real_experiment2
  nodes <- .compile_blueprint(blueprint(
    step_filter_col(),
    step_filter_col()
  ))$nodes
  expect_gt(.auto_input_mb(exp), 0)
  expect_identical(.auto_limit(nodes, exp, NULL), 1L)
  capacity <- list(cores = 8, free_mb = NA_real_)
  expect_identical(.auto_limit(nodes, exp, NULL), 1L)
  capacity$free_mb <- 128
  expect_identical(.auto_limit(nodes, exp, list(workers = 2L)), 1L)
  capacity$free_mb <- 2048
  expect_identical(.auto_limit(nodes, exp, NULL), 2L)
  local_mocked_bindings(.auto_input_mb = function(exp) 512)
  expect_identical(.auto_limit(nodes, exp, NULL), 1L)
})
