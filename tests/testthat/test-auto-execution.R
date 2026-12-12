test_that("auto runs unfamiliar and linear plans locally without trial runs", {
  local_mocked_bindings(
    forge_pool = function(...) stop("unexpected pool"),
    .auto_capacity = function() stop("unexpected resource probe")
  )
  exp <- glyexp::real_experiment2[1:4, 1:12]
  calls <- 0L
  probe <- step(
    "count_auto_calls",
    "Count calls",
    function(ctx) {
      calls <<- calls + 1L
      ctx
    },
    connected = .exp_port("exp")
  )
  bp <- blueprint(probe |> fork(probe, probe))
  result <- forge_analysis(exp, bp, workers = "auto")

  expect_identical(calls, 3L)
  expect_identical(result$meta$execution$workers, 1L)
  expect_true(nzchar(result$meta$execution$reason))
  expect_identical(result$meta$steps, paste0("node_", 1:3))

  linear <- forge_analysis(exp, blueprint(probe), workers = "auto")
  expect_identical(linear$meta$execution$workers, 1L)
  expect_identical(linear$meta$execution$reason, "linear blueprint")
  expect_identical(calls, 4L)
})

test_that("auto is opt-in and still validates a supplied pool", {
  exp <- glyexp::real_experiment2[1:4, 1:12]
  bp <- blueprint(step_filter_col(), step_filter_row())
  for (workers in list("automatic", NA_character_, c("auto", "auto"))) {
    expect_error(forge_analysis(exp, bp, workers = workers), "workers")
  }
  expect_error(
    forge_analysis(exp, bp, workers = "auto", pool = 2),
    "forge_pool"
  )

  local_mocked_bindings(.auto_plan = function(...) stop("unexpected planning"))
  default <- forge_analysis(exp, bp)
  manual <- forge_analysis(exp, bp, workers = 1L)
  expect_identical(default$meta$nodes, manual$meta$nodes)
})

test_that("auto preserves seeded draws when switching a shared pool on and off", {
  skip_on_cran()
  skip_if_not_installed("mirai", minimum_version = "2.6.0")
  pool <- forge_pool(2)
  withr::defer(close_pool(pool))
  exp <- glyexp::real_experiment2[1:4, 1:12]
  draw <- function(ctx) {
    ctx$tables$draw <- data.frame(pid = Sys.getpid(), value = stats::runif(1))
    ctx
  }
  # Keep the caller's pool out of the closure sent to the workers.
  environment(draw) <- baseenv()
  probe <- step("auto_draw", "Draw", draw, connected = .exp_port("exp"))
  bp <- blueprint(probe |> fork(probe |> fork(probe), probe))
  # Force both decisions without depending on machine speed or CPU quota.
  count <- 1L
  local_mocked_bindings(
    .auto_limit = function(...) 2L,
    .auto_plan = function(...) {
      list(
        workers = count,
        reason = "test",
        serial = 10,
        parallel = 5,
        saving = if (count == 1L) 0 else 5
      )
    }
  )
  run <- function() {
    withr::with_seed(19, forge_analysis(exp, bp, workers = "auto", pool = pool))
  }
  pids <- function(x) vapply(x$tables, "[[", 0L, "pid")
  values <- function(x) vapply(x$tables, "[[", 0, "value")

  # Even if the plan stays local, an aborted callback must release the pool.
  expect_error(
    forge_analysis(
      exp,
      bp,
      workers = "auto",
      pool = pool,
      on_progress = function(event) stop("observer error")
    ),
    "observer error"
  )
  local <- run()
  expect_identical(local$meta$execution$workers, 1L)
  expect_true(all(pids(local) == Sys.getpid()))
  expect_length(unique(values(local)), 4L)

  count <- 2L
  remote <- run()
  expect_identical(remote$meta$execution$workers, 2L)
  expect_identical(pids(remote)[[1L]], Sys.getpid())
  expect_true(all(pids(remote)[-1L] != Sys.getpid()))
  expect_identical(values(remote), values(local))
  expect_identical(remote$meta$nodes, local$meta$nodes)

  count <- 1L
  again <- run()
  expect_true(all(pids(again) == Sys.getpid()))
  expect_identical(values(again), values(local))

  # Mimic a lazy argument of a package constructor. Rebuild each plan so
  # both evaluations receive an unforced promise.
  make <- function(option) {
    step("random_option", "Random option", function(ctx) {
      ctx$tables$draw <- data.frame(option = option, value = stats::runif(1))
      ctx
    })
  }
  environment(make) <- asNamespace("glysmith")
  bp <- blueprint(make(stats::runif(1)), make(stats::runif(1)))
  draws <- run()$tables
  count <- 2L
  bp <- blueprint(make(stats::runif(1)), make(stats::runif(1)))
  expect_identical(run()$tables, draws)
  close_pool(pool)
  expect_error(run(), "closed")
})
