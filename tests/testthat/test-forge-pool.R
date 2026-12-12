test_that("pool arguments are checked before starting workers", {
  exp <- glyexp::real_experiment2[1:4, 1:12]
  bp <- blueprint(step_filter_col())
  for (n in list(0, 1, -1, 2.5, TRUE, NA, "2", c(2, 3))) {
    expect_error(forge_pool(n), "workers")
  }
  expect_error(forge_analysis(exp, bp, pool = 2), "forge_pool")
  expect_error(close_pool(NULL), "forge_pool")
})

test_that("a pool reuses workers across blueprints without reusing results", {
  skip_on_cran()
  skip_if_not_installed("mirai", minimum_version = "2.6.0")
  default <- mirai::daemons_set()
  pool <- forge_pool(2)
  withr::defer(close_pool(pool))
  expect_s3_class(pool, "glysmith_pool")
  expect_output(print(pool), "2 workers")
  profile <- pool$profile
  exp <- glyexp::real_experiment2[1:4, 1:12]
  probe <- step(
    "probe",
    "Probe",
    function(ctx) {
      ctx$tables$probe <- data.frame(
        pid = Sys.getpid(),
        samples = ncol(ctx$data$exp),
        draw = stats::runif(1)
      )
      ctx
    },
    connected = .exp_port("exp")
  )
  bp <- blueprint(probe |> fork(probe, probe))
  expect_error(forge_analysis(exp, bp, workers = 2, pool = pool), "only one")

  run <- function() withr::with_seed(19, forge_analysis(exp, bp, pool = pool))
  first <- run()
  pids <- function() {
    jobs <- mirai::everywhere(Sys.getpid(), .compute = profile, .min = 2)
    sort(unlist(mirai::collect_mirai(jobs), use.names = FALSE))
  }
  before <- pids()
  expect_length(unique(before), 2)
  expect_identical(first$tables$node_1__probe$pid, Sys.getpid())
  expect_true(all(vapply(first$tables[-1], "[[", 0L, "pid") %in% before))

  # A callback can interrupt an analysis with a job in flight.
  abort <- function(event) {
    if (event$id == "node_2" && event$status == "running") {
      expect_error(close_pool(pool), "in use")
      expect_error(run(), "in use")
      stop("observer error")
    }
  }
  expect_error(
    forge_analysis(
      exp,
      blueprint(probe, probe),
      on_progress = abort,
      pool = pool
    ),
    "observer error"
  )

  bad <- step("bad", "Failure", function(ctx) stop("node failure"))
  second <- suppressMessages(forge_analysis(
    exp[, 1:5],
    blueprint(bad, probe),
    pool = pool
  ))
  expect_identical(second$meta$nodes$node_1$status, "failed")
  expect_named(second$tables, "node_2__probe")
  expect_equal(second$tables$node_2__probe$samples, 5)
  expect_equal(first$tables$node_2__probe$samples, 12)

  again <- run()
  expect_identical(before, pids())
  expect_identical(
    vapply(first$tables, "[[", 0, "draw"),
    vapply(again$tables, "[[", 0, "draw")
  )
  expect_identical(again$meta$steps, first$meta$steps)
  expect_invisible(close_pool(pool))
  expect_false(mirai::daemons_set(profile))
  expect_identical(mirai::daemons_set(), default)
  expect_invisible(close_pool(pool))
  expect_output(print(pool), "closed")
  expect_error(forge_analysis(exp, bp, pool = pool), "closed")
})

test_that("initialization failure releases the private profile", {
  skip_on_cran()
  skip_if_not_installed("mirai", minimum_version = "2.6.0")
  local_mocked_bindings(.await_workers = function(setup) stop("setup failed"))
  pool <- forge_pool(2)
  withr::defer(close_pool(pool))
  profile <- pool$profile
  bp <- blueprint(step_filter_col(), step_filter_row())
  expect_error(
    forge_analysis(glyexp::real_experiment2, bp, pool = pool),
    "setup failed"
  )
  expect_false(mirai::daemons_set(profile))
  expect_error(
    forge_analysis(glyexp::real_experiment2, bp, pool = pool),
    "closed"
  )
})
