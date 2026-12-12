local_mock_forge_pipeline <- function() {
  testthat::local_mocked_bindings(
    check_glysmith_deps = function(...) invisible(TRUE),
    run_blueprint = function(
      blueprint,
      ctx,
      quiet = FALSE,
      on_progress = NULL,
      workers = 1L,
      pool = NULL,
      cache = NULL
    ) {
      ctx$meta$steps <- c(ctx$meta$steps, "mock_pipeline")
      ctx
    },
    .package = "glysmith",
    .env = rlang::caller_env()
  )
}

test_that("forge_analysis works natively for GlycomicSE data", {
  local_mock_forge_pipeline()

  exp <- glyexp::as_glycomic_se(glyexp::real_experiment2)
  suppressMessages(result <- forge_analysis_se(exp))
  expect_s3_class(result, "glysmith_result")
  expect_s4_class(result$exp, "GlycomicSE")
  expect_true(is.factor(SummarizedExperiment::colData(result$exp)$group))
  expect_equal(result$meta$steps, "mock_pipeline")
})

test_that("forge_analysis works natively for GlycoproteomicSE data", {
  local_mock_forge_pipeline()

  exp <- glyexp::as_glycoproteomic_se(glyexp::real_experiment)
  suppressMessages(result <- forge_analysis_se(exp))
  expect_s3_class(result, "glysmith_result")
  expect_s4_class(result$exp, "GlycoproteomicSE")
  expect_true(is.factor(SummarizedExperiment::colData(result$exp)$group))
  expect_equal(result$meta$steps, "mock_pipeline")
})

test_that("forge_analysis validates the input class before reading annotations", {
  expect_error(
    forge_analysis(list(group = c("A", "B"))),
    "GlycomicSE.*GlycoproteomicSE"
  )
})

test_that("progress tracks attempted, blocked and independent nodes", {
  events <- list()
  record <- function(event) {
    events[[length(events) + 1L]] <<- event
  }
  attempts <- 0L
  fail <- step(
    "fail",
    "Fail",
    function(ctx) {
      attempts <<- attempts + 1L
      stop("step failed")
    },
    retry = 1L,
    connected = .exp_port("exp")
  )
  skip <- step(
    "skip",
    "Skip",
    identity,
    condition = function(ctx) list(check = FALSE, reason = "unused")
  )
  ok <- step("ok", "OK", identity)
  bp <- blueprint(bad = fail |> fork(child = ok), unused = skip, good = ok)
  x <- suppressMessages(forge_analysis(
    glyexp::real_experiment2,
    bp,
    on_progress = record
  ))

  expect_identical(attempts, 2L)
  expect_identical(
    vapply(events, "[[", "", "status"),
    c(
      "running",
      "failed",
      "blocked",
      "running",
      "skipped",
      "running",
      "success"
    )
  )
  expect_identical(
    vapply(events, "[[", 0L, "index"),
    c(1L, 1L, 2L, 3L, 3L, 4L, 4L)
  )
  expect_identical(events[[3]]$route, "bad/child")
  expect_identical(events[[3]]$reason, "step failed")
  expect_identical(events[[5]]$reason, "unused")
  for (event in events) {
    expect_identical(event$total, 4L)
    expect_identical(event$id, names(x$meta$nodes)[[event$index]])
    expected <- x$meta$nodes[[event$id]]
    if (event$status == "running") {
      expected$status <- "running"
      expected["reason"] <- list(NULL)
    }
    expect_identical(event[names(expected)], expected)
  }
})

test_that("callback failures are distinct from step failures", {
  exp <- glyexp::real_experiment2
  bp <- blueprint(step("ok", "OK", identity))
  expect_error(forge_analysis(exp, bp, on_progress = TRUE), "on_progress")
  expect_error(
    forge_analysis(exp, bp, on_progress = function(event) {
      stop("observer error")
    }),
    "observer error"
  )
})
