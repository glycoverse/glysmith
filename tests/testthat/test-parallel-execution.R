test_that("a fork dispatches ready descendants while a sibling is running", {
  skip_on_cran()
  skip_if_not_installed("mirai", minimum_version = "2.6.0")

  # The slow branch can finish only after the other branch's child succeeds.
  # Synchronize with files so the assertion doesn't rely on elapsed timings.
  path <- withr::local_tempdir()
  started <- file.path(path, "started")
  release <- file.path(path, "release")
  probe <- function(id, wait_for, signal = NULL) {
    force(wait_for)
    force(signal)
    step(
      id,
      id,
      run = function(ctx) {
        if (!is.null(signal)) {
          file.create(signal)
        }
        deadline <- Sys.time() + 30
        while (!file.exists(wait_for)) {
          if (Sys.time() > deadline) {
            stop("Timed out waiting for ", wait_for)
          }
          Sys.sleep(0.02)
        }
        ctx$tables$worker <- data.frame(
          pid = Sys.getpid(),
          n = ncol(ctx$data$exp)
        )
        ctx
      },
      report = function(ctx) as.character(ctx$tables$worker$n)
    )
  }
  bp <- blueprint(
    step_filter_col(NULL, group %in% c("H", "C")) |>
      fork(
        slow = probe("slow", release, started),
        fast = step_filter_col(NULL, group == "H") |>
          fork(child = probe("child", started))
      )
  )
  events <- list()
  record <- function(event) {
    events[[length(events) + 1L]] <<- event
    if (event$id == "node_4" && event$status == "success") {
      file.create(release)
    }
  }
  exp <- glyexp::real_experiment2[1:4, 1:12]
  x <- forge_analysis(exp, bp, workers = 2, on_progress = record)

  ids <- paste0("node_", 1:4)
  expect_named(x$meta$nodes, ids)
  expect_identical(x$meta$steps, ids)
  expect_named(x$meta$logs, ids)
  expect_named(x$meta$reports, ids[c(2, 4)])
  expect_named(x$tables, c("node_2__worker", "node_4__worker"))
  pids <- unname(vapply(x$tables, "[[", 0L, "pid"))
  expect_equal(length(unique(pids)), 2L)
  expect_false(Sys.getpid() %in% pids)
  expect_identical(x$exp, x$data$node_1)
  expect_equal(x$tables$node_2__worker$n, sum(exp$group %in% c("H", "C")))
  expect_equal(x$tables$node_4__worker$n, sum(exp$group == "H"))

  statuses <- vapply(events, "[[", "", "status")
  indices <- vapply(events, "[[", 0L, "index")
  expect_identical(indices[statuses == "success"], c(1L, 3L, 4L, 2L))
  for (i in seq_along(ids)) {
    expect_identical(statuses[indices == i], c("running", "success"))
  }
  for (event in events) {
    expect_identical(event$id, ids[[event$index]])
    expect_identical(event$total, 4L)
  }
})

test_that("parallel errors and skips block only their own descendants", {
  skip_on_cran()
  skip_if_not_installed("mirai", minimum_version = "2.6.0")

  bad <- step(
    "bad",
    "Bad",
    function(ctx) stop("step failed"),
    connected = .exp_port("exp")
  )
  unused <- step(
    "unused",
    "Unused",
    identity,
    condition = function(ctx) list(check = FALSE, reason = "unused"),
    connected = .exp_port("exp")
  )
  attempts <- 0L
  retry <- step(
    "retry",
    "Retry",
    function(ctx) {
      attempts <<- attempts + 1L
      if (attempts == 1L) {
        stop("try again")
      }
      set.seed(123)
      ctx$tables$draw <- data.frame(value = stats::runif(1))
      ctx
    },
    retry = 1L
  )
  bp <- blueprint(bad |> fork(retry), unused |> fork(retry), retry)
  events <- list()
  record <- function(event) {
    events[[length(events) + 1L]] <<- event
  }
  x <- suppressMessages(forge_analysis(
    glyexp::real_experiment2[1:4, 1:12],
    bp,
    workers = 2,
    on_progress = record
  ))
  expect_identical(
    unname(vapply(x$meta$nodes, "[[", "", "status")),
    c("failed", "blocked", "skipped", "blocked", "success")
  )
  expect_identical(x$meta$nodes$node_2$reason, "step failed")
  expect_identical(x$meta$nodes$node_4$reason, "unused")
  expect_identical(x$meta$steps, "node_5")
  expect_identical(
    x$tables$node_5__draw$value,
    withr::with_seed(123, stats::runif(1))
  )
  statuses <- vapply(events, "[[", "", "status")
  indices <- vapply(events, "[[", 0L, "index")
  expect_equal(sort(indices[statuses == "running"]), c(1L, 3L, 5L))
  expect_equal(sort(indices[statuses != "running"]), 1:5)
})

test_that("worker counts are positive and a linear route stays local", {
  exp <- glyexp::real_experiment2[1:4, 1:12]
  here <- step("here", "Here", function(ctx) {
    ctx$tables$pid <- data.frame(pid = Sys.getpid())
    ctx
  })
  bp <- blueprint(step_filter_col() |> fork(here))
  for (workers in list(0, -1, 1.5, NA, TRUE, "2", c(1, 2))) {
    expect_error(forge_analysis(exp, bp, workers = workers), "workers")
  }
  x <- forge_analysis(exp, bp, workers = 4)
  expect_identical(x$tables$node_2__pid$pid, Sys.getpid())
})

test_that("worker copies resolve lazy settings and global filter values", {
  rlang::local_bindings(
    glysmith_test_groups = c("H", "C"),
    glysmith_test_width = 8,
    .env = globalenv()
  )
  select <- eval(
    quote(glysmith::step_filter_col(NULL, group %in% glysmith_test_groups)),
    envir = globalenv()
  )
  scores <- eval(
    quote(glysmith::step_pca(plot_width = glysmith_test_width)),
    envir = globalenv()
  )
  frozen <- unserialize(serialize(.worker_step(select), NULL))
  plot_step <- unserialize(serialize(.worker_step(scores), NULL))
  assign("glysmith_test_groups", "M", envir = globalenv())
  assign("glysmith_test_width", 9, envir = globalenv())
  exp <- glyexp::real_experiment2[1:4, 1:12]
  expect_equal(
    ncol(cast_exp(forge_analysis(exp, blueprint(frozen)))),
    sum(exp$group %in% c("H", "C"))
  )
  expect_equal(
    ncol(cast_exp(forge_analysis(exp, blueprint(select)))),
    sum(exp$group == "M")
  )
  expect_equal(environment(plot_step$run)$plot_width, 8)
})
