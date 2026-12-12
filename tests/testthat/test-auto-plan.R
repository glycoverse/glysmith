test_that("uncertain timings, limited resources and serial chains stay local", {
  unknown <- .auto_plan(c(0, 0), c(10, NA), 4, 0)
  expect_identical(unknown$workers, 1L)
  expect_true(is.na(unknown$serial))
  expect_equal(unknown$saving, 0)
  expect_identical(.auto_plan(c(0, 1), c(10, 10), 4, 0)$workers, 1L)
  expect_identical(.auto_plan(c(0, 0), c(10, 10), 1, 0)$workers, 1L)

  # The longest branch includes both the parent and its expensive child.
  skew <- .auto_plan(c(0, 1, 2, 1), c(1, 10, 10, 0.2), 4, 0)
  expect_identical(skew$workers, 1L)
  expect_true(is.na(skew$parallel))
})

test_that("a new pool can initialize while the common prefix runs", {
  setup <- c(spawn = 0.25, init = 6, close = 0.25)
  warm <- .auto_plan(c(0, 0), c(10, 10), 4, 0)
  cold <- .auto_plan(c(0, 0), c(10, 10), 4, 0, setup)
  overlap <- .auto_plan(c(0, 1, 1), c(6, 10, 10), 4, 0, setup)
  expect_identical(warm$workers, 2L)
  expect_identical(cold$workers, 1L)
  expect_identical(overlap$workers, 2L)
  expect_equal(cold$parallel, overlap$parallel)
  expect_equal(overlap$saving, 26 - overlap$parallel)
})

test_that("estimates account for transfer costs and measured remote timings", {
  plan <- function(...) .auto_plan(c(0, 0), c(10, 10), 2, ...)
  expect_identical(plan(c(0, 500))$workers, 1L)
  expect_identical(plan(0, remote = c(25, NA))$workers, 1L)
  partial <- plan(c(0, 500), remote = c(NA, 10))
  expect_identical(partial$workers, 2L)
  expect_equal(partial$parallel, plan(0)$parallel)
  cold <- c(spawn = 0.2, init = 6, close = 0.2)
  expect_identical(plan(0, cold, c(1, 1))$workers, 1L)
  costly <- .auto_plan(c(0, 0), c(50, 50), 2, 0, cold, c(105, 20))
  expect_identical(costly$workers, 1L)
  expect_identical(plan(0, remote = c(Inf, NA))$workers, 1L)
})

test_that("simulated scheduling prioritizes newly ready descendants", {
  # At t=2 the first node starts its child ahead of the fourth node.
  d <- c(2, 8, 4, 3)
  plan <- .auto_plan(c(0, 1, 0, 0), d, 2, 0, remote = d)
  expect_identical(plan$workers, 2L)
  expect_equal(plan$parallel, 10)
  expect_equal(plan$saving, 7)
})

test_that("automatic worker counts respect the gain margin and near ties", {
  balanced <- function(n) .auto_plan(rep(0, n), rep(10, n), 8, 0)
  expect_identical(balanced(8)$workers, 4L)
  expect_identical(balanced(6)$workers, 3L)
  expect_identical(.auto_plan(c(0, 0), c(0.7, 0.7), 2, 0)$workers, 1L)

  d <- c(100, 100, 4)
  close <- .auto_plan(c(0, 0, 0), d, 3, 0, remote = d)
  expect_identical(close$workers, 2L)
  expect_equal(close$parallel, 100)
  expect_equal(close$saving, 100)
  # Two workers are near the best time but save less than 15%.
  pick <- .auto_plan(c(0, 0, 0), c(4, 4, 2), 3, 0, remote = c(8.3, 8.3, 0.3))
  expect_identical(pick$workers, 3L)
})
