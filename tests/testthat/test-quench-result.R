minimal_quench_result <- function() {
  glysmith_result(
    exp = list(),
    data = list(),
    plots = list(),
    tables = list(),
    meta = list(),
    blueprint = blueprint(step_pca())
  )
}

test_that("quench_result writes README.md based on meta", {
  plots <- list(
    scatter = ggplot2::ggplot(mtcars, ggplot2::aes(mpg, wt)) +
      ggplot2::geom_point(),
    scatter2 = ggplot2::ggplot(mtcars, ggplot2::aes(mpg, wt)) +
      ggplot2::geom_point()
  )
  tables <- list(
    summary = tibble::tibble(a = 1:3, b = c("x", "y", "z")),
    summary2 = tibble::tibble(a = 4:5, b = c("m", "n"))
  )
  meta <- list(
    explanation = c(
      "plots$scatter" = "Scatter plot of mtcars mpg vs wt.",
      "tables$summary" = "A tiny summary table for testing."
    ),
    steps = c("preprocessing", "pca")
  )
  blueprint <- blueprint(step_preprocess() %=>% step_pca())
  data <- list()

  x <- glysmith_result(
    exp = list(dummy = TRUE),
    plots = plots,
    tables = tables,
    meta = meta,
    data = data,
    blueprint = blueprint
  )

  out_dir <- tempfile(pattern = "glysmith-result-")
  if (fs::dir_exists(out_dir)) {
    fs::dir_delete(out_dir)
  }

  expect_snapshot(
    suppressMessages(quench_result(
      x,
      out_dir,
      plot_ext = "png",
      table_ext = "csv"
    )),
    transform = function(x) stringr::str_replace(x, "'.*'", "'<DIR_PATH>'")
  )

  expect_true(fs::file_exists(fs::path(out_dir, "README.md")))
  expect_true(fs::file_exists(fs::path(out_dir, "experiment.rds")))
  expect_true(fs::file_exists(fs::path(out_dir, "meta.rds")))
  expect_true(fs::file_exists(fs::path(out_dir, "plots", "scatter.png")))
  expect_true(fs::file_exists(fs::path(out_dir, "plots", "scatter2.png")))
  expect_true(fs::file_exists(fs::path(out_dir, "tables", "summary.csv")))
  expect_true(fs::file_exists(fs::path(out_dir, "tables", "summary2.csv")))

  readme <- readLines(fs::path(out_dir, "README.md"), warn = FALSE)
  expect_true(any(grepl(
    "`plots/scatter.png`: Scatter plot of mtcars mpg vs wt.",
    readme,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "`plots/scatter2.png`: Plot output.",
    readme,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "`tables/summary.csv`: A tiny summary table for testing.",
    readme,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "`tables/summary2.csv`: Table output.",
    readme,
    fixed = TRUE
  )))
  expect_true(any(grepl("- preprocessing", readme, fixed = TRUE)))
  expect_true(any(grepl("- pca", readme, fixed = TRUE)))
})

test_that("quench_result cancels when overwrite is declined", {
  x <- minimal_quench_result()
  out_dir <- fs::path(withr::local_tempdir(), "quench-out")
  fs::dir_create(out_dir)
  sentinel <- fs::path(out_dir, "keep.txt")
  writeLines("keep", sentinel)

  local_mocked_bindings(
    .ask_overwrite_dir = function() "n",
    .package = "glysmith"
  )
  expect_error(
    suppressMessages(quench_result(x, out_dir)),
    "Operation cancelled"
  )
  expect_true(fs::file_exists(sentinel))
})

test_that("quench_result overwrites existing directory on confirmation", {
  x <- minimal_quench_result()
  out_dir <- fs::path(withr::local_tempdir(), "quench-out")
  fs::dir_create(out_dir)
  sentinel <- fs::path(out_dir, "old.txt")
  writeLines("old", sentinel)

  local_mocked_bindings(
    .ask_overwrite_dir = function() "y",
    .package = "glysmith"
  )
  suppressMessages(quench_result(x, out_dir))

  expect_false(fs::file_exists(sentinel))
  expect_true(fs::file_exists(fs::path(out_dir, "README.md")))
})

test_that("quench_result rejects invalid overwrite input", {
  x <- minimal_quench_result()
  out_dir <- fs::path(withr::local_tempdir(), "quench-out")
  fs::dir_create(out_dir)
  sentinel <- fs::path(out_dir, "keep.txt")
  writeLines("keep", sentinel)

  local_mocked_bindings(
    .ask_overwrite_dir = function() "maybe",
    .package = "glysmith"
  )
  expect_error(
    suppressMessages(quench_result(x, out_dir)),
    "Invalid input"
  )
  expect_true(fs::file_exists(sentinel))
})

test_that("quench_result does not create stray Rplots.pdf", {
  x <- glysmith_result(
    exp = list(dummy = TRUE),
    plots = list(
      scatter = ggplot2::ggplot(mtcars, ggplot2::aes(mpg, wt)) +
        ggplot2::geom_point()
    ),
    tables = list(),
    meta = list(),
    data = list(),
    blueprint = blueprint(step_pca())
  )

  withr::local_dir(withr::local_tempdir())
  suppressWarnings(suppressMessages(
    quench_result(x, "quench-out", plot_ext = "png")
  ))
  expect_false(fs::file_exists("Rplots.pdf"))
})

test_that("write_result_readme falls back when explanations are empty", {
  x <- glysmith_result(
    exp = list(),
    data = list(),
    plots = list(plot_a = "plot"),
    tables = list(tab_b = data.frame(a = 1)),
    meta = list(
      explanation = c("plots$plot_a" = "", "tables$tab_b" = NA_character_),
      steps = NULL
    ),
    blueprint = blueprint(step_pca())
  )
  out_dir <- withr::local_tempdir()
  glysmith:::.write_result_readme(
    x,
    out_dir,
    plot_ext = "png",
    table_ext = "csv"
  )

  readme <- readLines(fs::path(out_dir, "README.md"), warn = FALSE)
  expect_true(any(grepl(
    "`plots/plot_a.png`: Plot output.",
    readme,
    fixed = TRUE
  )))
  expect_true(any(grepl(
    "`tables/tab_b.csv`: Table output.",
    readme,
    fixed = TRUE
  )))
})

test_that("quietly suppresses selected warnings and returns results", {
  expect_equal(glysmith:::.quietly(1 + 1), 2)
  expect_no_warning(glysmith:::.quietly(warning("Ignoring empty aesthetic: x")))
  expect_warning(glysmith:::.quietly(warning("Other warning")), "Other warning")
  expect_error(glysmith:::.quietly(stop("Boom")), "Boom")
})


test_that("quietly restores an existing message sink on success and error", {
  path <- withr::local_tempfile()
  con <- file(path, open = "wt")
  original <- getConnection(sink.number(type = "message"))
  withr::defer({
    sink(original, type = "message")
    close(con)
  })
  sink(con, type = "message")

  expect_equal(glysmith:::.quietly(1 + 1), 2)
  expect_identical(sink.number(type = "message"), as.integer(con))
  expect_error(glysmith:::.quietly(stop("Boom")), "Boom")
  expect_identical(sink.number(type = "message"), as.integer(con))
  writeLines("after quietly", getConnection(sink.number(type = "message")))
  flush(con)
  expect_match(paste(readLines(path), collapse = "\n"), "after quietly")
})

test_that("nested quietly calls restore the outer message sink", {
  original <- sink.number(type = "message")
  output_sinks <- sink.number()
  inner_restored <- glysmith:::.quietly({
    outer <- sink.number(type = "message")
    glysmith:::.quietly(message("inner"))
    identical(sink.number(type = "message"), outer)
  })

  expect_true(inner_restored)
  expect_identical(sink.number(type = "message"), original)
  expect_identical(sink.number(), output_sinks)
})

test_that("quench_result preserves existing files on an empty overwrite answer", {
  x <- minimal_quench_result()
  out_dir <- fs::path(withr::local_tempdir(), "quench-out")
  fs::dir_create(out_dir)
  sentinel <- fs::path(out_dir, "keep.txt")
  writeLines("original results", sentinel)

  for (answer in c("", "  ")) {
    local_mocked_bindings(
      .ask_overwrite_dir = function() answer,
      .package = "glysmith"
    )
    expect_error(quench_result(x, out_dir), "Operation cancelled")
    expect_identical(readLines(sentinel), "original results")
    expect_false(fs::file_exists(fs::path(out_dir, "README.md")))
  }
})

test_that("quench_result exports glydraw_cartoon plots to pdf and png", {
  skip_if_not_installed("glydraw", "0.10.0")
  exp <- glyexp::real_experiment2[1:4, ]
  bp <- blueprint(step_draw_glycans())
  suppressMessages(res <- forge_analysis_se(exp, bp))

  withr::local_dir(withr::local_tempdir())
  for (ext in c("pdf", "png")) {
    out_dir <- paste0("quench-", ext)
    suppressMessages(quench_result(res, out_dir, plot_ext = ext))
    out_file <- fs::path(out_dir, "plots", paste0("node_1__glycans.", ext))
    expect_true(fs::file_exists(out_file))
    expect_gt(fs::file_info(out_file)$size, 0)
  }
  expect_false(fs::file_exists("Rplots.pdf"))
})

test_that("quench_result exports oversized glydraw_cartoon without 50-inch error", {
  skip_if_not_installed("glydraw", "0.10.0")
  p <- glydraw::draw_cartoons(
    SummarizedExperiment::rowData(glyexp::real_experiment2)$glycan_structure[
      1:2
    ]
  )
  attr(p, "glydraw_size_px") <- c(width = 18000, height = 8000)

  x <- glysmith_result(
    exp = list(),
    data = list(),
    plots = list(glycans = list(plot = p)),
    tables = list(),
    meta = list(),
    blueprint = blueprint(step_draw_glycans())
  )

  out_dir <- fs::path(withr::local_tempdir(), "quench-oversized")
  suppressWarnings(suppressMessages(quench_result(
    x,
    out_dir,
    plot_ext = "pdf"
  )))
  out_file <- fs::path(out_dir, "plots", "glycans.pdf")
  expect_true(fs::file_exists(out_file))
  expect_gt(fs::file_info(out_file)$size, 0)
})
