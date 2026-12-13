# Small, complete assays for comparing the blueprint to native fits.
step_fixture <- function(n = 20L, groups = 2L, per_group = 4L) {
  withr::local_seed(613)
  p <- groups * per_group
  x <- glyexp::real_experiment[seq_len(n), seq_len(p)]
  x$group <- factor(rep(LETTERS[seq_len(groups)], each = per_group))
  x$age <- stats::rnorm(p)
  mat <- matrix(stats::rnorm(n * p), nrow = n, dimnames = dimnames(x))
  up <- seq_len(n %/% 10L)
  mat[up, x$group == "B"] <- mat[up, x$group == "B"] + 4
  mat[length(up) + up, x$group == "B"] <- mat[length(up) + up, x$group == "B"] -
    4
  SummarizedExperiment::assay(x) <- 2^mat
  glyexp::set_scale(x, "raw")
}

expect_nodes_ok <- function(result) {
  for (node in result$meta$nodes) {
    expect_identical(
      node$status,
      "success",
      info = paste(node$step, node$reason)
    )
  }
  expect_false(any(grepl("Report generation failed", result$meta$reports)))
}
