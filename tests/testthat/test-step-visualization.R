# ----- step_heatmap -----
test_that("heatmap annotations and correlation styling reach the plotted matrix", {
  palette <- c(A = "#009988", B = "#CC6677")
  x <- step_fixture(n = 6)
  x$batch <- rep(c("B", "A"), length.out = ncol(x))
  bp <- blueprint(
    step_heatmap(
      annotation_col = "batch",
      annotation_palette = palette,
      raster = TRUE
    ),
    step_correlation(show_names = FALSE, raster = TRUE, na_col = "grey80")
  )
  res <- forge_analysis_se(x, bp)
  expect_nodes_ok(res)
  heatmap <- cast_plot(res, "node_1__heatmap")
  expect_s3_class(heatmap$layers[[1]]$geom, "GeomRaster")
  expect_identical(heatmap$labels$colour, "batch")
  order <- match(levels(heatmap$data$sample), colnames(x))
  expect_equal(
    ggplot2::layer_data(heatmap, 2)$fill,
    unname(palette[x$batch[order]])
  )
  corr <- cast_plot(res, "node_2__correlation")
  expect_s3_class(corr$layers[[1]]$geom, "GeomRaster")
  expect_s3_class(corr$theme$axis.text.y, "element_blank")
  expect_identical(corr$scales$get_scales("fill")$na.value, "grey80")
})

test_that("step_heatmap generates plot", {
  suppressMessages(
    exp <- glyexp::real_experiment |>
      glyexp::slice_head_row(20) |>
      glyclean::auto_clean()
  )
  bp <- blueprint(step_heatmap())
  suppressMessages(res <- forge_analysis_se(exp, bp))
  expect_true("node_1__heatmap" %in% names(res$plots))
})

test_that("fixed panels expand only unspecified export dimensions", {
  bp <- blueprint(
    step_heatmap(width = 185, height = 190, annotation_col = "group"),
    step_heatmap(width = 185, height = 190, plot_width = 7),
    step_heatmap(width = 185, height = 190, plot_height = 7)
  )
  res <- forge_analysis_se(step_fixture(n = 6), bp)
  expect_nodes_ok(res)
  automatic <- res$plots$node_1__heatmap
  expect_gt(automatic$width, 185 / 25.4)
  expect_gt(automatic$height, 190 / 25.4)
  expect_equal(res$plots$node_2__heatmap$width, 7)
  expect_gt(res$plots$node_2__heatmap$height, 190 / 25.4)
  expect_gt(res$plots$node_3__heatmap$width, 185 / 25.4)
  expect_equal(res$plots$node_3__heatmap$height, 7)
})

test_that("step_heatmap works on sig_exp", {
  suppressMessages(
    exp <- glyexp::real_experiment |>
      glyexp::slice_head_row(20) |>
      glyclean::auto_clean()
  )
  # We need DEA to get sig_exp
  bp <- blueprint(
    step_dea_limma() |>
      step_filter_sig_vars() |>
      step_heatmap()
  )
  suppressMessages(res <- forge_analysis_se(exp, bp))
  expect_true("node_3__heatmap" %in% names(res$plots))
})

# ----- step_plot_glycosite_profile -----
test_that("step_plot_glycosite_profile counts distinct glycans and sites", {
  skip_if_not_installed("glyvis", "0.11.0")
  exp <- glyexp::real_experiment[1:5, ]
  info <- SummarizedExperiment::rowData(exp)
  info$protein <- c("A", "A", "A", "A", "B")
  info$protein_site <- c(10L, 10L, 10L, 20L, 10L)
  info$glycan_id <- c("g1", "g1", "g2", "g1", "g2")
  SummarizedExperiment::rowData(exp) <- info
  bp <- blueprint(step_plot_glycosite_profile(
    glycan_col = "glycan_id",
    label = FALSE
  ))

  result <- forge_analysis_se(exp, bp)

  expect_named(
    result$plots,
    c("node_1__glycans_per_site", "node_1__sites_per_protein")
  )
  glycans <- cast_plot(result, "node_1__glycans_per_site")
  sites <- cast_plot(result, "node_1__sites_per_protein")
  expect_s3_class(glycans, "ggplot")
  expect_s3_class(sites, "ggplot")
  expect_equal(glycans$data$count, c(2, 1, rep(0, 6)))
  expect_equal(sites$data$count, c(1, 1, rep(0, 6)))
  expect_length(glycans$layers, 1)
  expect_length(sites$layers, 1)
})

test_that("step_plot_glycosite_profile skips glycomics", {
  bp <- blueprint(step_plot_glycosite_profile())
  result <- forge_analysis_se(glyexp::real_experiment2, bp)
  expect_length(result$plots, 0)
})

# ----- step_logo -----
test_that("site logos can hide the residue legend without a lookup", {
  x <- step_fixture(n = 4)
  SummarizedExperiment::rowData(x)$site_sequence <- c(
    "DKNIT",
    "AQNST",
    "FRNAA",
    "PINDF"
  )
  res <- forge_analysis_se(
    x,
    blueprint(step_logo(n_aa = 2L, show_legend = FALSE))
  )
  expect_identical(cast_plot(res, "node_1__logo")$theme$legend.position, "none")
})

test_that("step_logo is skipped for glycomics experiments", {
  skip_if_not_installed("ggseqlogo")
  suppressMessages(
    exp <- glyexp::real_experiment2 |>
      glyexp::slice_head_row(20) |>
      glyclean::auto_clean()
  )
  bp <- blueprint(step_logo())
  suppressMessages(res <- forge_analysis_se(exp, bp))
  expect_false("node_1__logo" %in% names(res$plots))
})

# ----- step_sig_boxplot -----
test_that("boxplot pages fit the facets within user-specified limits", {
  skip_if_not_installed("glyvis", "0.11.0")
  ctx <- new_ctx(step_fixture(n = 6), group_col = "group")
  fit <- step_sig_boxplot(width = 60, height = 60)
  capped <- step_sig_boxplot(
    width = 60,
    height = 60,
    max_width = 6,
    max_height = 4
  )
  automatic <- fit$run(ctx)$plots$sig_boxplot
  limited <- capped$run(ctx)$plots$sig_boxplot
  expect_gt(automatic$width, 3 * 60 / 25.4)
  expect_gt(automatic$height, 2 * 60 / 25.4)
  expect_equal(limited$width, 6)
  expect_equal(limited$height, 4)
})

test_that("overlay keeps boxes centered on the group ticks", {
  bp <- blueprint(
    step_dea_ttest() |>
      step_filter_sig_vars(p_adj_cutoff = 1, fc_cutoff = NULL) |>
      step_sig_boxplot(n_top = 3, point_position = "overlay")
  )
  res <- forge_analysis_se(step_fixture(), bp)
  p <- cast_plot(res, "node_3__sig_boxplot")
  expect_equal(as.numeric(ggplot2::layer_data(p)$x), rep(1:2, 3))
})

test_that("step_sig_boxplot generates plot", {
  suppressMessages(
    exp <- glyexp::real_experiment |>
      glyexp::slice_head_row(50) |>
      glyclean::auto_clean()
  )
  bp <- blueprint(
    step_dea_limma() |>
      step_filter_sig_vars() |>
      step_sig_boxplot()
  )
  suppressMessages(res <- forge_analysis_se(exp, bp))
  expect_true("node_3__sig_boxplot" %in% names(res$plots))
})

test_that("step_sig_boxplot with n_top limit", {
  suppressMessages(
    exp <- glyexp::real_experiment |>
      glyexp::slice_head_row(50) |>
      glyclean::auto_clean()
  )
  bp <- blueprint(
    step_dea_limma() |>
      step_filter_sig_vars() |>
      step_sig_boxplot(n_top = 10)
  )
  suppressMessages(res <- forge_analysis_se(exp, bp))
  expect_true("node_3__sig_boxplot" %in% names(res$plots))
})

test_that("step_sig_boxplot validates n_top range", {
  expect_error(step_sig_boxplot(n_top = 0), "not >= 1")
  expect_error(step_sig_boxplot(n_top = 26), "not <= 25")
})

# ----- step_sig_boxplot with all DEA methods -----
test_that("step_sig_boxplot works with step_dea_limma", {
  suppressMessages(
    exp <- glyexp::real_experiment |>
      glyexp::slice_head_row(50) |>
      glyclean::auto_clean()
  )
  bp <- blueprint(
    step_dea_limma() |>
      step_filter_sig_vars() |>
      step_sig_boxplot()
  )
  suppressMessages(res <- forge_analysis_se(exp, bp))
  expect_true("node_3__sig_boxplot" %in% names(res$plots))
})

test_that("step_sig_boxplot works with step_dea_ttest", {
  suppressMessages(
    exp <- glyexp::real_experiment |>
      glyexp::filter_col(group %in% c("H", "C")) |>
      glyexp::mutate_col(group = factor(group)) |>
      glyexp::slice_head_row(50) |>
      glyclean::auto_clean()
  )
  bp <- blueprint(
    step_dea_ttest(filter_p_adj_cutoff = 1) |>
      step_filter_sig_vars() |>
      step_sig_boxplot()
  )
  suppressMessages(res <- forge_analysis_se(exp, bp))
  expect_true("node_3__sig_boxplot" %in% names(res$plots))
})

test_that("step_sig_boxplot works with step_dea_wilcox", {
  suppressMessages(
    exp <- glyexp::real_experiment |>
      glyexp::filter_col(group %in% c("H", "C")) |>
      glyexp::mutate_col(group = factor(group)) |>
      glyexp::slice_head_row(50) |>
      glyclean::auto_clean()
  )
  bp <- blueprint(
    step_dea_wilcox(filter_p_adj_cutoff = 1) |>
      step_filter_sig_vars() |>
      step_sig_boxplot()
  )
  suppressMessages(res <- forge_analysis_se(exp, bp))
  expect_true("node_3__sig_boxplot" %in% names(res$plots))
})

test_that("step_sig_boxplot works with step_dea_anova", {
  suppressMessages(
    exp <- glyexp::real_experiment |>
      glyexp::slice_head_row(50) |>
      glyclean::auto_clean()
  )
  bp <- blueprint(
    step_dea_anova() |>
      step_filter_sig_vars() |>
      step_sig_boxplot()
  )
  suppressMessages(res <- forge_analysis_se(exp, bp))
  expect_true("node_3__sig_boxplot" %in% names(res$plots))
})

test_that("step_sig_boxplot ranks top variables after step_dea_anova", {
  suppressMessages(
    exp <- glyexp::real_experiment |>
      glyexp::slice_head_row(50) |>
      glyclean::auto_clean()
  )
  bp <- blueprint(
    step_dea_anova(filter_p_adj_cutoff = 1) |>
      step_filter_sig_vars() |>
      step_sig_boxplot()
  )
  suppressMessages(res <- forge_analysis_se(exp, bp))
  expect_true(nrow(res$data$node_2) > 25)
  expect_true("node_3__sig_boxplot" %in% names(res$plots))
})

test_that("step_sig_boxplot works with step_dea_kruskal", {
  skip_if_not_installed("FSA")
  suppressMessages(
    exp <- glyexp::real_experiment |>
      glyexp::slice_head_row(50) |>
      glyclean::auto_clean()
  )
  bp <- blueprint(
    step_dea_kruskal(filter_p_adj_cutoff = 1) |>
      step_filter_sig_vars() |>
      step_sig_boxplot()
  )
  suppressMessages(res <- forge_analysis_se(exp, bp))
  expect_true("node_3__sig_boxplot" %in% names(res$plots))
})

test_that("step_sig_boxplot ranks top variables after step_dea_kruskal", {
  skip_if_not_installed("FSA")
  suppressMessages(
    exp <- glyexp::real_experiment |>
      glyexp::slice_head_row(50) |>
      glyclean::auto_clean()
  )
  bp <- blueprint(
    step_dea_kruskal(filter_p_adj_cutoff = 1) |>
      step_filter_sig_vars() |>
      step_sig_boxplot()
  )
  suppressMessages(res <- forge_analysis_se(exp, bp))
  expect_true(nrow(res$data$node_2) > 25)
  expect_true("node_3__sig_boxplot" %in% names(res$plots))
})

# ----- step_draw_glycans -----
test_that("step_draw_glycans draws single-page cartoon grid", {
  skip_if_not_installed("glydraw", "0.10.0")
  exp <- glyexp::real_experiment2[1:4, ]
  bp <- blueprint(step_draw_glycans())

  suppressMessages(res <- forge_analysis_se(exp, bp))

  expect_identical(names(res$plots), "node_1__glycans")
  p <- cast_plot(res, "node_1__glycans")
  expect_s3_class(p, "glydraw_cartoon")
  expect_s3_class(p, "ggplot")
  expect_length(p$layers, 4L)
})

test_that("step_draw_glycans deduplicates structures and drops missing values", {
  skip_if_not_installed("glydraw", "0.10.0")
  exp <- glyexp::real_experiment2[1:5, ]
  info <- SummarizedExperiment::rowData(exp)
  s1 <- info$glycan_structure[1]
  s2 <- info$glycan_structure[2]
  na_s <- glyrepr::as_glycan_structure(NA_character_)
  info$glycan_structure <- c(s1, na_s, s2, s1, s2)
  SummarizedExperiment::rowData(exp) <- info

  bp <- blueprint(step_draw_glycans())
  suppressMessages(res <- forge_analysis_se(exp, bp))

  expect_identical(names(res$plots), "node_1__glycans")
  p <- cast_plot(res, "node_1__glycans")
  expect_length(p$layers, 2L)
})

test_that("step_draw_glycans paginates when unique structures exceed max_n", {
  skip_if_not_installed("glydraw", "0.10.0")
  exp <- glyexp::real_experiment2[1:5, ]
  bp <- blueprint(step_draw_glycans(max_n = 2))

  suppressMessages(res <- forge_analysis_se(exp, bp))

  expect_identical(
    names(res$plots),
    c("node_1__glycans_1", "node_1__glycans_2", "node_1__glycans_3")
  )
  expect_length(cast_plot(res, "node_1__glycans_1")$layers, 2L)
  expect_length(cast_plot(res, "node_1__glycans_2")$layers, 2L)
  expect_length(cast_plot(res, "node_1__glycans_3")$layers, 1L)
  expect_match(res$meta$explanation[["plots$node_1__glycans_1"]], "page 1 of 3")
  expect_match(res$meta$explanation[["plots$node_1__glycans_3"]], "page 3 of 3")
})

test_that("step_draw_glycans respects nrow and ncol page capacity", {
  skip_if_not_installed("glydraw", "0.10.0")
  exp <- glyexp::real_experiment2[1:5, ]
  bp <- blueprint(step_draw_glycans(nrow = 2, ncol = 2))

  suppressMessages(res <- forge_analysis_se(exp, bp))

  expect_identical(
    names(res$plots),
    c("node_1__glycans_1", "node_1__glycans_2")
  )
  expect_length(cast_plot(res, "node_1__glycans_1")$layers, 4L)
  expect_length(cast_plot(res, "node_1__glycans_2")$layers, 1L)
})

test_that("step_draw_glycans forwards draw_cartoons arguments", {
  skip_if_not_installed("glydraw", "0.10.0")
  exp <- glyexp::real_experiment2[1:2, ]
  bp <- blueprint(step_draw_glycans(show_linkage = FALSE, orient = "right"))

  suppressMessages(res <- forge_analysis_se(exp, bp))

  expect_identical(names(res$plots), "node_1__glycans")
  expect_s3_class(cast_plot(res, "node_1__glycans"), "glydraw_cartoon")
})

test_that("step_draw_glycans works downstream of step_filter_sig_vars", {
  skip_if_not_installed("glydraw", "0.10.0")
  suppressMessages(
    exp <- glyexp::real_experiment2[1:10, ] |>
      glyclean::auto_clean()
  )
  bp <- blueprint(
    step_dea_limma(filter_p_adj_cutoff = 1) |>
      step_filter_sig_vars() |>
      step_draw_glycans(max_n = 4)
  )

  suppressMessages(res <- forge_analysis_se(exp, bp))

  expect_identical(res$meta$nodes$node_3$status, "success")
  expect_true(any(grepl("^node_3__glycans", names(res$plots))))
})

test_that("step_draw_glycans skips when glycan_structure column is absent", {
  skip_if_not_installed("glydraw", "0.10.0")
  exp <- glyexp::real_experiment2[1:4, ]
  SummarizedExperiment::rowData(exp)$glycan_structure <- NULL
  bp <- blueprint(step_draw_glycans())

  suppressMessages(res <- forge_analysis_se(exp, bp))

  expect_length(res$plots, 0L)
  expect_identical(res$meta$nodes$node_1$status, "skipped")
  expect_match(
    res$meta$nodes$node_1$reason,
    "glycan structures are not available"
  )
})

test_that("step_draw_glycans skips when all glycan_structure values are NA", {
  skip_if_not_installed("glydraw", "0.10.0")
  exp <- glyexp::real_experiment2[1:3, ]
  info <- SummarizedExperiment::rowData(exp)
  info$glycan_structure <- glyrepr::as_glycan_structure(rep(NA_character_, 3))
  SummarizedExperiment::rowData(exp) <- info
  bp <- blueprint(step_draw_glycans())

  suppressMessages(res <- forge_analysis_se(exp, bp))

  expect_length(res$plots, 0L)
  expect_identical(res$meta$nodes$node_1$status, "skipped")
  expect_match(res$meta$nodes$node_1$reason, "no non-missing glycan structures")
})

test_that("step_draw_glycans validates parameters and is catalogued", {
  expect_error(step_draw_glycans(max_n = 0))
  expect_error(step_draw_glycans(nrow = 0))
  expect_error(step_draw_glycans(ncol = 0))
  expect_error(step_draw_glycans(plot_width = 0))
  expect_error(step_draw_glycans(plot_height = 0))
  expect_error(
    step_draw_glycans(on = "exp"),
    class = "rlib_error_dots_nonempty"
  )
  expect_true("draw_glycans" %in% names(all_steps()))
})
