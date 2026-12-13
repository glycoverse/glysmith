test_that("DreamAI dependencies are isolated and explicit", {
  bp <- blueprint(step_impute(
    method = "dreamai",
    dreamai_methods = c("KNN", "MissForest")
  ))
  expect_setequal(
    collect_blueprint_packages(bp),
    c("glyclean", "DreamAI", "impute", "devtools", "callr")
  )
  expect_false(
    "DreamAI" %in% collect_blueprint_packages(blueprint(step_impute()))
  )
  expect_error(
    step_impute(method = "dreamai", dreamai_methods = "MF"),
    "MissForest"
  )
  expect_no_match(format_dependency_install_hint("DreamAI"), "pkg_install")
})

test_that("the installed DreamAI backend fills missing entries without changing observed values", {
  skip_if_not_installed("glyclean", "0.18.0")
  bp <- blueprint(step_impute(
    method = "dreamai",
    dreamai_methods = "KNN",
    k = 2,
    seed = 76
  ))
  skip_if_glysmith_deps_not_installed(bp)
  x <- step_fixture()
  SummarizedExperiment::assay(x)[2, 2] <- NA_real_
  r <- forge_analysis(x, bp)
  expect_nodes_ok(r)
  raw <- SummarizedExperiment::assay(x)
  filled <- SummarizedExperiment::assay(cast_exp(r))
  expect_true(is.finite(filled[2, 2]))
  expect_identical(raw[!is.na(raw)], filled[!is.na(raw)])
})

test_that("QC heatmap controls only apply to the heatmap", {
  skip_if_not_installed("glyclean")
  skip_if_not_installed("pheatmap")
  skip_if_not_installed("ggplotify")
  x <- step_fixture()
  SummarizedExperiment::assay(x)[1:3, 1:3] <- NA_real_
  bp <- blueprint(step_plot_qc(
    method = "missing_heatmap",
    main = "Availability",
    angle_col = "45",
    show_colnames = FALSE,
    legend = FALSE
  ))
  r <- forge_analysis(x, bp)
  expect_nodes_ok(r)
  expect_length(r$plots, 1)
  expect_error(step_plot_qc(method = "rle", angle_col = "45"), "angle_col")
  expect_error(step_plot_qc(legend = FALSE), "legend")
})

test_that("linear cartoons scale each page to one specified dimension", {
  skip_if_not_installed("glydraw", "0.10.0")
  x <- glyexp::real_experiment2[1:3, 1:4]
  r <- forge_analysis(
    x,
    blueprint(
      step_draw_glycans(layout = "linear", max_n = 2, plot_width = 8),
      step_draw_glycans(auto_size = FALSE)
    )
  )
  expect_nodes_ok(r)
  for (key in c("node_1__glycans_1", "node_1__glycans_2")) {
    info <- r$plots[[key]]
    size <- attr(info$plot, "glydraw_size_px")
    expect_equal(info$height, 8 * size[["height"]] / size[["width"]])
  }
  expect_false(r$plots$node_2__glycans$auto_size)
  expect_s3_class(cast_plot(r, "node_2__glycans"), "glydraw_cartoon")
  expect_error(step_draw_glycans(layout = "other"))
})
