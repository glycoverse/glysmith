test_that("one N-glycan profile node produces all four plots", {
  exp <- glyexp::real_experiment2[1:3, 1:4]
  exp$group <- c("A", "A", "B", "B")
  bp <- blueprint(
    step_filter_col(NULL, group == "A") |>
      fork(
        step_plot_n_glycan_profile(layout = "key", digits = 2L, label = FALSE),
        step_plot_fuc_sia(
          weight = "abundance",
          layout = "key",
          digits = 2L,
          plot_width = 6,
          title = "Group A"
        )
      )
  )
  skip_if_glysmith_deps_not_installed(bp)
  withr::local_pdf(file = tempfile(fileext = ".pdf"))
  res <- forge_analysis(exp, bp)
  selected <- exp[, 1:2]
  reference <- list(
    node_2__n_glycan_type = glyvis::plot_n_type_pie(
      selected,
      layout = "key",
      digits = 2L
    ),
    node_2__n_glycan_core = glyvis::plot_n_core_pie(
      selected,
      layout = "key",
      digits = 2L
    ),
    node_2__n_glycan_antennae = glyvis::plot_n_branch_pie(
      selected,
      layout = "key",
      digits = 2L
    ),
    node_2__n_glycan_branch_motifs = glyvis::plot_n_branch_bar(
      selected,
      label = FALSE
    ),
    node_3__fuc_sia = glyvis::plot_fuc_sia_pie(
      selected,
      weight = "abundance",
      layout = "key",
      digits = 2L
    )
  )
  expect_named(res$plots, names(reference))
  for (key in names(reference)) {
    p <- cast_plot(res, key)
    expect_equal(p$data, reference[[key]]$data)
    expect_equal(
      ggplot2::ggplot_build(p)$data,
      ggplot2::ggplot_build(reference[[key]])$data
    )
    expect_s3_class(ggplot2::ggplotGrob(p), "gtable")
  }
  expect_identical(res$plots$node_3__fuc_sia$width, 6)
  expect_identical(cast_plot(res, "node_3__fuc_sia")$labels$title, "Group A")
  expect_false(any(paste0("node_", 2:3) %in% names(res$data)))
})

test_that("branch motif plots use their layout width unless overridden", {
  bp <- blueprint(
    step_plot_n_glycan_profile(width = 180),
    step_plot_n_glycan_profile(width = 180, plot_width = 5)
  )
  skip_if_glysmith_deps_not_installed(bp)
  withr::local_pdf(file = tempfile(fileext = ".pdf"))
  exp <- glyexp::real_experiment2[1:3, 1:4]
  res <- forge_analysis(exp, bp)
  expect_equal(
    vapply(res$plots[1:3], function(x) x$width, numeric(1), USE.NAMES = FALSE),
    rep(4, 3)
  )

  key <- "node_1__n_glycan_branch_motifs"
  expect_gt(res$plots[[key]]$width, 180 / 25.4)
  expect_equal(res$plots$node_2__n_glycan_branch_motifs$width, 5)
  out <- tempfile()
  suppressMessages(quench_result(res, out, plot_ext = "png"))

  png_width <- function(id) {
    header <- readBin(file.path(out, "plots", paste0(id, ".png")), "raw", 24)
    readBin(header[17:20], "integer", n = 1, size = 4, endian = "big")
  }
  expect_gt(png_width(key), 180 / 25.4 * 300)
  expect_equal(png_width("node_2__n_glycan_branch_motifs"), 1500L)
  expect_equal(png_width("node_1__n_glycan_type"), 1200L)
})

test_that("O-GalNAc plots honor both core sets", {
  bp <- blueprint(
    step_plot_o_glycan_profile(),
    step_plot_o_glycan_profile(
      core_set = "8cores",
      weight = "abundance",
      layout = "key",
      digits = 0L
    )
  )
  skip_if_glysmith_deps_not_installed(bp)
  withr::local_pdf(file = tempfile(fileext = ".pdf"))
  structure <- c(glyrepr::o_glycan_core_1(), glyrepr::o_glycan_core_2())
  exp <- glyexp::GlycomicSE(
    matrix(c(1, 3), ncol = 1),
    rowData = S4Vectors::DataFrame(
      glycan_structure = structure,
      glycan_composition = glyrepr::as_glycan_composition(structure)
    ),
    colData = S4Vectors::DataFrame(group = "A"),
    metadata = list(glycan_type = "O")
  )
  res <- forge_analysis(exp, bp)
  four <- cast_plot(res, "node_1__o_glycan_profile")
  eight <- cast_plot(res, "node_2__o_glycan_profile")
  expect_equal(four$data$value, c(1, 1, 0, 0))
  expect_equal(eight$data$value, c(1, 3, rep(0, 6)))
  expect_equal(
    ggplot2::layer_data(eight, length(eight$layers))$label,
    c("25%", "75%", rep("0%", 6))
  )
  expect_s3_class(ggplot2::ggplotGrob(eight), "gtable")

  S4Vectors::metadata(exp)[["glycan_type"]] <- "O-GalNAc"
  explicit <- forge_analysis(exp, bp)
  expect_equal(cast_plot(explicit, "node_1__o_glycan_profile")$data, four$data)
  expect_equal(cast_plot(explicit, "node_2__o_glycan_profile")$data, eight$data)
  expect_identical(S4Vectors::metadata(exp)[["glycan_type"]], "O-GalNAc")

  for (type in c("O-Man", "O-GlcNAc")) {
    S4Vectors::metadata(exp)[["glycan_type"]] <- type
    skipped <- suppressMessages(forge_analysis(exp, bp))
    expect_length(skipped$plots, 0)
  }
})

test_that("glycoproteomic plots count annotations and rank both sides", {
  bp <- blueprint(
    step_plot_top_n_glycans(label = TRUE),
    step_plot_isomers_per_comp(label = FALSE),
    step_plot_fuc_sia()
  )
  skip_if_glysmith_deps_not_installed(bp)
  withr::local_pdf(file = tempfile(fileext = ".pdf"))
  core <- "Man(a1-3)[Man(a1-6)]Man(b1-4)GlcNAc(b1-4)GlcNAc(b1-"
  structures <- glyrepr::as_glycan_structure(c(
    core,
    core,
    core,
    paste0("GlcNAc(b1-2)", core),
    paste0("GlcNAc(b1-4)", core)
  ))
  exp <- glyexp::GlycoproteomicSE(
    matrix(1, length(structures), 2),
    rowData = S4Vectors::DataFrame(
      protein = c("P1", "P1", "P2", "P1", "P1"),
      protein_site = rep(1L, length(structures)),
      glycan_structure = structures,
      glycan_composition = glyrepr::as_glycan_composition(structures)
    ),
    colData = S4Vectors::DataFrame(group = c("A", "B")),
    metadata = list(glycan_type = "N")
  )
  res <- forge_analysis(exp, bp)
  ranked <- cast_plot(res, "node_1__top_n_glycans")
  isomers <- cast_plot(res, "node_2__isomers_per_comp")
  fuc <- cast_plot(res, "node_3__fuc_sia")
  expect_equal(ranked$data$value, c(2, 1, 1, 1, 1))
  expect_equal(ranked$data$rank, c(1, 2, 3, 1, 2))
  right <- ranked$data$side == "Excluding oligomannose"
  expect_false(any(ranked$data$type[right] == "oligomannose"))
  expect_equal(isomers$data$count, c(1, 1, rep(0, 6)))
  expect_length(isomers$layers, 1)
  expect_equal(
    ggplot2::layer_data(ranked, length(ranked$layers))$label,
    as.character(ranked$data$value)
  )
  expect_equal(fuc$data$value, c(0, 0, 0, 3))
  expect_s3_class(ggplot2::ggplotGrob(ranked), "gtable")
  expect_s3_class(ggplot2::ggplotGrob(isomers), "gtable")
})

test_that("unavailable annotations and incompatible inputs skip just their nodes", {
  exp <- glyexp::real_experiment2[1:3, 1:2]
  bp <- blueprint(
    step_plot_fuc_sia(),
    step_plot_n_glycan_profile(),
    step_plot_o_glycan_profile(),
    step_plot_isomers_per_comp(),
    step_plot_top_n_glycans()
  )
  skip_if_glysmith_deps_not_installed(bp)
  withr::local_pdf(file = tempfile(fileext = ".pdf"))
  SummarizedExperiment::rowData(exp)$glycan_structure <- NULL
  res <- forge_analysis(exp, bp)
  expect_named(res$plots, "node_1__fuc_sia")
  for (id in paste0("node_", 2:5)) {
    expect_identical(res$meta$nodes[[id]]$status, "skipped")
  }
  expect_match(res$meta$nodes$node_2$reason, "glycan_structure")
  expect_match(res$meta$nodes$node_3$reason, "glycan_type = O")
  expect_match(res$meta$nodes$node_4$reason, "glycan_structure")
  expect_match(res$meta$nodes$node_5$reason, "glycoproteomics")

  exp <- glyexp::real_experiment[1:3, 1:2]
  SummarizedExperiment::rowData(exp)$protein_site[] <- NA_integer_
  res <- forge_analysis(exp, bp)
  expect_match(res$meta$nodes$node_5$reason, "protein_site")
  expect_identical(res$meta$nodes$node_5$status, "skipped")
  expect_named(res$plots, "node_4__isomers_per_comp")
  SummarizedExperiment::rowData(
    exp
  )$glycan_structure <- glyrepr::as_glycan_structure(rep(NA_character_, 3))
  node <- forge_analysis(
    exp,
    blueprint(step_plot_isomers_per_comp())
  )$meta$nodes$node_1
  expect_identical(node$status, "skipped")
  expect_match(node$reason, "no rows annotated")
})

test_that("raw-scale and malformed-input errors are reported as failures", {
  exp <- glyexp::real_experiment2[1:3, 1:2]
  bp <- blueprint(step_plot_fuc_sia(weight = "abundance"), step_plot_fuc_sia())
  skip_if_glysmith_deps_not_installed(bp)
  withr::local_pdf(file = tempfile(fileext = ".pdf"))
  S4Vectors::metadata(exp)$scale <- "log2"
  res <- forge_analysis(exp, bp)
  expect_identical(res$meta$nodes$node_1$status, "failed")
  expect_match(res$meta$nodes$node_1$reason, "raw, linear-scale")
  expect_identical(res$meta$nodes$node_2$status, "success")

  exp <- glyexp::real_experiment[1:3, 1:2]
  SummarizedExperiment::rowData(exp)$protein_site[1] <- NA
  res <- forge_analysis(exp, blueprint(step_plot_fuc_sia()))
  expect_identical(res$meta$nodes$node_1$status, "failed")
  expect_match(res$meta$nodes$node_1$reason, "protein_site")
})

test_that("glycan plot steps are terminal and enforce explicit options", {
  steps <- list(
    step_plot_fuc_sia(),
    step_plot_n_glycan_profile(),
    step_plot_o_glycan_profile(),
    step_plot_isomers_per_comp(),
    step_plot_top_n_glycans()
  )
  for (s in steps) {
    expect_error(blueprint(s |> step_heatmap()), "terminal")
    expect_true(s$id %in% names(all_steps()))
    expect_true(paste0("step_", s$id) %in% names(.step_ai_prompts()))
  }
  expect_error(
    step_plot_n_glycan_profile(view = "type"),
    class = "rlib_error_dots_nonempty"
  )
  expect_error(step_plot_o_glycan_profile(core_set = "four"), "core_set")
  expect_error(step_plot_fuc_sia(weight = "area"), "weight")
  expect_error(
    step_plot_top_n_glycans(n = 3),
    class = "rlib_error_dots_nonempty"
  )
})
