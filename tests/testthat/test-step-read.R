read_test_step <- function(exp, ...) {
  step_read_data(
    assay = SummarizedExperiment::assay(exp),
    coldata = SummarizedExperiment::colData(exp),
    rowdata = SummarizedExperiment::rowData(exp),
    metadata = S4Vectors::metadata(exp),
    ...
  )
}

test_that("matrix input and prebuilt experiments feed the same downstream step", {
  for (exp in list(
    glyexp::real_experiment2[1:2, 1:3],
    glyexp::real_experiment[1:2, 1:3]
  )) {
    exp$condition <- factor(c("B", "A", "A"), levels = c("A", "B", "C"))
    S4Vectors::metadata(exp)$study <- "pilot"
    read <- step_read_data(
      assay = SummarizedExperiment::assay(exp),
      coldata = SummarizedExperiment::colData(exp)[3:1, , drop = FALSE],
      rowdata = SummarizedExperiment::rowData(exp)[2:1, , drop = FALSE],
      metadata = S4Vectors::metadata(exp)
    )
    subset <- blueprint(step_subset_groups("A"))
    direct <- forge_analysis(exp, subset, group_col = "condition")
    imported <- forge_analysis(
      blueprint = blueprint(read %=>% subset),
      group_col = "condition"
    )

    expect_identical(imported$meta$nodes$node_1$status, "success")
    expect_identical(imported$meta$nodes$node_2$status, "success")
    expect_equal(cast_data(imported, "node_1"), direct$data$root)
    expect_equal(cast_exp(imported), cast_exp(direct))
    expect_identical(colnames(cast_exp(imported)), colnames(exp)[2:3])
    expect_identical(levels(cast_data(imported, "node_1")$group), c("A", "B"))
  }
})

test_that("a read failure blocks its descendants and leaves other imports usable", {
  exp <- glyexp::real_experiment2[1:2, 1:3]
  exp$group <- c("A", "B", "A")
  missing_group <- exp
  missing_group$group <- NULL
  bp <- blueprint(fork(
    missing = read_test_step(missing_group) %=>% step_subset_groups("A"),
    valid = read_test_step(exp, exp_type = "glycomics")
  ))
  result <- suppressMessages(forge_analysis(NULL, bp))

  expect_identical(result$meta$nodes$node_1$status, "failed")
  expect_match(result$meta$nodes$node_1$reason, "group")
  expect_identical(result$meta$nodes$node_2$status, "blocked")
  expect_identical(result$meta$nodes$node_3$status, "success")
  expect_s4_class(cast_data(result, "node_3"), "GlycomicSE")
})

test_that("the selected glyexp constructor validates annotations and metadata", {
  glycomic <- glyexp::real_experiment2[1:2, 1:2]
  glycoproteomic <- glyexp::real_experiment[1:2, 1:2]
  bp <- blueprint(
    read_test_step(glycoproteomic, exp_type = "glycomics"),
    read_test_step(glycomic, exp_type = "glycoproteomics"),
    step_read_data(
      assay = SummarizedExperiment::assay(glycomic),
      coldata = SummarizedExperiment::colData(glycomic),
      rowdata = SummarizedExperiment::rowData(glycomic),
      metadata = list()
    )
  )
  result <- suppressMessages(forge_analysis(NULL, bp))
  expect_s4_class(cast_data(result, "node_1"), "GlycomicSE")
  expect_identical(result$meta$nodes$node_2$status, "failed")
  expect_match(result$meta$nodes$node_2$reason, "protein")
  expect_identical(result$meta$nodes$node_3$status, "failed")
  expect_match(result$meta$nodes$node_3$reason, "glycan_type")
})

test_that("only root readers supply data for routes without an input experiment", {
  exp <- glyexp::real_experiment2[1:2, 1:3]
  exp$group <- c("A", "B", "A")
  subset <- step_subset_groups("B")
  read <- read_test_step(exp[, c(1, 3)])
  expect_error(blueprint(subset %=>% read))
  expect_error(forge_analysis(NULL, blueprint(subset)))
  mixed <- blueprint(imported = read, original = subset)
  expect_error(forge_analysis(NULL, mixed))
  result <- forge_analysis(exp, mixed)
  expect_identical(
    colnames(cast_data(result, "node_1")),
    colnames(exp)[c(1, 3)]
  )
  expect_identical(colnames(cast_data(result, "node_2")), colnames(exp)[2])
  expect_equal(cast_exp(result), result$data$root)
})

test_that("a saved pGlyco3 step reads its file at execution with reader options", {
  skip_if_not_installed("glyread", minimum_version = "0.12.5")
  path <- withr::local_tempfile(fileext = ".txt")
  samples <- data.frame(sample = c("A", "B"), condition = c("case", "control"))
  bp <- blueprint(step_read_pglyco3(
    path,
    sample_info = samples,
    glycan_type = "O-GalNAc",
    sample_name_converter = function(x) sub("^run_", "", x)
  ))
  saved <- withr::local_tempfile(fileext = ".rds")
  write_blueprint(bp, saved)

  readr::write_tsv(
    tibble::tibble(
      RawName = c("run_A", "run_B"),
      MonoArea = c(20, 40),
      Peptide = "EKDVJK",
      Proteins = "sp|P13674|P4HA1_HUMAN",
      Genes = "P4HA1",
      GlycanComposition = "H(3)N(2)",
      PlausibleStruct = "(N(N(H(H)(H))))",
      GlySite = 5L,
      ProSites = "259"
    ),
    path
  )
  result <- forge_analysis(NULL, read_blueprint(saved), group_col = "condition")
  expect_identical(result$meta$nodes$node_1$status, "success")
  exp <- cast_exp(result)
  expect_s4_class(exp, "GlycoproteomicSE")
  expect_identical(colnames(exp), samples$sample)
  expect_equal(as.numeric(SummarizedExperiment::assay(exp)), c(20, 40))
  expect_identical(S4Vectors::metadata(exp)$glycan_type, "O-GalNAc")
  expect_identical(exp$group, factor(samples$condition))
})

test_that("format steps expose the arguments of their glyread readers", {
  skip_if_not_installed("glyread", minimum_version = "0.12.5")
  readers <- paste0(
    "read_",
    c(
      "byonic_byologic",
      "byonic_pglycoquant",
      "glycan_finder",
      "glyco_decipher",
      "glyco_decipher_glypep_quant",
      "glyhunter",
      "msfragger",
      "pglyco3",
      "pglyco3_glypep_quant",
      "pglyco3_pglycoquant",
      "strucgp"
    )
  )
  expect_true(all(
    paste0("step_", readers) %in% getNamespaceExports("glysmith")
  ))
  for (reader in intersect(readers, getNamespaceExports("glyread"))) {
    wrapper <- getExportedValue("glysmith", paste0("step_", reader))
    actual <- formals(wrapper)
    expected <- formals(getExportedValue("glyread", reader))
    if (reader == "read_pglyco3_pglycoquant" && !"orgdb" %in% names(expected)) {
      actual$orgdb <- NULL
    }
    expect_identical(actual, expected)
    expect_identical(wrapper("input")$id, reader)
  }
})

test_that("reader dependency checks reflect the options available in glyread", {
  skip_if_not_installed("glyread", minimum_version = "0.12.5")
  release <- blueprint(step_read_pglyco3_pglycoquant("data.list"))
  expect_true(suppressMessages(check_glysmith_deps(release, "error")))

  development <- list(
    step_read_pglyco3_pglycoquant("data.list", orgdb = "org.Mm.eg.db"),
    step_read_pglyco3_glypep_quant("site.csv"),
    step_read_glyco_decipher_glypep_quant("site.csv")
  )
  for (step in development) {
    bp <- blueprint(step)
    if (utils::packageVersion("glyread") >= "0.12.5.9000") {
      expect_true(suppressMessages(check_glysmith_deps(bp, "error")))
    } else {
      expect_error(check_glysmith_deps(bp, "error"), "glyread")
    }
  }
})
