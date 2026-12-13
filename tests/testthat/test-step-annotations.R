test_that("per-glycan annotations and structure filtering preserve feature IDs", {
  skip_if_not_installed("glydet")
  skip_if_not_installed("glyrex")
  skip_if_not_installed("glydb")
  x <- glyexp::real_experiment2[, 1:6]
  x$group <- droplevels(x$group)
  info <- .get_var_info(x)
  info$glycan_structure[1] <- NA
  x <- .set_var_info(x, info)
  res <- forge_analysis(
    x,
    blueprint(
      step_add_meta_properties(mp_fns = c("nFc", "nS")) |>
        step_filter_row(nFc > 0),
      step_filter_structure(pattern = "Fuc"),
      step_filter_structure(
        pattern = "Fuc",
        negate = TRUE,
        keep_missing = TRUE
      ),
      step_annotate_glytoucan()
    )
  )
  expect_nodes_ok(res)
  expect_identical(
    names(res$tables$node_1__meta_properties),
    c(".variable", "nFc", "nS")
  )
  expect_equal(
    SummarizedExperiment::assay(res$data$node_1),
    SummarizedExperiment::assay(x)
  )
  expect_true(all(.get_var_info(res$data$node_2)$nFc > 0))
  hits <- glyrex::rex_detect(info$glycan_structure, "Fuc")
  expect_equal(res$data$node_3, x[which(hits), ])
  expect_equal(res$data$node_4, x[which(!hits | is.na(hits)), ])
  expect_true(is.na(res$tables$node_5__glytoucan$glytoucan[1]))
  expect_true(any(!is.na(.get_var_info(res$data$node_5)$glytoucan)))
})

test_that("FASTA annotation, pseudo-glycomes and site ratios use compatible inputs", {
  skip_if_not_installed("glyclean", "0.18.0")
  skip_if_not_installed("glyenzy")
  x <- glyexp::real_experiment[1:30, 1:6]
  x$group <- droplevels(x$group)
  info <- .get_var_info(x)
  proteins <- unique(info$protein)
  fasta <- stats::setNames(
    rep(strrep("A", max(info$protein_site) + 10), length(proteins)),
    proteins
  )
  result <- forge_analysis(
    x,
    blueprint(
      step_add_site_seq(fasta = fasta, n_aa = 3),
      step_pseudo_glycome(aggr_method = "mean"),
      step_product_substrate_ratio(enzymes = c("FUT8", "ST6GAL1"))
    )
  )
  expect_nodes_ok(result)
  expect_true(all(
    nchar(result$tables$node_1__site_sequences$site_sequence) == 7
  ))
  expect_equal(
    result$data$node_2,
    glyexp::as_pseudo_glycome(x, aggr_method = "mean")
  )
  expect_s4_class(result$data$node_2, "GlycomicSE")
  expect_equal(
    result$data$node_3,
    suppressWarnings(glyenzy::product_substrate_ratio(x, c("FUT8", "ST6GAL1")))
  )
  expect_true(all(
    c("protein", "protein_site", "enzyme") %in%
      names(result$tables$node_3__product_substrate_ratio)
  ))
  expect_false(
    step_pseudo_glycome()$condition(new_ctx(
      glyexp::real_experiment2,
      "group"
    ))$check
  )
  expect_false(
    step_product_substrate_ratio()$condition(new_ctx(
      glyexp::set_scale(x, "logx"),
      "group"
    ))$check
  )
})

test_that("database enhancement keeps unmatched rows and records original annotations", {
  skip_if_not_installed("glyanno")
  x <- glyexp::real_experiment2[1:3, 1:6]
  x$group <- droplevels(x$group)
  input <- .get_var_info(x)
  comp <- glyrepr::as_glycan_composition(c("Man(3)GlcNAc(3)", NA, NA))
  struc <- input$glycan_structure[c(1, NA, NA)]
  local_mocked_bindings(
    enhance_comp = function(comps, return_best, ...) {
      expect_true(return_best)
      comp
    },
    enhance_struc = function(strucs, return_best, ...) {
      expect_true(return_best)
      struc
    },
    .package = "glyanno"
  )
  result <- forge_analysis(
    x,
    blueprint(step_enhance_composition(), step_enhance_structure())
  )
  expect_nodes_ok(result)
  expect_identical(
    result$tables$node_1__enhanced_compositions$matched,
    c(TRUE, FALSE, FALSE)
  )
  expect_equal(.get_var_info(result$data$node_1)$glycan_composition[1], comp[1])
  expect_equal(result$data$node_1[-1, ], x[-1, ])
  expect_equal(result$data$node_2, x)
  expect_equal(
    result$tables$node_2__enhanced_structures$original,
    input$glycan_structure
  )
})

test_that("inference can override or clear the experiment type filter", {
  skip_if_not_installed("glyanno")
  x <- glyexp::real_experiment2[1:3, 1:4]
  x$group <- droplevels(x$group)
  input <- .get_var_info(x)
  x <- .set_var_info(x, input["glycan_composition"])
  calls <- list()
  local_mocked_bindings(
    comp_to_struc = function(comps, ..., glycan_type) {
      calls[[length(calls) + 1L]] <<- list(glycan_type)
      input$glycan_structure
    },
    .package = "glyanno"
  )
  result <- forge_analysis(
    x,
    blueprint(
      step_infer_structure(),
      step_infer_structure(glycan_type = NULL),
      step_infer_structure(glycan_type = "O")
    )
  )
  expect_nodes_ok(result)
  expect_identical(calls, list(list("N"), list(NULL), list("O")))
})
