# ----- step_preprocess -----
test_that("step_preprocess rejects the removed rep_col argument", {
  expect_false("rep_col" %in% names(formals(step_preprocess)))
  expect_error(blueprint(step_preprocess(rep_col = "specimen")), "rep_col")
  expect_error(blueprint(step_preprocess(rep_col = NULL)), "rep_col")
})

test_that("only the QC step creates replicate scatter plots after preprocessing", {
  exp <- glyexp::real_experiment2[1:52, 1:12]
  SummarizedExperiment::colData(exp)$specimen <- rep(letters[1:6], each = 2)
  bp <- blueprint(
    step_preprocess() |>
      step_plot_qc(method = "rep_scatter", rep_col = "specimen", n_pairs = 1)
  )
  skip_if_glysmith_deps_not_installed(bp)
  res <- suppressMessages(forge_analysis(exp, bp))

  expect_identical(res$meta$nodes$node_1$status, "success")
  expect_identical(res$meta$nodes$node_2$status, "success")
  expect_named(res$plots, "node_2__qc_rep_scatter")
})

test_that("step_preprocess overwrites exp and writes raw_exp", {
  exp <- glyexp::real_experiment |>
    glyexp::slice_head_row(10)
  # We use sum to check if the expression matrix is changed
  old_sum <- sum(SummarizedExperiment::assay(exp), na.rm = TRUE)
  bp <- blueprint(step_preprocess())
  suppressMessages(res <- forge_analysis_se(exp, bp))
  new_exp <- res$data$exp
  raw_exp <- res$data$node_1__raw_exp
  expect_equal(
    sum(SummarizedExperiment::assay(raw_exp), na.rm = TRUE),
    old_sum
  )
  expect_false(
    sum(SummarizedExperiment::assay(new_exp), na.rm = TRUE) == old_sum
  )
})

test_that("step_preprocess keeps QC samples if present", {
  # Create experiment with QC samples
  exp <- glyexp::real_experiment |>
    glyexp::slice_head_row(10)
  # Extend sample_info with QC samples
  new_sample_info <- dplyr::bind_rows(
    tibble::as_tibble(SummarizedExperiment::colData(exp), rownames = "sample"),
    tibble::tibble(
      sample = c("QC1", "QC2"),
      group = factor(
        "QC",
        levels = c(
          levels(SummarizedExperiment::colData(exp)$group),
          "QC"
        )
      )
    )
  )

  # Extend expr_mat with QC columns (duplicate existing samples as QC)
  new_expr_mat <- cbind(
    SummarizedExperiment::assay(exp),
    QC1 = SummarizedExperiment::assay(exp)[, "C1"],
    QC2 = SummarizedExperiment::assay(exp)[, "C2"]
  )

  # Create new experiment with QC samples
  exp_with_qc <- glyexp::GlycoproteomicSE(
    abundance = new_expr_mat,
    colData = S4Vectors::DataFrame(
      dplyr::select(new_sample_info, -"sample"),
      row.names = new_sample_info$sample
    ),
    rowData = SummarizedExperiment::rowData(exp),
    metadata = S4Vectors::metadata(exp)
  )

  # Verify QC samples exist before preprocessing
  groups_before <- unique(as.character(
    SummarizedExperiment::colData(exp_with_qc)$group
  ))
  expect_true("QC" %in% groups_before)
  expect_equal(ncol(exp_with_qc), 14) # 12 original + 2 QC

  # Run preprocessing
  bp <- blueprint(step_preprocess())
  suppressMessages(res <- forge_analysis_se(exp_with_qc, bp))

  # Verify QC samples are left for users to handle explicitly.
  sample_info_after <- tibble::as_tibble(
    SummarizedExperiment::colData(res$exp),
    rownames = "sample"
  )
  groups_after <- unique(as.character(sample_info_after$group))
  samples_after <- sample_info_after$sample
  expect_true("QC" %in% groups_after)
  expect_true(all(c("QC1", "QC2") %in% samples_after))
})

test_that("step_preprocess does not pass qc_name to auto_clean", {
  exp <- glyexp::real_experiment |>
    glyexp::slice_head_row(10)
  passed_args <- NULL

  local_mocked_bindings(
    auto_clean = function(exp, ...) {
      passed_args <<- names(list(...))
      exp
    },
    .package = "glyclean"
  )

  ctx <- glysmith:::new_ctx(exp, "group")
  suppressMessages(glysmith:::.run_preprocess(
    ctx,
    batch_col = "batch",
    remove_preset = "discovery",
    batch_prop_threshold = 0.3,
    check_batch_confounding = TRUE,
    batch_confounding_threshold = 0.4
  ))

  expect_false("qc_name" %in% passed_args)
})

test_that("step_plot_qc generates plots with correct prefixes", {
  exp <- glyexp::real_experiment |>
    glyexp::slice_head_row(10)

  # Test pre-QC with qc_pre_ prefix (includes missing value plots)
  bp_pre <- blueprint(step_plot_qc(when = "pre"))
  suppressMessages(res_pre <- forge_analysis_se(exp, bp_pre))
  expect_true("node_1__qc_pre_missing_heatmap" %in% names(res_pre$plots))
  expect_false("node_1__qc_missing_heatmap" %in% names(res_pre$plots))
  expect_true("node_1__qc_pre_tic_bar" %in% names(res_pre$plots)) # common plot with pre_ prefix

  # Test post-QC with standard qc_ prefix (missing value plots are pre-only)
  bp_post <- blueprint(step_plot_qc(when = "post"))
  suppressMessages(res_post <- forge_analysis_se(exp, bp_post))
  expect_true("node_1__qc_tic_bar" %in% names(res_post$plots)) # common plot uses standard prefix
  expect_false("node_1__qc_pre_tic_bar" %in% names(res_post$plots))
})

test_that("step_plot_qc can appear twice in a blueprint", {
  exp <- glyexp::real_experiment |>
    glyexp::slice_head_row(10)

  bp <- blueprint(
    br(NULL, name = "before", route = step_plot_qc(when = "pre")) |>
      step_preprocess() |>
      step_plot_qc(when = "post")
  )
  nodes <- .compile_blueprint(bp)$nodes
  expect_length(nodes, 3)
  expect_equal(nodes[[1]]$step$id, "plot_qc_pre")
  expect_equal(nodes[[3]]$step$id, "plot_qc_post")

  suppressMessages(res <- forge_analysis_se(exp, bp))
  # Pre-QC has pre_ prefix for all plots including common ones
  expect_true("node_1__qc_pre_missing_heatmap" %in% names(res$plots))
  expect_true("node_1__qc_pre_tic_bar" %in% names(res$plots))
  # Post-QC has standard prefix for common plots (missing plots are pre-only)
  expect_true("node_3__qc_tic_bar" %in% names(res$plots))
  # Both pre and post QC plots exist
  expect_true("node_1__qc_pre_tic_bar" %in% names(res$plots))
})

test_that("row and column steps reproduce glyexp filters on each route input", {
  make_plan <- function(ids, min_score) {
    blueprint(
      step_filter_row(NULL, .variable %in% ids, score >= .env$min_score) |>
        step_filter_col(
          group %in% c("B", "A"),
          !is.na(batch),
          .drop_levels = TRUE
        )
    )
  }
  for (exp in test_glysmith_containers()) {
    exp <- exp[1:5, 1:6]
    SummarizedExperiment::rowData(exp)$score <- c(1, NA, 2, 3, 4)
    exp$group <- factor(rep(c("B", "C", "A"), 2), levels = c("A", "B", "C"))
    exp$batch <- c(1, 1, NA, 2, 2, 2)
    ids <- rownames(exp)[1:4]
    path <- withr::local_tempfile()
    write_blueprint(make_plan(ids, 2), path)
    result <- forge_analysis(exp, read_blueprint(path))
    rows <- glyexp::filter_row(exp, .variable %in% ids, score >= 2)
    cols <- glyexp::filter_col(
      rows,
      group %in% c("B", "A"),
      !is.na(batch),
      .drop_levels = TRUE
    )
    expect_identical(cast_data(result, "node_1"), rows)
    expect_identical(cast_exp(result), cols)
    expect_identical(cast_data(result, "node_1__full_exp"), exp)
    expect_identical(cast_data(result, "node_2__full_exp"), rows)
  }
})

test_that("filter steps preserve glyexp defaults and empty subsets", {
  exp <- glyexp::real_experiment2[1:3, 1:6]
  exp$group <- factor(rep(c("A", "B", "C"), 2))
  bp <- blueprint(
    step_filter_col(NULL, group == "B"),
    step_filter_row(NULL, FALSE),
    step_filter_col(NULL, .sample == "absent"),
    step_filter_col() |> step_filter_row()
  )
  result <- forge_analysis(exp, bp)
  expect_identical(
    cast_data(result, "node_1"),
    glyexp::filter_col(exp, group == "B")
  )
  expect_identical(cast_data(result, "node_2"), glyexp::filter_row(exp, FALSE))
  expect_identical(
    cast_data(result, "node_3"),
    glyexp::filter_col(exp, .sample == "absent")
  )
  expect_identical(cast_data(result, "node_5"), exp)
})

test_that("filter steps capture injected predicates when the route is built", {
  exp <- glyexp::real_experiment2[1:3, 1:6]
  exp$group <- factor(rep(c("A", "B"), 3))
  selected <- "A"
  predicates <- rlang::quos(.sample != "unused", group == !!selected)
  bp <- blueprint(step_filter_row() |> step_filter_col(!!!predicates))
  predicates <- rlang::quos(FALSE)
  expect_identical(
    cast_exp(forge_analysis(exp, bp)),
    glyexp::filter_col(exp, group == "A")
  )
})

# ----- step_ident_overview -----
test_that("step_ident_overview generates summary", {
  exp <- glyexp::real_experiment |>
    glyexp::slice_head_row(10)
  bp <- blueprint(step_ident_overview())
  suppressMessages(res <- forge_analysis_se(exp, bp))
  expect_true("node_1__summary" %in% names(res$tables))
})

# ----- step_adjust_protein -----
make_protein_expr <- function(exp) {
  protein_tbl <- tibble::as_tibble(
    SummarizedExperiment::rowData(exp),
    rownames = "variable"
  ) |>
    dplyr::select(dplyr::all_of(c("variable", "protein")))

  expr_tbl <- tibble::as_tibble(
    SummarizedExperiment::assay(exp),
    rownames = "variable"
  ) |>
    dplyr::left_join(protein_tbl, by = "variable") |>
    dplyr::group_by(.data$protein) |>
    dplyr::summarise(
      dplyr::across(
        -dplyr::all_of("variable"),
        ~ stats::median(.x, na.rm = TRUE)
      ),
      .groups = "drop"
    )

  list(
    tbl = expr_tbl,
    mat = expr_tbl |>
      tibble::column_to_rownames("protein") |>
      as.matrix()
  )
}

test_that("step_adjust_protein adjusts exp from csv/tsv/rds", {
  exp <- glyexp::real_experiment |>
    glyexp::slice_head_row(50)

  pro_expr <- make_protein_expr(exp)
  csv_path <- tempfile(fileext = ".csv")
  tsv_path <- tempfile(fileext = ".tsv")
  rds_path <- tempfile(fileext = ".rds")

  readr::write_csv(pro_expr$tbl, csv_path)
  readr::write_tsv(pro_expr$tbl, tsv_path)
  readr::write_rds(pro_expr$mat, rds_path)

  run_adjust <- function(path) {
    bp <- blueprint(step_adjust_protein(pro_expr_path = path))
    suppressMessages(forge_analysis_se(exp, bp))
  }

  purrr::walk(c(csv_path, tsv_path, rds_path), function(path) {
    res <- run_adjust(path)
    expect_true("node_1__unadj_exp" %in% names(res$data))
    expect_true("exp" %in% names(res$data))
    expect_false(
      isTRUE(all.equal(
        sum(SummarizedExperiment::assay(res$data$exp), na.rm = TRUE),
        sum(
          SummarizedExperiment::assay(res$data$node_1__unadj_exp),
          na.rm = TRUE
        )
      ))
    )
  })
})


test_that("step_plot_qc accepts NULL as the generic QC stage", {
  qc <- step_plot_qc(when = NULL)

  expect_s3_class(qc, "glysmith_step")
  expect_identical(qc$id, "plot_qc_generic")
  expect_identical(qc$label, "QC")
  expect_no_error(blueprint(qc, qc))
  expect_no_error(blueprint(qc))
})
