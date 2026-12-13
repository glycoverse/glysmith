#' Step: Plot QC
#'
#' @description
#' Generate quality control plots for the experiment using `glyclean` plotting functions.
#' This step can be used before AND after `step_preprocess()` to generate QC plots at different stages.
#'
#' This step requires `exp` (experiment data).
#'
#' @details
#' Data required:
#' - `exp`: The experiment to plot QC for
#'
#' The default panel (`method = NULL`) generates the following plots.
#' - `qc_missing_heatmap`: Missing value heatmap
#' - `qc_missing_samples_bar`: Missing value bar plot on samples
#' - `qc_missing_variables_bar`: Missing value bar plot on variables
#' - `qc_tic_bar`: Total intensity count bar plot
#' - `qc_rank_abundance`: Rank abundance plot
#' - `qc_int_boxplot`: Intensity boxplot
#' - `qc_rle`: RLE plot
#' - `qc_cv_dent`: CV density plot
#' - `qc_batch_pca`: PCA score plot colored by batch (if `batch_col` provided)
#' - `qc_rep_scatter`: Replicate scatter plots (if `rep_col` provided)
#'
#' When `when = "pre"`, plots are prefixed with `qc_pre_` to distinguish from post-QC plots.
#' When `when = "post"` or `NULL`, plots use the standard `qc_` prefix.
#'
#' @param when Character string indicating when this QC step is run.
#'   Use `"pre"` for pre-preprocessing QC, `"post"` for post-preprocessing QC,
#'   or `"generic"` (also `NULL`) for generic QC. This is appended to the step ID.
#'   Default is `"post"`.
#' @param batch_col Column name for batch information (for `glyclean::plot_batch_pca()`).
#' @param rep_col Column name for replicate information (for `glyclean::plot_rep_scatter()`).
#' @param plot_width Width of plots in inches. Default is 7.
#' @param plot_height Height of plots in inches. Default is 5.
#' @param method A single QC plot to generate at any stage. Choose
#'   `"missing_heatmap"`, `"missing_bar"`, `"tic_bar"`, `"rank_abundance"`,
#'   `"int_boxplot"`, `"rle"`, `"cv_dent"`, `"batch_pca"` or `"rep_scatter"`.
#'
#' @param on Axis for a single missingness bar plot (sample or variable).
#' @param by Grouping column or vector for a single intensity boxplot, RLE or CV density plot.
#' @param n_pairs Number of pairs for a replicate scatter plot.
#' @param seed Random seed for choosing replicate pairs.
#' @param show_colnames,fontsize_col,angle_col,border_color,legend,main Extra
#'   [pheatmap::pheatmap()] controls for `method = "missing_heatmap"`.
#'   In a pre-processing panel these affect only the missingness heatmap.
#' @template step-route
#' @examples
#' step_plot_qc(when = "pre")
#' step_plot_qc(when = "post")
#' step_plot_qc(when = "post", method = "missing_bar", on = "variable")
#' @seealso [glyclean::plot_missing_heatmap()], [glyclean::plot_tic_bar()], and other glyclean plotting functions.
#' @export
step_plot_qc <- function(
  .upstream = NULL,
  ...,
  when = "post",
  batch_col = "batch",
  rep_col = NULL,
  plot_width = 7,
  plot_height = 5,
  method = NULL,
  on = "sample",
  by = NULL,
  n_pairs = 9,
  seed = 123,
  show_colnames = TRUE,
  fontsize_col = 10,
  angle_col = "270",
  border_color = "grey60",
  legend = TRUE,
  main = NA_character_
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_choice(when, c("pre", "post", "generic"), null.ok = TRUE)
  when <- when %||% "generic"
  plots <- NULL
  label <- switch(
    when,
    pre = "QC (pre-preprocessing)",
    post = "QC (post-preprocessing)",
    generic = "QC"
  )
  id <- paste0("plot_qc_", when)
  if (!is.null(method)) {
    method <- rlang::arg_match(method, names(.qc_plot_descriptions))
  }
  heatmap <- list(
    show_colnames = show_colnames,
    fontsize_col = fontsize_col,
    angle_col = angle_col,
    border_color = border_color,
    legend = legend,
    main = main
  )
  allowed <- switch(
    method %||% "panel",
    panel = c("batch_col", "rep_col", if (when == "pre") names(heatmap)),
    missing_heatmap = names(heatmap),
    missing_bar = "on",
    int_boxplot = ,
    rle = ,
    cv_dent = "by",
    batch_pca = "batch_col",
    rep_scatter = c("rep_col", "n_pairs", "seed"),
    character()
  )
  args <- .method_options(
    method %||% "panel",
    match.call(),
    c(
      heatmap,
      list(
        batch_col = batch_col,
        rep_col = rep_col,
        on = on,
        by = by,
        n_pairs = n_pairs,
        seed = seed
      )
    ),
    allowed
  )
  if (!is.null(method)) {
    if (method == "rep_scatter" && is.null(rep_col)) {
      cli::cli_abort("Supply {.arg rep_col} for a replicate scatter plot.")
    }
    plots <- rlang::set_names(list(args), method)
    id <- paste0(id, "_", .qc_plot_name(method, args))
    label <- paste(label, method)
  }

  step(
    .upstream = .upstream,
    id = id,
    connected = .exp_port(),
    label = label,
    run = function(ctx) {
      .run_plot_qc(
        ctx,
        when,
        batch_col,
        rep_col,
        plot_width,
        plot_height,
        plots,
        heatmap_args = args[intersect(names(args), names(heatmap))]
      )
    },
    packages = c(
      "glyclean",
      switch(
        method %||% "",
        missing_heatmap = c("pheatmap", "ggplotify"),
        batch_pca = "factoextra",
        rep_scatter = "patchwork"
      )
    ),
    signature = .step_signature(match.call())
  )
}

.run_plot_qc <- function(
  ctx,
  when,
  batch_col,
  rep_col,
  plot_width,
  plot_height,
  plots = NULL,
  heatmap_args = list()
) {
  exp <- ctx_get_data(ctx, "exp")
  plan <- plots %||% .default_qc_plots(exp, when, batch_col, rep_col)
  if (is.null(plots) && when == "pre") {
    plan$missing_heatmap <- heatmap_args
  }
  for (i in seq_along(plan)) {
    method <- names(plan)[i]
    args <- plan[[i]]
    name <- .qc_plot_name(method, args)
    plot_id <- paste0(if (when == "pre") "qc_pre_" else "qc_", name)
    plot <- tryCatch(
      rlang::exec(
        getExportedValue("glyclean", paste0("plot_", method)),
        exp = exp,
        !!!args
      ),
      error = function(e) {
        if (!is.null(plots)) {
          stop(e)
        }
        cli::cli_warn(
          "Failed to generate plot {plot_id}: {conditionMessage(e)}"
        )
        NULL
      }
    )
    if (!is.null(plot)) {
      desc <- switch(
        name,
        missing_samples_bar = "Missing value bar plot on samples.",
        missing_variables_bar = "Missing value bar plot on variables.",
        .qc_plot_descriptions[[method]]
      )
      if (when == "pre") {
        desc <- paste0("Preprocess QC (pre): ", desc)
      }
      ctx <- ctx_add_plot(
        ctx,
        plot_id,
        plot,
        desc,
        width = plot_width,
        height = plot_height
      )
    }
  }
  ctx
}

.qc_plot_descriptions <- c(
  missing_heatmap = "Missing value heatmap.",
  missing_bar = "Missing value proportions.",
  tic_bar = "Total intensity count (TIC) bar plot.",
  rank_abundance = "Rank abundance plot.",
  int_boxplot = "Log2 intensity boxplot.",
  rle = "Relative Log Expression (RLE) plot.",
  cv_dent = "Coefficient of Variation (CV) density plot.",
  batch_pca = "PCA score plot colored by batch.",
  rep_scatter = "Replicate scatter plots."
)

.qc_plot_name <- function(method, args) {
  if (method == "missing_bar") {
    on <- rlang::arg_match0(
      args$on %||% "sample",
      c("sample", "samples", "variable", "variables")
    )
    return(
      if (on %in% c("sample", "samples")) {
        "missing_samples_bar"
      } else {
        "missing_variables_bar"
      }
    )
  }
  method
}

.default_qc_plots <- function(exp, when, batch_col, rep_col) {
  plots <- list()
  if (when == "pre") {
    plots <- list(
      missing_heatmap = list(),
      missing_bar = list(on = "sample"),
      missing_bar = list(on = "variable")
    )
  }
  plots <- c(
    plots,
    list(
      tic_bar = list(),
      rank_abundance = list(),
      int_boxplot = list(by = "group"),
      rle = list(by = "group"),
      cv_dent = list(by = "group")
    )
  )
  sample_cols <- colnames(.get_sample_info(exp))
  if (!is.null(batch_col) && batch_col %in% sample_cols) {
    plots$batch_pca <- list(batch_col = batch_col)
  }
  if (!is.null(rep_col) && rep_col %in% sample_cols) {
    plots$rep_scatter <- list(rep_col = rep_col)
  }
  plots
}

#' Step: Preprocessing
#'
#' @description
#' Preprocess the experiment using `glyclean::auto_clean()`.
#' This step can be omitted if the experiment is already preprocessed.
#'
#' This step requires `exp` (experiment data).
#'
#' @details
#' Data required:
#' - `exp`: The experiment to preprocess
#'
#' Data generated:
#' - `raw_exp`: The input to this preprocessing step
#'
#' Subsequent steps read the processed experiment from `exp`.
#' For replicate scatter plots, pass the replicate column to [step_plot_qc()]
#' with `rep_col`.
#'
#' @param batch_col Column name for batch effect handling.
#' @param remove_preset Removal preset: "simple", "discovery", or "biomarker".
#' @param batch_prop_threshold Threshold for batch proportion filtering.
#' @param check_batch_confounding Whether to check for batch confounding.
#' @param batch_confounding_threshold Threshold for batch confounding detection.
#' @inheritParams glyclean::auto_clean
#'
#' @template step-route
#' @examples
#' step_preprocess()
#' step_preprocess(remove_preset = "discovery")
#' blueprint(step_preprocess() |> step_plot_qc(rep_col = "specimen"))
#' @seealso [glyclean::auto_clean()], [step_remove()], [step_normalize()],
#'   [step_impute()], [step_aggregate()], [step_correct_batch_effect()]
#' @export
step_preprocess <- function(
  .upstream = NULL,
  ...,
  batch_col = "batch",
  remove_preset = "discovery",
  batch_prop_threshold = 0.3,
  check_batch_confounding = TRUE,
  batch_confounding_threshold = 0.4,
  group_col = "group",
  standardize_variable = TRUE,
  seed = 123
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  signature <- .step_signature(match.call())

  step(
    .upstream = .upstream,
    id = "preprocess",
    connected = .exp_port("exp"),
    label = "Preprocessing",
    run = function(ctx) {
      .run_preprocess(
        ctx,
        batch_col = batch_col,
        remove_preset = remove_preset,
        batch_prop_threshold = batch_prop_threshold,
        check_batch_confounding = check_batch_confounding,
        batch_confounding_threshold = batch_confounding_threshold,
        group_col = group_col,
        standardize_variable = standardize_variable,
        seed = seed
      )
    },
    report = function(x) {
      .report_preprocess(x)
    },
    packages = "glyclean",
    signature = signature
  )
}

#' Run preprocessing
#'
#' @param ctx Analysis context.
#' @inheritParams step_preprocess
#'
#' @returns Updated analysis context.
#' @noRd
.run_preprocess <- function(
  ctx,
  batch_col,
  remove_preset,
  batch_prop_threshold,
  check_batch_confounding,
  batch_confounding_threshold,
  group_col = "group",
  standardize_variable = TRUE,
  seed = 123,
  normalize_to_try = NULL,
  impute_to_try = NULL
) {
  # Previously saved native routes call this helper with both legacy defaults.
  if (!is.null(normalize_to_try) || !is.null(impute_to_try)) {
    cli::cli_abort(
      "Rebuild this preprocessing route using {.fn step_normalize} or {.fn step_impute} for explicit methods."
    )
  }
  exp <- ctx_get_data(ctx, "exp")
  clean_exp <- glyclean::auto_clean(
    exp,
    batch_col = batch_col,
    remove_preset = remove_preset,
    batch_prop_threshold = batch_prop_threshold,
    check_batch_confounding = check_batch_confounding,
    batch_confounding_threshold = batch_confounding_threshold,
    group_col = group_col,
    standardize_variable = standardize_variable,
    seed = seed
  )
  .store_preprocessed_exp(ctx, clean_exp)
}

#' Report preprocessing results
#'
#' @param x Analysis context after preprocessing.
#'
#' @returns A summary string for the report.
#' @noRd
.report_preprocess <- function(x) {
  text <- paste(x$meta$logs$preprocess, collapse = "\n")
  replacements <- c(
    "gfs" = "glycoform (with structure)",
    "gf" = "glycoform",
    "gps" = "glycopeptide (with structure)",
    "gp" = "glycopeptide"
  )
  for (pattern in names(replacements)) {
    text <- stringr::str_replace_all(text, pattern, replacements[[pattern]])
  }
  paste0("<AI>", text, "</AI>")
}

#' Normalize sample abundances
#'
#' Use [glyclean::auto_normalize()] or select a `normalize_*` function by
#' its suffix. The step updates the active experiment (`exp`). Each
#' cleaning step saves its input with its node ID and the suffix `__raw_exp`.
#'
#' @param method Use `"auto"` to choose by experiment type, or select
#'   `"median"`, `"median_abs"`, `"median_quotient"`, `"total_area"`,
#'   `"quantile"`, `"loessf"`, `"loesscyc"`, `"rlr"`, `"rlrma"`,
#'   `"rlrmacyc"` or `"vsn"`.
#' @param by Grouping column or vector for median quotient, quantile, loess, robust regression and VSN normalization.
#' @param n_iter Number of cycles for `rlrmacyc`.
#' @param seed Random seed for VSN.
#' @template step-route
#' @examples
#' blueprint(
#'   step_normalize(method = "median_quotient", by = "group") |>
#'   step_pca()
#' )
#' @export
step_normalize <- function(
  .upstream = NULL,
  ...,
  method = c(
    "auto",
    "median",
    "median_abs",
    "median_quotient",
    "total_area",
    "quantile",
    "loessf",
    "loesscyc",
    "rlr",
    "rlrma",
    "rlrmacyc",
    "vsn"
  ),
  by = NULL,
  n_iter = 3,
  seed = 123
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  method <- rlang::arg_match(method)
  allowed <- switch(
    method,
    auto = character(),
    median = ,
    median_abs = ,
    total_area = character(),
    rlrmacyc = c("by", "n_iter"),
    vsn = c("by", "seed"),
    "by"
  )
  args <- .method_options(
    method,
    match.call(),
    list(by = by, n_iter = n_iter, seed = seed),
    allowed
  )
  .clean_step(
    .upstream = .upstream,
    signature = .step_signature(match.call()),
    operation = .glyclean_method("normalize", method),
    label = paste0("Normalize abundances (", method, ")"),
    args = args,
    packages = switch(method, vsn = "vsn", rlr = , rlrma = , rlrmacyc = "MASS")
  )
}

#' Impute missing abundances
#'
#' Use [glyclean::auto_impute()] or select an `impute_*` function by its
#' suffix. Automatic imputation uses the full sample set. For grouped
#' imputation, select a method that accepts `by`.
#'
#' @param method Imputation method. `"auto"` selects by experiment type and
#'   sample count. Explicit methods are `"zero"`, `"sample_min"`,
#'   `"half_sample_min"`, `"sw_knn"`, `"fw_knn"`, `"bpca"`, `"ppca"`,
#'   `"svd"`, `"min_prob"`, `"miss_forest"` and `"dreamai"`.
#' @param dreamai_methods Components for [glyclean::impute_dreamai()]. Choose
#'   from `"KNN"`, `"MissForest"`, `"ADMIN"`, `"Birnn"`, `"SpectroFM"` and
#'   `"RegImpute"`. The default uses all six. DreamAI must already be installed.
#' @param ntree,iter_SpectroFM,gamma_ADMIN Optional DreamAI tuning parameters
#'   for MissForest, SpectroFM and ADMIN, respectively.
#' @param by Grouping column or vector for nearest-neighbor, PCA, SVD, MinProb, missForest and DreamAI imputation.
#' @param k Number of neighbors for `sw_knn` and `fw_knn` (default 5), or DreamAI (default 10 when omitted).
#' @param q Lower quantile for `min_prob`.
#' @param tune.sigma Scale factor for the standard deviation in `min_prob`.
#' @param seed Random seed for automatic, nearest-neighbor, PCA, SVD, MinProb, missForest and DreamAI imputation.
#' @template step-route
#' @examples
#' step_impute(method = "half_sample_min")
#' step_impute(method = "min_prob", by = "group", q = 0.02, seed = 42)
#' @export
step_impute <- function(
  .upstream = NULL,
  ...,
  method = c(
    "auto",
    "zero",
    "sample_min",
    "half_sample_min",
    "sw_knn",
    "fw_knn",
    "bpca",
    "ppca",
    "svd",
    "min_prob",
    "miss_forest",
    "dreamai"
  ),
  by = NULL,
  k = 5,
  q = 0.01,
  tune.sigma = 1,
  seed = 123,
  dreamai_methods = NULL,
  ntree = NULL,
  iter_SpectroFM = NULL,
  gamma_ADMIN = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  method <- rlang::arg_match(method)
  allowed <- switch(
    method,
    auto = "seed",
    zero = ,
    sample_min = ,
    half_sample_min = character(),
    sw_knn = ,
    fw_knn = c("by", "k", "seed"),
    min_prob = c("by", "q", "tune.sigma", "seed"),
    dreamai = c(
      "by",
      "k",
      "seed",
      "dreamai_methods",
      "ntree",
      "iter_SpectroFM",
      "gamma_ADMIN"
    ),
    c("by", "seed")
  )
  args <- .method_options(
    method,
    match.call(),
    list(
      by = by,
      k = k,
      q = q,
      tune.sigma = tune.sigma,
      seed = seed,
      dreamai_methods = dreamai_methods,
      ntree = ntree,
      iter_SpectroFM = iter_SpectroFM,
      gamma_ADMIN = gamma_ADMIN
    ),
    allowed
  )
  if (method == "dreamai") {
    if (!is.null(dreamai_methods)) {
      args$method <- rlang::arg_match(
        dreamai_methods,
        c("KNN", "MissForest", "ADMIN", "Birnn", "SpectroFM", "RegImpute"),
        multiple = TRUE
      )
    }
    args$dreamai_methods <- NULL
    args <- Filter(Negate(is.null), args)
  }
  .clean_step(
    .upstream = .upstream,
    signature = .step_signature(match.call()),
    operation = .glyclean_method("impute", method),
    label = paste0("Impute missing abundances (", method, ")"),
    args = args,
    packages = switch(
      method,
      sw_knn = ,
      fw_knn = "impute",
      dreamai = c("DreamAI", "callr", "devtools", "impute")
    )
  )
}

#' Filter features by abundance or missingness
#'
#' Use [glyclean::auto_remove()] or select a `remove_*` function by its
#' suffix. Chain filters in the order in which their criteria should apply.
#'
#' @param method Filtering method. Use `"auto"` for a preset, `"rare"` for
#'   missingness, `"constant"` for invariant features, or `"low_var"`,
#'   `"low_cv"` and `"low_expr"` for variance, coefficient of variation
#'   and abundance thresholds.
#' @param group_col Grouping column for automatic filtering.
#' @param preset Removal preset for automatic filtering.
#' @param prop,n,min_n Missing proportion, missing count or minimum observed count for `rare`.
#' @param by,strict Group assignments and whether any group can trigger removal for manual filters.
#' @param var_cutoff Variance cutoff for `low_var`.
#' @param cv_cutoff Coefficient of variation cutoff for `low_cv`.
#' @param percentile Expression percentile for `low_expr`.
#' @template step-route
#' @examples
#' blueprint(
#'   step_remove(method = "rare", prop = 0.4) |>
#'   step_remove(method = "constant")
#' )
#' @export
step_remove <- function(
  .upstream = NULL,
  ...,
  method = c("auto", "rare", "constant", "low_var", "low_cv", "low_expr"),
  preset = "discovery",
  group_col = "group",
  prop = NULL,
  n = NULL,
  by = NULL,
  strict = FALSE,
  min_n = NULL,
  var_cutoff = 0,
  cv_cutoff = 0,
  percentile = 0.05
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  method <- rlang::arg_match(method)
  allowed <- switch(
    method,
    auto = c("group_col", "preset"),
    rare = c("prop", "n", "by", "strict", "min_n"),
    constant = c("by", "strict"),
    low_var = c("var_cutoff", "by", "strict"),
    low_cv = c("cv_cutoff", "by", "strict"),
    low_expr = c("percentile", "by", "strict")
  )
  args <- .method_options(
    method,
    match.call(),
    list(
      group_col = group_col,
      preset = preset,
      prop = prop,
      n = n,
      by = by,
      strict = strict,
      min_n = min_n,
      var_cutoff = var_cutoff,
      cv_cutoff = cv_cutoff,
      percentile = percentile
    ),
    allowed
  )
  .clean_step(
    .upstream = .upstream,
    signature = .step_signature(match.call()),
    operation = .glyclean_method("remove", method),
    label = paste0("Filter features (", method, ")"),
    args = args
  )
}

#' Convert zero abundances to missing values
#'
#' Apply [glyclean::zero_to_na()] to the active experiment before filtering
#' or imputing measurements encoded as zero.
#'
#' @template step-route
#' @examples
#' blueprint(
#'   step_zero_to_na() |>
#'   step_remove(method = "rare") |>
#'   step_impute(method = "min_prob")
#' )
#' @export
step_zero_to_na <- function(
  .upstream = NULL,
  ...
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .clean_step(
    .upstream = .upstream,
    signature = .step_signature(match.call()),
    operation = "zero_to_na",
    label = "Convert zeros to missing values"
  )
}

#' Aggregate abundances by glycan or glycopeptide identifier
#'
#' Apply [glyclean::aggregate()] to the active experiment. With
#' `to_level = NULL`, glyclean selects the level from the experiment type
#' and available structural annotations, as in its former `auto_aggregate()`.
#'
#' @inheritParams glyclean::aggregate
#' @template step-route
#' @examples
#' step_aggregate()
#' step_aggregate(to_level = "gf", f = mean, standardize_variable = FALSE)
#' @export
step_aggregate <- function(
  .upstream = NULL,
  ...,
  to_level = NULL,
  standardize_variable = TRUE,
  f = sum,
  seed = 123
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .clean_step(
    .upstream = .upstream,
    signature = .step_signature(match.call()),
    operation = "aggregate",
    label = "Aggregate abundances",
    args = list(
      to_level = to_level,
      standardize_variable = standardize_variable,
      f = f,
      seed = seed
    )
  )
}

#' Correct batch effects
#'
#' Apply [glyclean::auto_correct_batch_effect()] to correct batches when the
#' proportion of affected features exceeds its threshold. Select ComBat or
#' limma to apply [glyclean::correct_batch_effect()] directly.
#'
#' @param method Batch correction method, one of `"auto"`, `"combat"` or `"limma"`.
#' @param group_col,batch_col Group and batch columns for automatic correction.
#' @param prop_threshold Proportion of batch-associated features required for automatic correction.
#' @param batch,group Batch and group assignments for ComBat or limma.
#' @param check_confounding,confounding_threshold Whether to test for batch/group confounding and the threshold used by that test.
#' @template step-route
#' @examples
#' step_correct_batch_effect(method = "auto", batch_col = "plate", prop_threshold = 0.2)
#' step_correct_batch_effect(method = "limma", batch = "plate", group = "group")
#' @export
step_correct_batch_effect <- function(
  .upstream = NULL,
  ...,
  method = c("auto", "combat", "limma"),
  group_col = "group",
  batch_col = "batch",
  prop_threshold = 0.3,
  check_confounding = TRUE,
  confounding_threshold = 0.4,
  batch = "batch",
  group = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  method <- rlang::arg_match(method)
  allowed <- c(
    "check_confounding",
    "confounding_threshold",
    if (method == "auto") {
      c("group_col", "batch_col", "prop_threshold")
    } else {
      c("batch", "group")
    }
  )
  args <- .method_options(
    method,
    match.call(),
    list(
      group_col = group_col,
      batch_col = batch_col,
      prop_threshold = prop_threshold,
      check_confounding = check_confounding,
      confounding_threshold = confounding_threshold,
      batch = batch,
      group = group
    ),
    allowed
  )
  operation <- "auto_correct_batch_effect"
  if (method != "auto") {
    operation <- "correct_batch_effect"
    args$method <- method
  }
  .clean_step(
    .upstream = .upstream,
    signature = .step_signature(match.call()),
    operation = operation,
    label = paste0("Correct batch effects (", method, ")"),
    args = args,
    id = paste0("correct_batch_effect_", method)
  )
}

#' Test for batch effects in each feature
#'
#' Run [glyclean::detect_batch_effect()] on the active experiment and save
#' the feature identifiers (`.variable`) and ANOVA p-values (`p_value`) in
#' the `batch_effect` result table.
#'
#' @inheritParams glyclean::detect_batch_effect
#' @template step-route
#' @examples
#' step_detect_batch_effect(batch = "plate", group = "group")
#' @export
step_detect_batch_effect <- function(
  .upstream = NULL,
  ...,
  batch = "batch",
  group = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  step(
    .upstream = .upstream,
    id = "detect_batch_effect",
    connected = .exp_port(),
    label = "Detect batch effects",
    run = function(ctx) {
      exp <- ctx_get_data(ctx, "exp")
      p <- glyclean::detect_batch_effect(exp, batch = batch, group = group)
      ids <- names(p) %||% rownames(exp) %||% rep(NA_character_, length(p))
      tbl <- tibble::tibble(.variable = ids, p_value = unname(p))
      ctx_add_table(ctx, "batch_effect", tbl, "Batch effect ANOVA by feature.")
    },
    packages = "glyclean",
    signature = .step_signature(match.call())
  )
}

#' Log-transform abundances
#'
#' Apply [glyclean::transform_log()] to the active experiment. Glyclean
#' converts from the stored abundance scale and records the new scale.
#' For log-ratio coordinates use [step_coda()].
#'
#' @inheritParams glyclean::transform_log
#' @template step-route
#' @examples
#' step_transform_log(base = 10)
#' @export
step_transform_log <- function(
  .upstream = NULL,
  ...,
  base = 2
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .clean_step(
    .upstream = .upstream,
    signature = .step_signature(match.call()),
    operation = "transform_log",
    label = "Log-transform abundances",
    args = list(base = base)
  )
}

.glyclean_method <- function(family, method) {
  if (method == "auto") paste0("auto_", family) else paste0(family, "_", method)
}

# Resolve the optional package at execution time so blueprints can be
# constructed and inspected without loading glyclean.
.clean_step <- function(
  .upstream,
  signature,
  operation,
  label,
  args = list(),
  id = operation,
  packages = character()
) {
  force(args)
  step(
    .upstream = .upstream,
    id = id,
    connected = .exp_port("exp"),
    label = label,
    run = function(ctx) {
      if (!operation %in% getNamespaceExports("glyclean")) {
        cli::cli_abort(
          "This step requires a version of {.pkg glyclean} that exports {.fn {operation}}."
        )
      }
      fun <- getExportedValue("glyclean", operation)
      result <- rlang::exec(fun, ctx_get_data(ctx, "exp"), !!!args)
      .store_preprocessed_exp(ctx, result)
    },
    packages = c("glyclean", packages),
    signature = signature
  )
}

.store_preprocessed_exp <- function(ctx, exp) {
  if (is.null(ctx$data$raw_exp)) {
    ctx <- ctx_add_data(ctx, "raw_exp", ctx_get_data(ctx, "exp"))
  }
  ctx_add_data(ctx, "exp", exp)
}

#' Compositional data transformation
#'
#' Analyze the experiment supplied by the upstream step.
#'
#' @inheritParams glyclean::auto_coda
#' @param method Use `"auto"` (default) for [glyclean::auto_coda()], `"clr"`
#'   for [glyclean::transform_clr()], or `"alr"` for [glyclean::transform_alr()].
#'   Automatic selection uses site-wise CLR for glycoproteomics. For other
#'   experiments, it uses CLR for up to 50 features and attempts ALR above 50.
#'   The ALR method falls back to CLR if no suitable reference is available.
#'   Glycoproteomics supports `"auto"` and `"clr"`.
#' @template step-route
#' @examples
#' blueprint(
#'   step_coda(by = "group", gamma = 0) |>
#'   fork(step_pca(), step_dea_limma())
#' )
#' step_coda(method = "clr", gamma = 0)
#' blueprint(
#'   step_quantify_branch_motifs() |>
#'   step_coda() |>
#'   step_dea_limma()
#' )
#' @export
step_coda <- function(
  .upstream = NULL,
  ...,
  method = "auto",
  by = NULL,
  gamma = 0.1,
  group_scales = NULL,
  seed = 123
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  signature <- .step_signature(match.call())
  method <- rlang::arg_match(method, c("auto", "clr", "alr"))
  backup <- "pre_coda_exp"
  args <- list(by = by, gamma = gamma, group_scales = group_scales, seed = seed)

  step(
    .upstream = .upstream,
    id = "coda",
    connected = .exp_port("exp"),
    label = "Compositional data transformation",
    run = function(ctx) {
      exp <- ctx$data$exp
      transform <- switch(
        method,
        auto = glyclean::auto_coda,
        clr = glyclean::transform_clr,
        alr = glyclean::transform_alr
      )
      transformed <- rlang::exec(transform, exp, !!!args)
      ctx <- ctx_add_data(ctx, backup, exp)
      ctx_add_data(ctx, "exp", transformed)
    },
    report = function(x) {
      paste0(
        "The `",
        "the input experiment",
        "` experiment was transformed to log2-ratio coordinates."
      )
    },
    packages = "glyclean",
    signature = signature
  )
}

#' Filter experiment variables by row annotations
#'
#' Keep variables (assay rows) whose annotations satisfy a condition. All
#' samples are retained. Inspect `names(SummarizedExperiment::rowData(exp))`
#' for annotation names. Use `.variable` to match the IDs in `rownames(exp)`.
#'
#' @param .upstream The preceding blueprint step. When this filter starts a
#'   route or a branch, write `NULL` before the first condition. After `|>`,
#'   start with the condition because the pipe supplies the preceding step.
#'   Supply the experiment to [forge_analysis()] when running the blueprint.
#' @param ... Logical conditions evaluated on the incoming annotations when
#'   the blueprint runs. Write column names without quotes and quote text
#'   values. Use `==` for one value, `%in%` for any of several values, and
#'   `!is.na(column)` to keep nonmissing values. Comma-separated conditions
#'   must all be true. A result of `FALSE` or `NA` drops that entry.
#' @param .drop_levels By default (`FALSE`), factor annotations keep their
#'   levels. Set to `TRUE` to drop unused levels of factors referenced in the
#'   conditions. The remaining levels keep their original order.
#' @returns A `glysmith_step` or a route connected to its upstream. When run,
#'   the step passes the filtered experiment to the next step and saves the
#'   incoming experiment as the node's `full_exp` output.
#' @seealso [step_filter_col()], [glyexp::filter_row()]
#' @examples
#' exp <- glyexp::real_experiment2
#' ids <- head(rownames(exp), 5)
#' # Among those five IDs, keep variables with a recorded structure.
#' bp <- blueprint(step_filter_row(NULL, .variable %in% ids, !is.na(glycan_structure)))
#' selected <- cast_exp(forge_analysis(exp, bp))
#' rownames(selected)
#' @export
step_filter_row <- function(.upstream = NULL, ..., .drop_levels = FALSE) {
  .check_step_upstream(.upstream, sys.call())
  .filter_step(
    .upstream,
    "filter_row",
    "Filter variables",
    glyexp::filter_row,
    rlang::enquos(...),
    .drop_levels,
    match.call()
  )
}

#' Filter experiment samples by column annotations
#'
#' Keep samples (assay columns) whose annotations satisfy a condition. All
#' variables are retained. Inspect `names(SummarizedExperiment::colData(exp))`
#' for annotation names. Use `.sample` to match the IDs in `colnames(exp)`.
#'
#' @inheritParams step_filter_row
#' @inherit step_filter_row return
#' @seealso [step_filter_row()], [glyexp::filter_col()]
#' @examples
#' exp <- glyexp::real_experiment2
#' table(exp$group)
#' # Start a route with samples from either H or C.
#' bp <- blueprint(step_filter_col(NULL, group %in% c("H", "C"), .drop_levels = TRUE))
#' selected <- cast_exp(forge_analysis(exp, bp))
#' table(selected$group)
#'
#' # After a row filter, the pipe supplies the first argument.
#' blueprint(
#'   step_filter_row(NULL, !is.na(glycan_structure)) |>
#'     step_filter_col(group == "H")
#' )
#' @export
step_filter_col <- function(.upstream = NULL, ..., .drop_levels = FALSE) {
  .check_step_upstream(.upstream, sys.call())
  .filter_step(
    .upstream,
    "filter_col",
    "Filter samples",
    glyexp::filter_col,
    rlang::enquos(...),
    .drop_levels,
    match.call()
  )
}

.filter_step <- function(
  upstream,
  id,
  label,
  filter,
  predicates,
  drop_levels,
  call
) {
  # Freeze the quosures at construction, including injected values.
  force(predicates)
  step(
    .upstream = upstream,
    id = id,
    label = label,
    connected = .exp_port("exp"),
    run = function(ctx) {
      exp <- ctx_get_data(ctx, "exp")
      filtered <- filter(exp, !!!predicates, .drop_levels = drop_levels)
      ctx <- ctx_add_data(ctx, "full_exp", exp)
      ctx_add_data(ctx, "exp", filtered)
    },
    signature = .step_signature(
      call,
      explicit_inlet = is.null(upstream) && length(predicates) > 0L
    )
  )
}

# Saved version-4 blueprints can still refer to these two subset_groups helpers.
#' Check whether group subsetting should run
#'
#' @param ctx Analysis context.
#' @param groups Group names to keep.
#'
#' @returns A list with `check` and `reason`.
#' @noRd
.condition_subset_groups <- function(ctx, groups) {
  if (is.null(groups)) {
    return(list(check = FALSE, reason = "group subset is not provided"))
  }
  list(check = TRUE, reason = NULL)
}

#' Run group subsetting
#'
#' @param ctx Analysis context.
#' @param groups Group names to keep.
#'
#' @returns Updated analysis context.
#' @noRd
.run_subset_groups <- function(ctx, groups) {
  exp <- ctx_get_data(ctx, "exp")
  sample_info <- .get_sample_info(exp)
  available <- unique(as.character(sample_info[["group"]]))
  missing <- setdiff(groups, available)
  if (length(missing) > 0) {
    missing_txt <- paste(missing, collapse = ", ")
    cli::cli_abort("Group(s) not found in experiment: {missing_txt}.")
  }

  full_exp <- exp
  exp <- .filter_groups(exp, groups)

  ctx <- ctx_add_data(ctx, "exp", exp)
  ctx_add_data(ctx, "full_exp", full_exp)
}

#' Read a protein expression matrix
#'
#' @param path Path to a `.csv`, `.tsv`, or `.rds` protein expression matrix.
#'
#' @returns A numeric matrix with protein accessions as row names.
#' @noRd
.read_pro_expr_mat <- function(path) {
  checkmate::assert_character(path, len = 1)
  if (!fs::file_exists(path)) {
    cli::cli_abort("Protein expression matrix file not found: {.val {path}}.")
  }

  ext <- stringr::str_to_lower(fs::path_ext(path))
  if (ext %in% c("csv", "tsv")) {
    reader <- if (ext == "csv") readr::read_csv else readr::read_tsv
    tbl <- reader(path, show_col_types = FALSE)
    if (ncol(tbl) < 2) {
      cli::cli_abort(
        "Protein expression file must have at least two columns (protein + samples)."
      )
    }
    protein <- tbl[[1]]
    if (any(is.na(protein) | !nzchar(protein))) {
      cli::cli_abort(
        "Protein accessions in the first column must be non-empty."
      )
    }
    if (anyDuplicated(protein) > 0) {
      cli::cli_abort("Protein accessions in the first column must be unique.")
    }
    tbl <- tbl[, -1, drop = FALSE]
    mat <- as.matrix(tbl)
    rownames(mat) <- protein
    return(mat)
  }

  if (ext == "rds") {
    obj <- readRDS(path)
    if (is.data.frame(obj)) {
      if (
        is.null(rownames(obj)) ||
          any(is.na(rownames(obj)) | !nzchar(rownames(obj)))
      ) {
        cli::cli_abort(
          "RDS data.frame must have non-empty row names (protein accessions)."
        )
      }
      obj <- as.matrix(obj)
    }
    if (!is.matrix(obj)) {
      cli::cli_abort(
        "RDS file must contain a matrix or data.frame with row names."
      )
    }
    if (
      is.null(rownames(obj)) ||
        any(is.na(rownames(obj)) | !nzchar(rownames(obj)))
    ) {
      cli::cli_abort("Protein accessions in row names must be non-empty.")
    }
    if (anyDuplicated(rownames(obj)) > 0) {
      cli::cli_abort("Protein accessions in row names must be unique.")
    }
    return(obj)
  }

  cli::cli_abort(
    "Unsupported protein expression file extension: {.val {ext}}. Use .csv, .tsv, or .rds."
  )
}

#' Step: Adjust Protein Abundance
#'
#' @description
#' Adjust glycoform quantification values by correcting for protein abundance
#' utilizing `glyclean::adjust_protein()`.
#' Usually this step should be run after `step_preprocess()`.
#'
#' This step requires `exp` (experiment data).
#'
#' @details
#' Data required:
#' - `exp`: The experiment to adjust
#'
#' Data generated:
#' - `unadj_exp`: The original experiment (previous `exp`, saved for reference)
#'
#' This step is special in that it silently overwrites the `exp` data with the adjusted experiment.
#' This ensures that no matter if adjustment is performed or not,
#' the "active" experiment is always under the key `exp`.
#' The previous `exp` is saved as `unadj_exp` for reference.
#'
#' @param pro_expr_path Path to the protein expression matrix file.
#'   If `NULL`, this step will be skipped.
#'   Can be:
#'   - A CSV/TSV file with the first column as protein accessions and remaining columns as sample names.
#'   - An RDS file with a matrix or data.frame with row names as protein accessions and columns as sample names.
#' @param pro_scale Representation of the protein matrix: `"raw"` (default),
#'   `"log"` (natural logarithm), `"log2"`, or `"log10"`. This is independent
#'   of the experiment scale. Supply the scale actually stored in the file;
#'   no scale is inferred. Ordinary logarithms are supported, not log(x + 1).
#'   The adjusted experiment retains its original scale. `"logx"` and unknown
#'   scales are rejected because they cannot be decoded unambiguously.
#' @inheritParams glyclean::adjust_protein
#'
#' @template step-route
#' @examples
#' fake_pro_expr_mat <- matrix(rnorm(100), nrow = 10, ncol = 10)
#' rownames(fake_pro_expr_mat) <- paste0("P", seq_len(10))
#' colnames(fake_pro_expr_mat) <- paste0("S", seq_len(10))
#' fake_pro_expr_path <- tempfile(fileext = ".rds")
#' saveRDS(fake_pro_expr_mat, fake_pro_expr_path)
#' step_adjust_protein(pro_expr_path = fake_pro_expr_path)
#'
#' @seealso [glyclean::adjust_protein()]
#' @export
step_adjust_protein <- function(
  .upstream = NULL,
  ...,
  pro_expr_path = NULL,
  method = "ratio",
  pro_scale = "raw"
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  if (!is.null(pro_expr_path)) {
    checkmate::assert_file_exists(
      pro_expr_path,
      access = "r",
      extension = c("csv", "tsv", "rds")
    )
  }
  checkmate::assert_choice(method, c("ratio", "reg"))
  checkmate::assert_choice(pro_scale, c("raw", "log", "log2", "log10"))
  signature <- .step_signature(match.call())

  step(
    .upstream = .upstream,
    id = "adjust_protein",
    connected = .exp_port("exp"),
    label = "Protein adjustment",
    condition = function(ctx) {
      .condition_adjust_protein(ctx, pro_expr_path = pro_expr_path)
    },
    run = function(ctx) {
      .run_adjust_protein(
        ctx,
        pro_expr_path = pro_expr_path,
        method = method,
        pro_scale = pro_scale
      )
    },
    report = function(x) {
      .report_adjust_protein(x)
    },
    packages = "glyclean",
    signature = signature
  )
}

#' Check whether protein adjustment should run
#'
#' @param ctx Analysis context.
#' @param pro_expr_path Path to the protein expression matrix file.
#'
#' @returns A list with `check` and `reason`.
#' @noRd
.condition_adjust_protein <- function(ctx, pro_expr_path) {
  if (is.null(pro_expr_path)) {
    return(list(
      check = FALSE,
      reason = "protein expression path is not provided"
    ))
  }
  if (.get_exp_type(ctx_get_data(ctx, "exp")) != "glycoproteomics") {
    return(list(
      check = FALSE,
      reason = "input is not a glycoproteomics experiment"
    ))
  }
  list(check = TRUE, reason = NULL)
}

#' Run protein abundance adjustment
#'
#' @param ctx Analysis context.
#' @inheritParams step_adjust_protein
#'
#' @returns Updated analysis context.
#' @noRd
.run_adjust_protein <- function(ctx, pro_expr_path, method, pro_scale = "raw") {
  exp <- ctx_get_data(ctx, "exp")
  pro_expr_mat <- .read_pro_expr_mat(pro_expr_path)
  adj_exp <- glyclean::adjust_protein(
    exp,
    pro_expr_mat,
    method = method,
    pro_scale = pro_scale
  )
  ctx <- ctx_add_data(ctx, "exp", adj_exp)
  ctx_add_data(ctx, "unadj_exp", exp)
}

#' Report protein abundance adjustment results
#'
#' @param x Analysis context after protein adjustment.
#'
#' @returns A summary string for the report.
#' @noRd
.report_adjust_protein <- function(x) {
  logs <- x$meta$logs$adjust_protein %||% list()
  msg_lines <- logs$message %||% character(0)
  if (length(msg_lines) == 0) {
    msg_lines <- logs$output %||% character(0)
  }
  base <- "Protein-adjusted glycoform quantification was performed."
  if (length(msg_lines) == 0) {
    return(base)
  }
  paste(c(base, msg_lines), collapse = "\n")
}

#' Step: Identification Overview
#'
#' @description
#' Summarize the experiment using `glyexp::summarize_experiment()`.
#' This is usually the first step, BEFORE `step_preprocess()`.
#' Very light-weight to run, so always include it.
#'
#' This step requires `exp` (experiment data).
#'
#' @details
#' Data required:
#' - `exp`: The experiment to summarize
#'
#' Tables generated:
#' - `summary`: A table containing the identification overview of the experiment
#'
#' @inheritParams glyexp::summarize_experiment
#'
#' @template step-route
#' @examples
#' step_ident_overview()
#' @seealso [glyexp::summarize_experiment()]
#' @export
step_ident_overview <- function(
  .upstream = NULL,
  ...,
  count_struct = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  signature <- .step_signature(match.call())
  step(
    .upstream = .upstream,
    id = "ident_overview",
    connected = .exp_port(),
    label = "Identification overview",
    run = function(ctx) {
      .run_ident_overview(ctx, count_struct = count_struct)
    },
    report = function(x) {
      .report_ident_overview(x)
    },
    signature = signature
  )
}

#' Run identification overview
#'
#' @param ctx Analysis context.
#' @inheritParams step_ident_overview
#'
#' @returns Updated analysis context.
#' @noRd
.run_ident_overview <- function(ctx, count_struct) {
  exp <- ctx_get_data(ctx, "exp")
  tbl <- glyexp::summarize_experiment(exp, count_struct = count_struct)
  ctx_add_table(
    ctx,
    "summary",
    tbl,
    "Identification overview of the experiment."
  )
}

#' Report identification overview results
#'
#' @param x Analysis context after identification overview.
#'
#' @returns A summary string for the report.
#' @noRd
.report_ident_overview <- function(x) {
  tbl <- x$tables[["summary"]]
  total_tbl <- dplyr::filter(tbl, stringr::str_starts(.data$item, "total_"))
  total_parts <- paste0(
    total_tbl$n,
    " ",
    stringr::str_remove(total_tbl$item, "total_"),
    "s"
  )
  sample_tbl <- dplyr::filter(
    tbl,
    stringr::str_ends(.data$item, "_per_sample")
  )
  sample_parts <- paste0(
    sample_tbl$n,
    " ",
    stringr::str_remove(sample_tbl$item, "_per_sample"),
    "s"
  )
  glue::glue(
    "In total, there are {paste(total_parts, collapse = ', ')}. On average, there are {paste(sample_parts, collapse = ', ')} per sample."
  )
}
