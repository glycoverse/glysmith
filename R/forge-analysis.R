#' Perform the Whole Analysis Pipeline
#'
#' This function performs a comprehensive analysis for group comparison.
#'
#' @param exp A [glyexp::GlycomicSE()] or [glyexp::GlycoproteomicSE()] object.
#'   Pass `NULL` or omit this argument when every entry route starts with a
#'   read step such as [step_read_data()] or [step_read_pglyco3()].
#' @param blueprint A `glysmith_blueprint` object. Default is [blueprint_default()].
#' @param group_col Column name of group information in the sample information.
#'   Supply this column in the sample annotations of each input experiment,
#'   including experiments created by read steps. Default is "group".
#'
#' @returns A `glysmith_result` object, with the following components:
#'   - `exp`: the input experiment for multiple entry routes. A single route returns its last main-route experiment, or NULL if its producer did not succeed.
#'   - `data`: main outputs and auxiliary objects. Node IDs
#'     identify main outputs and prefix auxiliary object, plot and table names.
#'   - `plots`: a named list of ggplot objects.
#'   - `tables`: a named list of tibbles.
#'   - `meta`: a named list of metadata, containing:
#'     - `explanation`: a named character vector or list of explanations for each plot and table,
#'        with keys like `tables$node_1__summary`.
#'     - `steps`: a character vector of the steps of the analysis.
#'     - `nodes`: each step's producer, route, status and reason.
#'     - `logs`: the messages and outputs from each step.
#'   - `blueprint`: the blueprint used for the analysis.
#'
#' @examples
#' \dontrun{
#' exp <- glyexp::real_experiment2
#' result <- forge_analysis(exp)
#' print(result)
#' }
#'
#' @export
forge_analysis <- function(
  exp = NULL,
  blueprint = blueprint_default(),
  group_col = "group"
) {
  .assert_blueprint(blueprint)
  checkmate::assert_string(group_col)
  legacy <- inherits(exp, "glyexp_experiment")
  if (!is.null(exp)) {
    exp <- .prepare_input_exp(exp, group_col)
  }

  ctx <- new_ctx(exp, group_col)
  ctx <- run_blueprint(blueprint, ctx)

  ctx$data <- purrr::map(
    ctx$data,
    .restore_data_container,
    legacy = legacy
  )
  exp <- ctx_get_data(ctx, "exp")
  glysmith_result(
    exp = exp,
    data = ctx$data,
    plots = ctx$plots,
    tables = ctx$tables,
    meta = ctx$meta,
    blueprint = blueprint
  )
}

.prepare_input_exp <- function(exp, group_col) {
  .assert_data_container(exp)
  exp <- .as_glyco_se(exp)
  samples <- SummarizedExperiment::colData(exp)
  if (!group_col %in% colnames(samples)) {
    cli::cli_abort(
      "Column name '{group_col}' is not found in the sample information."
    )
  }
  samples[["group"]] <- droplevels(as.factor(samples[[group_col]]))
  SummarizedExperiment::colData(exp) <- samples
  exp
}
