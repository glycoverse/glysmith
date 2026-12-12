#' Perform the Whole Analysis Pipeline
#'
#' This function performs a comprehensive analysis for group comparison.
#'
#' @param exp A [glyexp::GlycomicSE()] or [glyexp::GlycoproteomicSE()] object.
#' @param blueprint A `glysmith_blueprint` object. Default is [blueprint_default()].
#' @param group_col Column name of group information in the sample information.
#'   Used for various analyses. Default is "group".
#' @param on_progress Optional function called synchronously with one named
#'   list per progress event. Each event contains the node `id`, its one-based
#'   `index` in the execution plan, the `total` number of nodes, and the same
#'   `step`, `label`, `parent`, `route`, `status` and `reason` fields as
#'   `meta$nodes[[id]]`. A `"running"` event precedes evaluation, including
#'   condition checks. Each node has one final event with status `"success"`,
#'   `"failed"`, `"skipped"` or `"blocked"`. Blocked nodes emit only the
#'   final event. Retries occur within a single pair of events. The callback's
#'   return value is ignored. Callback errors stop the analysis.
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
#' bp <- blueprint(subset = step_filter_col(NULL, group %in% c("H", "C")))
#' result <- forge_analysis(
#'   glyexp::real_experiment2,
#'   bp,
#'   on_progress = function(event) message(event$id, " ", event$status)
#' )
#'
#' \dontrun{
#' exp <- glyexp::real_experiment2
#' result <- forge_analysis(exp)
#' print(result)
#' }
#'
#' @export
forge_analysis <- function(
  exp,
  blueprint = blueprint_default(),
  group_col = "group",
  on_progress = NULL
) {
  .assert_blueprint(blueprint)
  .assert_data_container(exp)
  checkmate::assert_string(group_col)
  checkmate::assert_function(on_progress, null.ok = TRUE)
  sample_info <- .get_sample_info(exp)
  if (!group_col %in% colnames(sample_info)) {
    cli::cli_abort(
      "Column name '{group_col}' is not found in the sample information."
    )
  }
  sample_info[["group"]] <- droplevels(as.factor(sample_info[[
    group_col
  ]]))
  exp <- .set_sample_info(exp, sample_info)

  ctx <- new_ctx(exp, group_col)
  ctx <- run_blueprint(blueprint, ctx, on_progress = on_progress)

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
