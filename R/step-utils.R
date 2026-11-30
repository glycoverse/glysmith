#' Check whether an experiment has glycan structures
#'
#' @param exp A glyco `SummarizedExperiment` object.
#'
#' @returns `TRUE` if variable information has a `glycan_structure` column.
#' @noRd
.has_glycan_structure <- function(exp) {
  "glycan_structure" %in% colnames(.get_var_info(exp))
}

# Fold-change consumers must use the scale of the fitted result. The active
# experiment may have been transformed since the model was fitted.
.dea_uses_logx <- function(res) {
  identical(res$preprocessing$input_scale %||% res$meta_data$scale, "logx")
}

.check_step_upstream <- function(.upstream, call) {
  keys <- rlang::names2(as.list(call))[-1L]
  if (any(nzchar(keys) & keys != ".upstream" & startsWith(".upstream", keys))) {
    cli::cli_abort("Use the full argument name {.arg .upstream}.", call = call)
  }
  if (!is.null(.upstream) && !.connected_route(.upstream)) {
    cli::cli_abort(
      c(
        "The first positional argument must be an upstream route.",
        "i" = "Supply analysis options by their exact names."
      ),
      call = call
    )
  }
}

# Select only explicitly supplied options. A named NULL can override a
# non-NULL backend default, whereas an omitted option uses that default.
.method_options <- function(method, call, options, allowed) {
  supplied <- intersect(names(call), names(options))
  invalid <- setdiff(supplied, allowed)
  if (length(invalid)) {
    cli::cli_abort(
      "{.arg {invalid}} cannot be used with method {.val {method}}.",
      call = call
    )
  }
  options[supplied]
}
