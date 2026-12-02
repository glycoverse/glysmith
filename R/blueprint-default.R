#' Default group-comparison blueprint
#'
#' Preprocess the input once, then run limma and PCA on separate branches.
#' The limma branch produces a volcano plot and a heatmap of features retained
#' by significance filtering. Limma chooses its default contrasts from the
#' observed groups. Enrichment and derived trait analysis are opt-in.
#'
#' @param preprocess Whether to include [step_preprocess()].
#' @param enrich Whether to include the enrichment steps,
#'   i.e. [step_sig_enrich_go()], [step_sig_enrich_kegg()], and [step_sig_enrich_reactome()].
#' @param traits Whether to include the derived trait analysis steps,
#'   including [step_derive_traits()] and [step_dea_limma()].
#'
#' @returns A `glysmith_blueprint` object.
#' @examples
#' blueprint_default()
#' @export
blueprint_default <- function(
  preprocess = TRUE,
  enrich = FALSE,
  traits = FALSE
) {
  consumers <- list(
    step_volcano(),
    step_filter_sig_vars() |> step_heatmap()
  )
  if (enrich) {
    consumers <- c(
      consumers,
      list(
        step_sig_enrich_go(),
        step_sig_enrich_kegg(),
        step_sig_enrich_reactome()
      )
    )
  }
  routes <- list(
    abundances = step_dea_limma() |> fork(!!!consumers),
    scores = step_pca()
  )
  if (traits) {
    routes$traits <-
      step_derive_traits() |>
      step_dea_limma(p_adj_method = "BH") |>
      step_filter_sig_vars() |>
      step_heatmap()
  }
  if (!preprocess) {
    return(blueprint(!!!routes))
  }
  blueprint(step_preprocess() |> fork(!!!routes))
}
