#' Over-representation analysis with GO
#'
#' Select proteins by adjusted p-value and log2 fold change.
#' This is a shortcut for [step_enrich()] with `method = "ora"` and
#' `database = "GO"`. Connect it to a two-group protein-annotated fit.
#' It writes the `go` table and optionally a plot with the same key.
#'
#' @template step-route
#' @inheritParams step_enrich
#' @examples
#' blueprint(step_dea_limma() |> step_sig_enrich_go())
#' step_sig_enrich_go(scope = "glycan_trait", by = "trait")
#' @export
step_sig_enrich_go <- function(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  universe = "all",
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  dea_p_cutoff = 0.05,
  dea_log2fc_cutoff = c(-1, 1),
  orgdb = "org.Hs.eg.db",
  ont = "MF",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  q_cutoff = 0.2,
  min_gs_size = 10,
  max_gs_size = 500
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enrichment_step(
    .upstream,
    "sig_enrich_go",
    .step_signature(match.call()),
    "ora",
    "GO",
    scope,
    by,
    plot_type,
    plot_width,
    plot_height,
    universe,
    list(
      dea_p_cutoff = dea_p_cutoff,
      dea_log2fc_cutoff = dea_log2fc_cutoff,
      orgdb = orgdb,
      ont = ont,
      p_adj_method = p_adj_method,
      p_cutoff = p_cutoff,
      q_cutoff = q_cutoff,
      min_gs_size = min_gs_size,
      max_gs_size = max_gs_size
    )
  )
}

#' Over-representation analysis with KEGG
#'
#' Select proteins by adjusted p-value and log2 fold change.
#' This is a shortcut for [step_enrich()] with `method = "ora"` and
#' `database = "KEGG"`. Connect it to a two-group protein-annotated fit.
#' It writes the `kegg` table and optionally a plot with the same key.
#'
#' @template step-route
#' @inheritParams step_enrich
#' @examples
#' blueprint(step_dea_limma() |> step_sig_enrich_kegg())
#' step_sig_enrich_kegg(scope = "glycan_trait", by = "trait")
#' @export
step_sig_enrich_kegg <- function(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  universe = "all",
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  dea_p_cutoff = 0.05,
  dea_log2fc_cutoff = c(-1, 1),
  organism = "hsa",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  q_cutoff = 0.2,
  min_gs_size = 10,
  max_gs_size = 500
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enrichment_step(
    .upstream,
    "sig_enrich_kegg",
    .step_signature(match.call()),
    "ora",
    "KEGG",
    scope,
    by,
    plot_type,
    plot_width,
    plot_height,
    universe,
    list(
      dea_p_cutoff = dea_p_cutoff,
      dea_log2fc_cutoff = dea_log2fc_cutoff,
      organism = organism,
      p_adj_method = p_adj_method,
      p_cutoff = p_cutoff,
      q_cutoff = q_cutoff,
      min_gs_size = min_gs_size,
      max_gs_size = max_gs_size
    )
  )
}

#' Over-representation analysis with Reactome
#'
#' Select proteins by adjusted p-value and log2 fold change.
#' This is a shortcut for [step_enrich()] with `method = "ora"` and
#' `database = "Reactome"`. Connect it to a two-group protein-annotated fit.
#' It writes the `reactome` table and optionally a plot with the same key.
#'
#' @template step-route
#' @inheritParams step_enrich
#' @examples
#' blueprint(step_dea_limma() |> step_sig_enrich_reactome())
#' step_sig_enrich_reactome(scope = "glycan_trait", by = "trait")
#' @export
step_sig_enrich_reactome <- function(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  universe = "all",
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  dea_p_cutoff = 0.05,
  dea_log2fc_cutoff = c(-1, 1),
  organism = "human",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  q_cutoff = 0.2,
  min_gs_size = 10,
  max_gs_size = 500
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enrichment_step(
    .upstream,
    "sig_enrich_reactome",
    .step_signature(match.call()),
    "ora",
    "Reactome",
    scope,
    by,
    plot_type,
    plot_width,
    plot_height,
    universe,
    list(
      dea_p_cutoff = dea_p_cutoff,
      dea_log2fc_cutoff = dea_log2fc_cutoff,
      organism = organism,
      p_adj_method = p_adj_method,
      p_cutoff = p_cutoff,
      q_cutoff = q_cutoff,
      min_gs_size = min_gs_size,
      max_gs_size = max_gs_size
    )
  )
}

#' Over-representation analysis with NCG
#'
#' Select proteins by adjusted p-value and log2 fold change.
#' This is a shortcut for [step_enrich()] with `method = "ora"` and
#' `database = "NCG"`. Connect it to a two-group protein-annotated fit.
#' It writes the `ncg` table and optionally a plot with the same key.
#'
#' @template step-route
#' @inheritParams step_enrich
#' @examples
#' blueprint(step_dea_limma() |> step_sig_enrich_ncg())
#' step_sig_enrich_ncg(scope = "glycan_trait", by = "trait")
#' @export
step_sig_enrich_ncg <- function(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  universe = "all",
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  dea_p_cutoff = 0.05,
  dea_log2fc_cutoff = c(-1, 1),
  orgdb = "org.Hs.eg.db",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  q_cutoff = 0.2,
  min_gs_size = 10,
  max_gs_size = 500
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enrichment_step(
    .upstream,
    "sig_enrich_ncg",
    .step_signature(match.call()),
    "ora",
    "NCG",
    scope,
    by,
    plot_type,
    plot_width,
    plot_height,
    universe,
    list(
      dea_p_cutoff = dea_p_cutoff,
      dea_log2fc_cutoff = dea_log2fc_cutoff,
      orgdb = orgdb,
      p_adj_method = p_adj_method,
      p_cutoff = p_cutoff,
      q_cutoff = q_cutoff,
      min_gs_size = min_gs_size,
      max_gs_size = max_gs_size
    )
  )
}

#' Over-representation analysis with WikiPathways
#'
#' Select proteins by adjusted p-value and log2 fold change.
#' This is a shortcut for [step_enrich()] with `method = "ora"` and
#' `database = "WikiPathways"`. Connect it to a two-group protein-annotated fit.
#' It writes the `wp` table and optionally a plot with the same key.
#'
#' @template step-route
#' @inheritParams step_enrich
#' @examples
#' blueprint(step_dea_limma() |> step_sig_enrich_wp())
#' step_sig_enrich_wp(scope = "glycan_trait", by = "trait")
#' @export
step_sig_enrich_wp <- function(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  universe = "all",
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  dea_p_cutoff = 0.05,
  dea_log2fc_cutoff = c(-1, 1),
  organism = "Homo sapiens",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  q_cutoff = 0.2,
  min_gs_size = 10,
  max_gs_size = 500
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enrichment_step(
    .upstream,
    "sig_enrich_wp",
    .step_signature(match.call()),
    "ora",
    "WikiPathways",
    scope,
    by,
    plot_type,
    plot_width,
    plot_height,
    universe,
    list(
      dea_p_cutoff = dea_p_cutoff,
      dea_log2fc_cutoff = dea_log2fc_cutoff,
      organism = organism,
      p_adj_method = p_adj_method,
      p_cutoff = p_cutoff,
      q_cutoff = q_cutoff,
      min_gs_size = min_gs_size,
      max_gs_size = max_gs_size
    )
  )
}

#' Over-representation analysis with DO
#'
#' Select proteins by adjusted p-value and log2 fold change.
#' This is a shortcut for [step_enrich()] with `method = "ora"` and
#' `database = "DO"`. Connect it to a two-group protein-annotated fit.
#' It writes the `do` table and optionally a plot with the same key.
#'
#' @template step-route
#' @inheritParams step_enrich
#' @examples
#' blueprint(step_dea_limma() |> step_sig_enrich_do())
#' step_sig_enrich_do(scope = "glycan_trait", by = "trait")
#' @export
step_sig_enrich_do <- function(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  universe = "all",
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  dea_p_cutoff = 0.05,
  dea_log2fc_cutoff = c(-1, 1),
  ont = "HDO",
  organism = "hsa",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  q_cutoff = 0.2,
  min_gs_size = 10,
  max_gs_size = 500
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enrichment_step(
    .upstream,
    "sig_enrich_do",
    .step_signature(match.call()),
    "ora",
    "DO",
    scope,
    by,
    plot_type,
    plot_width,
    plot_height,
    universe,
    list(
      dea_p_cutoff = dea_p_cutoff,
      dea_log2fc_cutoff = dea_log2fc_cutoff,
      ont = ont,
      organism = organism,
      p_adj_method = p_adj_method,
      p_cutoff = p_cutoff,
      q_cutoff = q_cutoff,
      min_gs_size = min_gs_size,
      max_gs_size = max_gs_size
    )
  )
}
