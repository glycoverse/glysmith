#' Gene set enrichment analysis with GO
#'
#' Rank the complete set of tested proteins before enrichment.
#' This is a shortcut for [step_enrich()] with `method = "gsea"` and
#' `database = "GO"`. Connect it to a two-group protein-annotated fit.
#' It writes the `gsea_go` table and optionally a plot with the same key.
#'
#' @template step-route
#' @inheritParams step_enrich
#' @examples
#' blueprint(step_dea_limma() |> step_gsea_go())
#' step_gsea_go(scope = "glycan_trait", by = "trait")
#' @export
step_gsea_go <- function(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  rank_by = "signed_log10p",
  aggr = "median",
  orgdb = "org.Hs.eg.db",
  ont = "MF",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  min_gs_size = 10,
  max_gs_size = 500,
  exponent = 1,
  eps = 1e-10,
  seed = FALSE
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enrichment_step(
    .upstream,
    "gsea_go",
    .step_signature(match.call()),
    "gsea",
    "GO",
    scope,
    by,
    plot_type,
    plot_width,
    plot_height,
    "all",
    list(
      rank_by = rank_by,
      aggr = aggr,
      orgdb = orgdb,
      ont = ont,
      p_adj_method = p_adj_method,
      p_cutoff = p_cutoff,
      min_gs_size = min_gs_size,
      max_gs_size = max_gs_size,
      exponent = exponent,
      eps = eps,
      seed = seed
    )
  )
}

#' Gene set enrichment analysis with KEGG
#'
#' Rank the complete set of tested proteins before enrichment.
#' This is a shortcut for [step_enrich()] with `method = "gsea"` and
#' `database = "KEGG"`. Connect it to a two-group protein-annotated fit.
#' It writes the `gsea_kegg` table and optionally a plot with the same key.
#'
#' @template step-route
#' @inheritParams step_enrich
#' @examples
#' blueprint(step_dea_limma() |> step_gsea_kegg())
#' step_gsea_kegg(scope = "glycan_trait", by = "trait")
#' @export
step_gsea_kegg <- function(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  rank_by = "signed_log10p",
  aggr = "median",
  organism = "hsa",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  min_gs_size = 10,
  max_gs_size = 500,
  exponent = 1,
  eps = 1e-10,
  seed = FALSE
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enrichment_step(
    .upstream,
    "gsea_kegg",
    .step_signature(match.call()),
    "gsea",
    "KEGG",
    scope,
    by,
    plot_type,
    plot_width,
    plot_height,
    "all",
    list(
      rank_by = rank_by,
      aggr = aggr,
      organism = organism,
      p_adj_method = p_adj_method,
      p_cutoff = p_cutoff,
      min_gs_size = min_gs_size,
      max_gs_size = max_gs_size,
      exponent = exponent,
      eps = eps,
      seed = seed
    )
  )
}

#' Gene set enrichment analysis with Reactome
#'
#' Rank the complete set of tested proteins before enrichment.
#' This is a shortcut for [step_enrich()] with `method = "gsea"` and
#' `database = "Reactome"`. Connect it to a two-group protein-annotated fit.
#' It writes the `gsea_reactome` table and optionally a plot with the same key.
#'
#' @template step-route
#' @inheritParams step_enrich
#' @examples
#' blueprint(step_dea_limma() |> step_gsea_reactome())
#' step_gsea_reactome(scope = "glycan_trait", by = "trait")
#' @export
step_gsea_reactome <- function(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  rank_by = "signed_log10p",
  aggr = "median",
  organism = "human",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  min_gs_size = 10,
  max_gs_size = 500,
  exponent = 1,
  eps = 1e-10,
  seed = FALSE
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enrichment_step(
    .upstream,
    "gsea_reactome",
    .step_signature(match.call()),
    "gsea",
    "Reactome",
    scope,
    by,
    plot_type,
    plot_width,
    plot_height,
    "all",
    list(
      rank_by = rank_by,
      aggr = aggr,
      organism = organism,
      p_adj_method = p_adj_method,
      p_cutoff = p_cutoff,
      min_gs_size = min_gs_size,
      max_gs_size = max_gs_size,
      exponent = exponent,
      eps = eps,
      seed = seed
    )
  )
}

#' Gene set enrichment analysis with NCG
#'
#' Rank the complete set of tested proteins before enrichment.
#' This is a shortcut for [step_enrich()] with `method = "gsea"` and
#' `database = "NCG"`. Connect it to a two-group protein-annotated fit.
#' It writes the `gsea_ncg` table and optionally a plot with the same key.
#'
#' @template step-route
#' @inheritParams step_enrich
#' @examples
#' blueprint(step_dea_limma() |> step_gsea_ncg())
#' step_gsea_ncg(scope = "glycan_trait", by = "trait")
#' @export
step_gsea_ncg <- function(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  rank_by = "signed_log10p",
  aggr = "median",
  orgdb = "org.Hs.eg.db",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  min_gs_size = 10,
  max_gs_size = 500,
  exponent = 1,
  eps = 1e-10,
  seed = FALSE
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enrichment_step(
    .upstream,
    "gsea_ncg",
    .step_signature(match.call()),
    "gsea",
    "NCG",
    scope,
    by,
    plot_type,
    plot_width,
    plot_height,
    "all",
    list(
      rank_by = rank_by,
      aggr = aggr,
      orgdb = orgdb,
      p_adj_method = p_adj_method,
      p_cutoff = p_cutoff,
      min_gs_size = min_gs_size,
      max_gs_size = max_gs_size,
      exponent = exponent,
      eps = eps,
      seed = seed
    )
  )
}

#' Gene set enrichment analysis with WikiPathways
#'
#' Rank the complete set of tested proteins before enrichment.
#' This is a shortcut for [step_enrich()] with `method = "gsea"` and
#' `database = "WikiPathways"`. Connect it to a two-group protein-annotated fit.
#' It writes the `gsea_wp` table and optionally a plot with the same key.
#'
#' @template step-route
#' @inheritParams step_enrich
#' @examples
#' blueprint(step_dea_limma() |> step_gsea_wp())
#' step_gsea_wp(scope = "glycan_trait", by = "trait")
#' @export
step_gsea_wp <- function(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  rank_by = "signed_log10p",
  aggr = "median",
  organism = "Homo sapiens",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  min_gs_size = 10,
  max_gs_size = 500,
  exponent = 1,
  eps = 1e-10,
  seed = FALSE
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enrichment_step(
    .upstream,
    "gsea_wp",
    .step_signature(match.call()),
    "gsea",
    "WikiPathways",
    scope,
    by,
    plot_type,
    plot_width,
    plot_height,
    "all",
    list(
      rank_by = rank_by,
      aggr = aggr,
      organism = organism,
      p_adj_method = p_adj_method,
      p_cutoff = p_cutoff,
      min_gs_size = min_gs_size,
      max_gs_size = max_gs_size,
      exponent = exponent,
      eps = eps,
      seed = seed
    )
  )
}

#' Gene set enrichment analysis with DO
#'
#' Rank the complete set of tested proteins before enrichment.
#' This is a shortcut for [step_enrich()] with `method = "gsea"` and
#' `database = "DO"`. Connect it to a two-group protein-annotated fit.
#' It writes the `gsea_do` table and optionally a plot with the same key.
#'
#' @template step-route
#' @inheritParams step_enrich
#' @examples
#' blueprint(step_dea_limma() |> step_gsea_do())
#' step_gsea_do(scope = "glycan_trait", by = "trait")
#' @export
step_gsea_do <- function(
  .upstream = NULL,
  ...,
  scope = "protein",
  by = NULL,
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7,
  rank_by = "signed_log10p",
  aggr = "median",
  ont = "HDO",
  organism = "hsa",
  p_adj_method = "BH",
  p_cutoff = 0.05,
  min_gs_size = 10,
  max_gs_size = 500,
  exponent = 1,
  eps = 1e-10,
  seed = FALSE
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enrichment_step(
    .upstream,
    "gsea_do",
    .step_signature(match.call()),
    "gsea",
    "DO",
    scope,
    by,
    plot_type,
    plot_width,
    plot_height,
    "all",
    list(
      rank_by = rank_by,
      aggr = aggr,
      ont = ont,
      organism = organism,
      p_adj_method = p_adj_method,
      p_cutoff = p_cutoff,
      min_gs_size = min_gs_size,
      max_gs_size = max_gs_size,
      exponent = exponent,
      eps = eps,
      seed = seed
    )
  )
}
