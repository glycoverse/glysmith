#' Aggregate glycoproteomic measurements into a pseudo-glycome
#'
#' Return a GlycomicSE for an entire glycoproteomic experiment or a single site.
#' [glyexp::as_pseudo_glycome()] groups by structure when available and by
#' composition otherwise. Peptide-specific ionization affects the estimates.
#' The `pseudo_glycome` table contains the aggregated abundances.
#' @inheritParams glyexp::as_pseudo_glycome
#' @template step-route
#' @examples
#' blueprint(step_pseudo_glycome(aggr_method = "sum") |> step_pca())
#' @export
step_pseudo_glycome <- function(
  .upstream = NULL,
  ...,
  aggr_method = c("sum", "mean", "median"),
  glycosite = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  aggr_method <- rlang::arg_match(aggr_method)
  step(
    .upstream = .upstream,
    id = "pseudo_glycome",
    label = "Pseudo-glycome",
    signature = .step_signature(match.call()),
    connected = .exp_port("exp"),
    condition = function(ctx) {
      .glycome_input(ctx, "glycan_composition", protein = TRUE)
    },
    run = function(ctx) {
      result <- glyexp::as_pseudo_glycome(
        ctx$data$exp,
        aggr_method = aggr_method,
        glycosite = glycosite
      )
      ctx |>
        ctx_add_data("exp", result) |>
        ctx_add_table(
          "pseudo_glycome",
          .as_data_tibble(result),
          "Pseudo-glycome abundances aggregated from glycoproteomic measurements."
        )
    },
    report = function(x) {
      sprintf(
        "Aggregation by %s produced %d pseudo-glycome features. Glycopeptide ionization efficiencies can affect these estimates.",
        aggr_method,
        nrow(x$data$exp)
      )
    }
  )
}

.glycome_input <- function(ctx, column, protein = FALSE) {
  cond <- .annotation_input(ctx, column, protein)
  if (!cond$check) {
    return(cond)
  }
  if (identical(glyexp::get_scale(ctx$data$exp), "logx")) {
    return(list(
      check = FALSE,
      reason = "The logx scale cannot be converted back to linear abundance."
    ))
  }
  cond
}

#' Calculate enzyme product-to-substrate abundance ratios
#'
#' Use [glyenzy::product_substrate_ratio()] for the whole glycome or separately
#' at every glycosite in glycoproteomics. Returns a SummarizedExperiment and
#' a long table named `product_substrate_ratio`. Zero substrate sums yield NA.
#' These ratios are abundance proxies. They do not measure enzyme activity or flux.
#' @inheritParams glyenzy::product_substrate_ratio
#' @template step-route
#' @examples
#' blueprint(step_product_substrate_ratio(enzymes = c("FUT8", "ST6GAL1")) |>
#'   step_dea_limma())
#' @export
step_product_substrate_ratio <- function(
  .upstream = NULL,
  ...,
  enzymes = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  step(
    .upstream = .upstream,
    id = "product_substrate_ratio",
    label = "Product-to-substrate ratios",
    signature = .step_signature(match.call()),
    connected = .exp_port("ratio_exp"),
    packages = "glyenzy",
    condition = function(ctx) .glycome_input(ctx, "glycan_structure"),
    run = function(ctx) {
      if (is.null(enzymes)) {
        cli::cli_abort("Supply {.arg enzymes} for product-to-substrate ratios.")
      }
      result <- glyenzy::product_substrate_ratio(ctx$data$exp, enzymes)
      ctx |>
        ctx_add_data("ratio_exp", result) |>
        ctx_add_table(
          "product_substrate_ratio",
          .as_data_tibble(result),
          "Ratios of enzyme product and substrate motif abundance."
        )
    },
    report = function(x) {
      sprintf(
        "Calculated %d product-to-substrate profiles. These abundance ratios do not measure enzyme activity or flux.",
        nrow(x$data$ratio_exp)
      )
    }
  )
}
