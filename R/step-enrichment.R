#' Enrich proteins or glycan traits by ORA or GSEA
#'
#' Connect to a two-group [step_dea_limma()], [step_dea_ttest()] or
#' [step_dea_wilcox()] fit containing protein identifiers. Over-representation
#' analysis (ORA) selects hits by adjusted p-value and log2 fold change.
#' Gene set enrichment analysis (GSEA) ranks all tested proteins, including
#' those below the significance threshold. Fits without finite log2 fold
#' changes, including `"logx"` and unlogged raw-scale limma fits, support
#' only GSEA with `rank_by = "log10p"`.
#'
#' For `scope = "glycan_trait"`, each trait has its own protein list. The
#' `Cluster` column identifies the trait in the output. With `by = NULL`,
#' glyfun chooses the first available column from `glycan_structure`,
#' `glycan_composition`, `trait`, and `motif`. Set `by` to choose explicitly.
#' Results use keys such as `ora_go` and `gsea_kegg`. A search with no enriched
#' terms returns an empty table.
#'
#' @param universe Background for ORA. Use `"all"` for the database default
#'   or `"detected"` for proteins detected in the input experiment.
#' @param rank_by GSEA ranking statistic. One of `"signed_log10p"`, `"log2fc"`,
#'   `"abs_log2fc"`, `"log10p"`, and `"log2fc_log10p"`.
#' @param aggr How to combine GSEA scores for the same protein. One of
#'   `"median"`, `"mean"`, and `"max"`.
#' @param by Optional name of a grouping column in the differential results.
#'   Only used with `scope = "glycan_trait"`.
#' @param plot_type One of `"dotplot"`, `"barplot"`, `"network"` or `"none"`.
#'   Use `"none"` for tables only.
#' @param plot_width,plot_height Width and height of the plot in inches.
#' @template step-route
#' @inheritParams glyfun::enrich_glyco
#' @seealso [glyfun::enrich_glyco()], [step_sig_enrich_go()], [step_gsea_go()]
#' @examples
#' blueprint(step_dea_limma() |> step_enrich(universe = "detected"))
#' blueprint(step_dea_ttest() |> step_enrich(
#'   method = "gsea", database = "KEGG",
#'   scope = "glycan_trait", by = "glycan_composition"
#' ))
#' @export
step_enrich <- function(
  .upstream = NULL,
  ...,
  method = "ora",
  database = "GO",
  scope = "protein",
  by = NULL,
  universe = "all",
  dea_p_cutoff = 0.05,
  dea_log2fc_cutoff = c(-1, 1),
  rank_by = "signed_log10p",
  aggr = "median",
  orgdb = NULL,
  ont = NULL,
  organism = NULL,
  p_adj_method = "BH",
  p_cutoff = 0.05,
  q_cutoff = 0.2,
  min_gs_size = 10,
  max_gs_size = 500,
  exponent = 1,
  eps = 1e-10,
  seed = FALSE,
  plot_type = "dotplot",
  plot_width = 7,
  plot_height = 7
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  method <- rlang::arg_match(method, c("ora", "gsea"))
  database <- rlang::arg_match(database, names(.enrich_keys))
  opts <- .method_options(
    method,
    match.call(),
    list(
      universe = universe,
      dea_p_cutoff = dea_p_cutoff,
      dea_log2fc_cutoff = dea_log2fc_cutoff,
      q_cutoff = q_cutoff,
      rank_by = rank_by,
      aggr = aggr,
      exponent = exponent,
      eps = eps,
      seed = seed
    ),
    if (method == "ora") {
      c("universe", "dea_p_cutoff", "dea_log2fc_cutoff", "q_cutoff")
    } else {
      c("rank_by", "aggr", "exponent", "eps", "seed")
    }
  )
  db_opts <- .method_options(
    database,
    match.call(),
    list(orgdb = orgdb, ont = ont, organism = organism),
    switch(
      database,
      GO = c("orgdb", "ont"),
      DO = c("ont", "organism"),
      NCG = "orgdb",
      "organism"
    )
  )
  .enrichment_step(
    .upstream,
    "enrich",
    .step_signature(match.call()),
    method,
    database,
    scope,
    by,
    plot_type,
    plot_width,
    plot_height,
    universe,
    c(
      list(
        p_adj_method = p_adj_method,
        p_cutoff = p_cutoff,
        min_gs_size = min_gs_size,
        max_gs_size = max_gs_size
      ),
      opts[setdiff(names(opts), "universe")],
      db_opts
    )
  )
}

.enrich_keys <- c(
  GO = "go",
  KEGG = "kegg",
  Reactome = "reactome",
  WikiPathways = "wp",
  DO = "do",
  NCG = "ncg"
)

.enrichment_step <- function(
  .upstream,
  id,
  signature,
  method,
  database,
  scope,
  by,
  plot_type,
  plot_width,
  plot_height,
  universe,
  args
) {
  scope <- rlang::arg_match(scope, c("protein", "glycan_trait"))
  universe <- rlang::arg_match(universe, c("all", "detected"))
  plot_type <- rlang::arg_match(
    plot_type,
    c("dotplot", "barplot", "network", "none")
  )
  checkmate::assert_string(by, min.chars = 1, null.ok = TRUE)
  if (scope == "protein" && !is.null(by)) {
    cli::cli_abort("Use {.arg by} only with {.code scope = 'glycan_trait'}.")
  }
  if (method == "gsea") {
    checkmate::assert_choice(
      args$rank_by %||% "signed_log10p",
      c("signed_log10p", "log2fc", "abs_log2fc", "log10p", "log2fc_log10p")
    )
    checkmate::assert_choice(
      args$aggr %||% "median",
      c("median", "mean", "max")
    )
    checkmate::assert_flag(args$seed %||% FALSE)
  }
  checkmate::assert_number(args$p_cutoff, lower = 0, upper = 1)
  checkmate::assert_int(args$min_gs_size, lower = 1)
  checkmate::assert_int(args$max_gs_size, lower = args$min_gs_size)
  # Keep the existing ORA keys and routing for saved blueprints.
  legacy <- startsWith(id, "sig_enrich_")
  key <- .enrich_keys[[database]]
  if (!legacy) {
    key <- paste(method, key, sep = "_")
  }
  label <- paste(
    database,
    toupper(method),
    "by",
    if (scope == "protein") "protein" else "glycan trait"
  )
  needs_fc <- method == "ora" || !identical(args$rank_by, "log10p")
  packages <- c(
    "glyfun",
    "clusterProfiler",
    if (plot_type %in% c("dotplot", "network")) "enrichplot",
    if (database == "Reactome") "ReactomePA",
    if (database %in% c("DO", "NCG")) "DOSE"
  )
  if (database %in% c("GO", "NCG")) {
    orgdb <- args$orgdb %||% "org.Hs.eg.db"
    if (is.character(orgdb)) {
      checkmate::assert_string(orgdb, pattern = "^org[.][[:alnum:].]+[.]db$")
      packages <- c(packages, orgdb)
    }
  }
  step(
    .upstream = .upstream,
    id = id,
    label = label,
    connected = if (legacy) .fit_port() else .fit_port(accepts = "contrast"),
    condition = function(ctx) .condition_enrichment(ctx, method, needs_fc),
    run = function(ctx) {
      fit <- ctx_get_data(ctx, "dea_res")
      if (universe == "detected") {
        exp <- ctx_get_data(ctx, "exp")
        source <- if (glyexp::is_glycoproteomic_se(exp)) exp else fit
        args$universe <- glyfun::detected_universe(source)
      }
      res <- rlang::exec(
        glyfun::enrich_glyco,
        fit,
        method = method,
        database = database,
        scope = scope,
        by = by,
        !!!args
      )
      tbl <- .tidy_glyfun_enrich_result(res)
      ctx <- ctx_add_table(ctx, key, tbl, paste0(label, " results."))
      if (plot_type == "none" || !nrow(tbl)) {
        return(ctx)
      }
      plot <- .plot_glyfun_enrich(res, tbl, plot_type)
      ctx_add_plot(
        ctx,
        key,
        plot,
        paste0(label, " plot."),
        width = plot_width,
        height = plot_height
      )
    },
    report = function(x) {
      .report_enrichment(x$tables[[key]], label, args$p_cutoff)
    },
    packages = packages,
    retry = if (database == "GO") 0L else 2L,
    signature = signature
  )
}

.condition_enrichment <- function(ctx, method, needs_fc) {
  fit <- ctx$data$dea_res
  if (
    !inherits(
      fit,
      c("glystats_limma_res", "glystats_ttest_res", "glystats_wilcox_res")
    )
  ) {
    return(list(
      check = FALSE,
      reason = "enrichment requires a limma, t-test or Wilcoxon fit"
    ))
  }
  if (needs_fc && .dea_uses_logx(fit)) {
    return(list(
      check = FALSE,
      reason = "abundance fold change is undefined on the logx scale"
    ))
  }
  exp <- ctx$data$exp
  tbl <- fit$tidy_result
  if (!"protein" %in% names(tbl) || !"protein" %in% names(.get_var_info(exp))) {
    return(list(
      check = FALSE,
      reason = "enrichment requires protein identifiers in the input and fit. Use add_info = TRUE"
    ))
  }
  if (needs_fc && !any(is.finite(tbl[["log2fc"]]))) {
    return(list(
      check = FALSE,
      reason = "the fit has no finite log2 fold changes. Use rank_by = 'log10p' for significance-only GSEA"
    ))
  }
  if (method == "ora" && !any(is.finite(tbl[["p_adj"]]))) {
    return(list(
      check = FALSE,
      reason = "ORA requires adjusted p-values in the differential fit"
    ))
  }
  if (length(unique(.get_sample_info(exp)[[ctx$group_col]])) != 2L) {
    return(list(
      check = FALSE,
      reason = "enrichment requires exactly two groups"
    ))
  }
  list(check = TRUE, reason = NULL)
}

.tidy_glyfun_enrich_result <- function(enrich_res) {
  if (is.null(enrich_res)) {
    return(tibble::tibble(description = character(), p_adj = numeric()))
  }
  tbl <- tibble::as_tibble(as.data.frame(enrich_res))
  col_map <- c(
    Description = "description",
    pvalue = "p_val",
    `p.adjust` = "p_adj",
    qvalue = "q_val",
    geneID = "gene_id"
  )
  matched <- intersect(names(col_map), names(tbl))
  names(tbl)[match(matched, names(tbl))] <- unname(col_map[matched])
  tbl
}

.plot_glyfun_enrich <- function(res, tbl, type) {
  if (type == "network") {
    if (length(unique(tbl$ID)) < 2L) {
      cli::cli_warn(
        "Only one term was enriched. Showing a dot plot instead of a network."
      )
    } else {
      return(enrichplot::emapplot(enrichplot::pairwise_termsim(res)))
    }
  }
  if (type != "barplot") {
    return(enrichplot::dotplot(res))
  }

  # Native barplot methods do not cover all GSEA and trait result classes.
  top <- utils::head(tbl[order(tbl$p_adj), ], 12L)
  term <- top$description
  if ("Cluster" %in% names(top)) {
    term <- paste(top$Cluster, term, sep = " / ")
  }
  top$term <- factor(term, levels = rev(unique(term)))
  gsea <- "NES" %in% names(top)
  top$value <- if (gsea) top$NES else top$Count
  ggplot2::ggplot(
    top,
    ggplot2::aes(x = .data$value, y = .data$term, fill = .data$p_adj)
  ) +
    ggplot2::geom_col() +
    ggplot2::scale_fill_viridis_c(direction = -1) +
    ggplot2::labs(
      x = if (gsea) "Normalized enrichment score" else "Protein count",
      y = NULL,
      fill = "Adjusted p"
    ) +
    ggplot2::theme_minimal()
}

.report_enrichment <- function(tbl, label, cutoff) {
  hits <- tbl[which(tbl$p_adj <= cutoff), ]
  if (!nrow(hits)) {
    return(paste0(label, " returned no terms with adjusted p <= ", cutoff, "."))
  }
  terms <- hits$description
  if ("Cluster" %in% names(hits)) {
    terms <- paste(hits$Cluster, terms, sep = " / ")
  }
  top <- utils::head(terms[order(hits$p_adj)], 5L)
  paste0(
    label,
    " returned ",
    nrow(hits),
    " results with adjusted p <= ",
    cutoff,
    ".\n\n",
    paste0("- ", top, collapse = "\n"),
    "\n<AI>Summarize the leading enrichment results in one sentence.</AI>"
  )
}
