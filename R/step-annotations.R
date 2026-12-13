#' Add structural properties to variable annotations
#'
#' Retain the original abundance matrix and append structural properties to
#' rowData. Select any of these properties with [step_filter_row()].
#' @param mp_fns Named list of property functions, or names from
#'   [glydet::all_mp_fns()] such as `c("nFc", "nS")`. By default use all.
#' @inheritParams glydet::add_meta_properties
#' @template step-route
#' @examples
#' blueprint(step_add_meta_properties(mp_fns = c("nFc", "nS")) |>
#'   step_filter_row(nFc > 0))
#' @export
step_add_meta_properties <- function(
  .upstream = NULL,
  ...,
  mp_fns = NULL,
  struc_col = "glycan_structure",
  overwrite = FALSE
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_string(struc_col)
  step(
    .upstream = .upstream,
    id = "add_meta_properties",
    label = "Glycan structural properties",
    signature = .step_signature(match.call()),
    connected = .exp_port("exp"),
    packages = "glydet",
    condition = function(ctx) .annotation_input(ctx, struc_col),
    run = function(ctx) {
      fns <- mp_fns %||% glydet::all_mp_fns()
      if (is.character(fns)) {
        available <- glydet::all_mp_fns()
        checkmate::assert_subset(fns, names(available), empty.ok = FALSE)
        fns <- available[fns]
      }
      result <- glydet::add_meta_properties(
        ctx$data$exp,
        mp_fns = fns,
        struc_col = struc_col,
        overwrite = overwrite
      )
      .store_annotations(
        ctx,
        result,
        names(fns),
        "meta_properties",
        "Structural properties of each input glycan."
      )
    }
  )
}

.annotation_input <- function(ctx, column, protein = FALSE) {
  exp <- ctx$data$exp
  if (protein && !glyexp::is_glycoproteomic_se(exp)) {
    return(list(
      check = FALSE,
      reason = "This step requires a GlycoproteomicSE."
    ))
  }
  if (!glyexp::is_glycomic_se(exp) && !glyexp::is_glycoproteomic_se(exp)) {
    return(list(check = FALSE, reason = "This step requires a glyco SE."))
  }
  if (!column %in% names(.get_var_info(exp))) {
    return(list(
      check = FALSE,
      reason = paste("Missing row annotation", column)
    ))
  }
  list(check = TRUE)
}

.store_annotations <- function(ctx, exp, columns, key, description) {
  info <- .get_var_info(exp)[columns]
  names(info) <- make.unique(c(".variable", names(info)))[-1]
  ctx |>
    ctx_add_data("exp", exp) |>
    ctx_add_table(
      key,
      tibble::tibble(.variable = rownames(exp), !!!info),
      description
    )
}

#' Filter rows by a structural glycan pattern
#'
#' Keep rows whose structures match the supplied [glyrex::rex_detect()]
#' expression. Unannotated structures are excluded in either direction unless
#' `keep_missing` is true. The `structure_filter` table records all decisions.
#' @param pattern One glyrex expression or a compiled pattern.
#' @param negate Keep non-matching structures.
#' @param keep_missing Also keep rows without a structure.
#' @template step-route
#' @examples
#' blueprint(step_filter_structure(pattern = "Fuc") |> step_pca())
#' @export
step_filter_structure <- function(
  .upstream = NULL,
  ...,
  pattern = NULL,
  negate = FALSE,
  keep_missing = FALSE
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_flag(negate)
  checkmate::assert_flag(keep_missing)
  if (is.character(pattern)) {
    checkmate::assert_string(pattern, min.chars = 1L)
  }
  step(
    .upstream = .upstream,
    id = "filter_structure",
    label = "Filter glycan structures",
    packages = "glyrex",
    signature = .step_signature(match.call()),
    connected = .exp_port("exp"),
    condition = function(ctx) .annotation_input(ctx, "glycan_structure"),
    run = function(ctx) {
      if (is.null(pattern)) {
        cli::cli_abort("Supply a glyrex {.arg pattern}.")
      }
      exp <- ctx$data$exp
      hits <- glyrex::rex_detect(.get_var_info(exp)$glycan_structure, pattern)
      keep <- ifelse(is.na(hits), keep_missing, if (negate) !hits else hits)
      tbl <- tibble::tibble(
        .variable = rownames(exp),
        matched = hits,
        retained = keep
      )
      ctx |>
        ctx_add_data("exp", exp[keep, ]) |>
        ctx_add_table(
          "structure_filter",
          tbl,
          "Structural pattern filter decisions."
        )
    },
    report = function(x) {
      sprintf(
        "The structure filter retained %d of %d variables.",
        nrow(x$data$exp),
        nrow(x$exp)
      )
    }
  )
}

#' Add GlyTouCan accessions from a local structure lookup
#'
#' Use [glydb::struc_to_glytoucan()] on non-missing structures. Unmatched
#' entries retain missing accessions and all abundance rows are preserved.
#' @param column Name of the new rowData column.
#' @param overwrite Replace an existing accession column.
#' @template step-route
#' @examples
#' blueprint(step_annotate_glytoucan())
#' @export
step_annotate_glytoucan <- function(
  .upstream = NULL,
  ...,
  column = "glytoucan",
  overwrite = FALSE
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_string(column, min.chars = 1L)
  checkmate::assert_flag(overwrite)
  step(
    .upstream = .upstream,
    id = "annotate_glytoucan",
    label = "GlyTouCan accessions",
    signature = .step_signature(match.call()),
    packages = "glydb",
    connected = .exp_port("exp"),
    condition = function(ctx) .annotation_input(ctx, "glycan_structure"),
    run = function(ctx) {
      exp <- ctx$data$exp
      info <- .get_var_info(exp)
      if (column %in% names(info) && !overwrite) {
        cli::cli_abort("Column {.val {column}} already exists.")
      }
      s <- info$glycan_structure
      ids <- rep(NA_character_, length(s))
      if (any(!is.na(s))) {
        ids[!is.na(s)] <- glydb::struc_to_glytoucan(s[!is.na(s)])
      }
      info[[column]] <- ids
      .store_annotations(
        ctx,
        .set_var_info(exp, info),
        column,
        "glytoucan",
        "Local GlyTouCan accession matches."
      )
    }
  )
}

#' Annotate the sequence surrounding each glycosylation site
#'
#' Add `site_sequence` to rowData and the `site_sequences` table. Pass local
#' sequences or a FASTA path for offline use. With `fasta = NULL`, the step
#' queries UniProt at execution time. Sequence lookups bypass the result cache.
#' @inheritParams glyclean::add_site_seq
#' @template step-route
#' @examples
#' blueprint(step_add_site_seq(fasta = "proteins.fasta", n_aa = 5) |> step_logo(n_aa = 5))
#' @export
step_add_site_seq <- function(
  .upstream = NULL,
  ...,
  fasta = NULL,
  n_aa = 7,
  taxid = 9606
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  step(
    .upstream = .upstream,
    id = "add_site_seq",
    label = "Glycosite sequences",
    signature = .step_signature(match.call()),
    connected = .exp_port("exp"),
    packages = c(
      "glyclean",
      if (is.null(fasta)) {
        "UniProt.ws"
      } else if (is.null(names(fasta)) && length(fasta)) {
        "seqinr"
      }
    ),
    condition = function(ctx) {
      .annotation_input(ctx, "protein_site", protein = TRUE)
    },
    run = function(ctx) {
      exp <- glyclean::add_site_seq(
        ctx$data$exp,
        fasta = fasta,
        n_aa = n_aa,
        taxid = taxid
      )
      .store_annotations(
        ctx,
        exp,
        c("protein", "protein_site", "site_sequence"),
        "site_sequences",
        "Sequence windows around glycosylation sites."
      )
    }
  )
}
