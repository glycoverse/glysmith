#' Read glycomics and glycoproteomics result files
#'
#' Start a [blueprint()] with the reader for your quantification software.
#' Each step passes its arguments to the corresponding `glyread::read_*()`
#' function when [forge_analysis()] runs. The resulting experiment is available
#' to subsequent steps connected with `%=>%`.
#'
#' @details
#' * `step_read_pglyco3()` reads the pGlyco3 `-Pro-Quant` result.
#' * `step_read_pglyco3_pglycoquant()` and `step_read_byonic_pglycoquant()`
#'   read pGlycoQuant results for the respective identification software.
#' * `step_read_pglyco3_glypep_quant()` and `step_read_glyco_decipher_glypep_quant()`
#'   read GlyPep-Quant `site.csv` or `glycopeptide.csv` results. They require a
#'   version of glyread that provides the GlyPep-Quant readers (>= 0.12.5.9000).
#' * `step_read_byonic_byologic()` reads the ByoLogic peptide list exported to CSV.
#' * `step_read_glyco_decipher()` reads the Glyco-Decipher `site.csv` result.
#' * `step_read_glycan_finder()` reads GlycanFinder's `lfq.protein-glycopeptides.csv`.
#' * `step_read_strucgp()` reads the StrucGP result workbook.
#' * `step_read_msfragger()` reads MSFragger-Glyco `psm.tsv` files.
#' * `step_read_glyhunter()` reads the GlyHunter `summary_area.csv` result.
#'
#' @param fp Path to the result file in the format expected by the reader.
#' @param dp MSFragger-Glyco result directory containing a `psm.tsv` file for
#'   each sample. Readers with URL support also accept a vector of file URLs.
#' @param sample_info Sample information data frame or CSV path passed to
#'   glyread. Its `sample` column must match the sample names after any
#'   conversion. For [forge_analysis()], include the grouping column
#'   selected by `group_col` (default `"group"`).
#' @param quant_method Quantification method supported by the reader.
#' @param glycan_type Glycan type to record in the experiment metadata.
#' @param sample_name_converter Optional function that takes a vector of sample
#'   names and returns the names to use in the experiment.
#' @param parse_structure Whether to parse the structures reported by the
#'   identification software.
#' @param orgdb Name of the organism annotation package for mapping protein
#'   accessions to gene symbols. Setting this argument for pGlyco3-pGlycoQuant
#'   requires glyread >= 0.12.5.9000.
#' @param multisite How to handle Byonic glycopeptides with multiple sites.
#'   Use `"expand"` for one row per site or `"drop"` to remove those peptides.
#' @param preset GlyHunter glycan annotation preset passed to glyread.
#'
#' @returns A `glysmith_step` that produces a [glyexp::GlycomicSE()] for
#'   GlyHunter or a [glyexp::GlycoproteomicSE()] for the other readers.
#' @seealso [step_read_data()], [glyread::read_pglyco3()], [glyread::read_glyhunter()]
#' @examples
#' bp <- blueprint(
#'   step_read_pglyco3("results-Pro-Quant.txt", sample_info = "samples.csv") %=>%
#'     step_ident_overview()
#' )
#' @export
step_read_pglyco3 <- function(
  fp,
  sample_info = NULL,
  quant_method = "label-free",
  glycan_type = "N",
  sample_name_converter = NULL,
  parse_structure = FALSE
) {
  .glyread_step("read_pglyco3", "pGlyco3", match.call())
}

#' @rdname step_read_pglyco3
#' @export
step_read_pglyco3_pglycoquant <- function(
  fp,
  sample_info = NULL,
  quant_method = "label-free",
  glycan_type = "N",
  sample_name_converter = NULL,
  parse_structure = FALSE,
  orgdb = "org.Hs.eg.db"
) {
  .glyread_step(
    "read_pglyco3_pglycoquant",
    "pGlyco3-pGlycoQuant",
    match.call(),
    packages = if (missing(orgdb)) "glyread" else "glyread (>= 0.12.5.9000)"
  )
}

#' @rdname step_read_pglyco3
#' @export
step_read_byonic_pglycoquant <- function(
  fp,
  sample_info = NULL,
  quant_method = "label-free",
  glycan_type = "N",
  sample_name_converter = NULL,
  orgdb = "org.Hs.eg.db",
  parse_structure = TRUE,
  multisite = "expand"
) {
  .glyread_step("read_byonic_pglycoquant", "Byonic-pGlycoQuant", match.call())
}

#' @rdname step_read_pglyco3
#' @export
step_read_pglyco3_glypep_quant <- function(
  fp,
  sample_info = NULL,
  quant_method = "label-free",
  glycan_type = "N",
  sample_name_converter = NULL,
  orgdb = "org.Hs.eg.db"
) {
  .glyread_step(
    "read_pglyco3_glypep_quant",
    "pGlyco3-GlyPep-Quant",
    match.call(),
    packages = "glyread (>= 0.12.5.9000)"
  )
}

#' @rdname step_read_pglyco3
#' @export
step_read_glyco_decipher_glypep_quant <- function(
  fp,
  sample_info = NULL,
  quant_method = "label-free",
  glycan_type = "N",
  sample_name_converter = NULL,
  orgdb = "org.Hs.eg.db"
) {
  .glyread_step(
    "read_glyco_decipher_glypep_quant",
    "Glyco-Decipher-GlyPep-Quant",
    match.call(),
    packages = "glyread (>= 0.12.5.9000)"
  )
}

#' @rdname step_read_pglyco3
#' @export
step_read_byonic_byologic <- function(
  fp,
  sample_info = NULL,
  quant_method = "label-free",
  glycan_type = "N",
  sample_name_converter = NULL,
  orgdb = "org.Hs.eg.db",
  multisite = "expand"
) {
  .glyread_step("read_byonic_byologic", "Byonic-ByoLogic", match.call())
}

#' @rdname step_read_pglyco3
#' @export
step_read_glyco_decipher <- function(
  fp,
  sample_info = NULL,
  quant_method = "label-free",
  glycan_type = "N",
  sample_name_converter = NULL,
  orgdb = "org.Hs.eg.db"
) {
  .glyread_step("read_glyco_decipher", "Glyco-Decipher", match.call())
}

#' @rdname step_read_pglyco3
#' @export
step_read_glycan_finder <- function(
  fp,
  sample_info = NULL,
  quant_method = "label-free",
  glycan_type = "N",
  sample_name_converter = NULL,
  orgdb = "org.Hs.eg.db",
  parse_structure = TRUE
) {
  .glyread_step("read_glycan_finder", "GlycanFinder", match.call())
}

#' @rdname step_read_pglyco3
#' @export
step_read_strucgp <- function(
  fp,
  sample_info = NULL,
  glycan_type = "N",
  parse_structure = TRUE
) {
  .glyread_step("read_strucgp", "StrucGP", match.call())
}

#' @rdname step_read_pglyco3
#' @export
step_read_msfragger <- function(
  dp,
  sample_info = NULL,
  quant_method = "label-free",
  glycan_type = "N",
  sample_name_converter = NULL
) {
  .glyread_step("read_msfragger", "MSFragger-Glyco", match.call())
}

#' @rdname step_read_pglyco3
#' @export
step_read_glyhunter <- function(
  fp,
  sample_info = NULL,
  preset = c("Fu_NC_2026", "Fu_NP_2026"),
  glycan_type = "N",
  sample_name_converter = NULL
) {
  .glyread_step("read_glyhunter", "GlyHunter", match.call())
}

.glyread_step <- function(id, format, call, packages = "glyread") {
  # Capture supplied values now, leaving the reader to apply its own defaults.
  args <- mget(as.character(names(as.list(call)[-1L])), envir = parent.frame())
  .read_step(
    id = id,
    label = paste("Read", format, "results"),
    read = function() rlang::exec(getExportedValue("glyread", id), !!!args),
    signature = rlang::expr_deparse(call),
    packages = packages
  )
}
