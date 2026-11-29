#' Read an experiment from an assay and annotation tables
#'
#' Start a blueprint with this step to construct a [glyexp::GlycomicSE()] or
#' [glyexp::GlycoproteomicSE()] when [forge_analysis()] runs. The glyexp
#' constructor aligns annotation rows to the assay by name and validates
#' the annotations and metadata.
#'
#' @param assay A numeric abundance matrix with features in rows and samples
#'   in columns.
#' @param coldata Sample annotations as a data frame or [S4Vectors::DataFrame()],
#'   with one row per assay column. Include the grouping column selected by
#'   `group_col` in [forge_analysis()].
#' @param rowdata Feature annotations as a data frame or [S4Vectors::DataFrame()],
#'   with one row per assay row and a `glycan_composition` column containing a
#'   [glyrepr::glycan_composition()] vector. Glycoproteomics also requires
#'   character `protein` and integer-like `protein_site` columns.
#' @param metadata Experiment metadata as a list. Supply `glycan_type`
#'   (for example, `"N"`) and, for transformed abundances, the corresponding
#'   `scale` (for example, `"log2"`). The constructor defaults to `"raw"`
#'   when `scale` is omitted and preserves additional metadata.
#' @param exp_type Either `"glycomics"` or `"glycoproteomics"`. By default,
#'   the presence of a `protein` or `protein_site` column in `rowdata`
#'   selects the glycoproteomics constructor. Otherwise the step constructs
#'   a glycomics experiment.
#' @returns A `glysmith_step` that produces the constructed experiment.
#' @examples
#' if (requireNamespace("glyrepr", quietly = TRUE)) {
#'   abundance <- matrix(c(12, 17), nrow = 1)
#'   samples <- data.frame(group = c("control", "case"))
#'   features <- S4Vectors::DataFrame(
#'     glycan_composition = glyrepr::glycan_composition(c(Hex = 5, HexNAc = 4))
#'   )
#'   bp <- blueprint(step_read_data(
#'     assay = abundance, coldata = samples, rowdata = features,
#'     metadata = list(glycan_type = "N")
#'   ))
#'   result <- forge_analysis(NULL, bp)
#'   result$exp
#' }
#' @export
step_read_data <- function(
  assay,
  coldata = NULL,
  rowdata,
  metadata,
  exp_type = NULL
) {
  if (is.null(exp_type)) {
    exp_type <- if (any(c("protein", "protein_site") %in% colnames(rowdata))) {
      "glycoproteomics"
    } else {
      "glycomics"
    }
  }
  exp_type <- rlang::arg_match0(exp_type, c("glycomics", "glycoproteomics"))
  # Capture the inputs now so a saved blueprint can run in a new R session.
  force(assay)
  force(coldata)
  force(rowdata)
  force(metadata)
  .read_step(
    id = "read_data",
    label = "Read experiment from assay and annotations",
    read = function() {
      constructor <- switch(
        exp_type,
        glycomics = glyexp::GlycomicSE,
        glycoproteomics = glyexp::GlycoproteomicSE
      )
      constructor(
        assay,
        colData = coldata,
        rowData = rowdata,
        metadata = metadata
      )
    },
    signature = rlang::expr_deparse(match.call())
  )
}
