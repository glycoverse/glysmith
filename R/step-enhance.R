#' Refine glycan structures with database candidates
#'
#' Select the highest-confidence compatible structure with
#' [glyanno::enhance_struc()]. The `enhanced_structures` table records the
#' original annotation, candidate and match status. Keep unmatched rows and
#' their original annotations. Treat enhanced structures as inferences.
#' @inheritParams glyanno::enhance_struc
#' @param glycan_type Restrict candidates to this glycan type. Defaults to
#'   the experiment's glycan type when available.
#' @template step-route
#' @examples
#' blueprint(step_enhance_structure(species = "Homo sapiens"))
#' @export
step_enhance_structure <- function(
  .upstream = NULL,
  ...,
  glycan_type = NULL,
  species = NULL,
  structure_level = "intact",
  mono_type = "concrete",
  mono_range = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enhancement_step(
    .upstream,
    "structure",
    .step_signature(match.call()),
    list(
      glycan_type = glycan_type,
      species = species,
      structure_level = structure_level,
      mono_type = mono_type,
      mono_range = mono_range
    )
  )
}

#' Refine generic glycan compositions
#'
#' Select the highest-confidence compatible concrete composition using
#' [glyanno::enhance_comp()]. Keep the original annotation where no candidate
#' exists. The `enhanced_compositions` table records each proposed change.
#' Composition matching does not use structural evidence.
#' @inheritParams step_enhance_structure
#' @template step-route
#' @examples
#' blueprint(step_enhance_composition() |> step_infer_structure())
#' @export
step_enhance_composition <- function(
  .upstream = NULL,
  ...,
  glycan_type = NULL,
  species = NULL,
  mono_range = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .enhancement_step(
    .upstream,
    "composition",
    .step_signature(match.call()),
    list(glycan_type = glycan_type, species = species, mono_range = mono_range)
  )
}

.enhancement_step <- function(.upstream, kind, signature, options) {
  column <- paste0("glycan_", kind)
  key <- paste0("enhanced_", kind, "s")
  step(
    .upstream = .upstream,
    id = paste0("enhance_", kind),
    label = paste("Refine glycan", kind),
    packages = c("glyanno", "glydb", "glyrepr"),
    signature = signature,
    connected = .exp_port("exp"),
    condition = function(ctx) .annotation_input(ctx, column),
    run = function(ctx) {
      exp <- ctx$data$exp
      info <- .get_var_info(exp)
      original <- info[[column]]
      args <- options
      args$glycan_type <- args$glycan_type %||% .get_glycan_type(exp)
      fun <- switch(
        kind,
        structure = glyanno::enhance_struc,
        composition = glyanno::enhance_comp
      )
      candidate <- rlang::exec(fun, original, return_best = TRUE, !!!args)
      if (length(candidate) != nrow(exp)) {
        cli::cli_abort(
          "Enhancement returned a different number of annotations."
        )
      }
      matched <- !is.na(candidate)
      info[[column]][matched] <- candidate[matched]
      tbl <- tibble::tibble(
        .variable = rownames(exp),
        original = original,
        candidate = candidate,
        matched = matched,
        changed = matched & as.character(original) != as.character(candidate)
      )
      ctx |>
        ctx_add_data("exp", .set_var_info(exp, info)) |>
        ctx_add_table(
          key,
          tbl,
          "Best matching database candidates and original annotations."
        )
    },
    report = function(x) {
      tbl <- x$tables[[key]]
      sprintf(
        "Database matching changed %d of %d %s annotations. Unmatched rows kept their original values.",
        sum(tbl$changed, na.rm = TRUE),
        nrow(tbl),
        kind
      )
    }
  )
}
