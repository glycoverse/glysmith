#' Step: Fucosylation and sialylation
#'
#' Pool glycan compositions across samples and plot the four combinations of
#' fucose (dHex) and sialic acid (NeuAc or NeuGc) presence. Glycoproteomic
#' inputs also require protein and site annotations.
#'
#' This terminal step stores one plot in the result under
#' `<node>__fuc_sia`. Abundance weighting requires raw, linear-scale
#' abundances.
#' @seealso [glyvis::plot_fuc_sia_pie()]
#'
#' @inheritParams glyvis::plot_fuc_sia_pie
#' @param plot_width,plot_height Export width and height in inches.
#' @template step-route
#' @examples
#' bp <- blueprint(step_plot_fuc_sia(layout = "key", digits = 2L))
#' if (rlang::is_installed(c("glyvis (>= 0.11.0)", "glyrepr (>= 1.2.0)"))) {
#'   result <- forge_analysis(glyexp::real_experiment2, bp)
#'   cast_plot(result, "node_1__fuc_sia")
#' }
#' @export
step_plot_fuc_sia <- function(
  .upstream = NULL,
  ...,
  weight = "equal",
  layout = "auto",
  digits = 1L,
  plot_width = 4,
  plot_height = 4,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .step_glycan_plot(
    .upstream = .upstream,
    signature = .step_signature(match.call()),
    name = "fuc_sia",
    step_label = "Fucosylation and sialylation",
    plots = list(glyvis::plot_fuc_sia_pie),
    annotations = "glycan_composition",
    packages = "glyrepr",
    explanation = "Fucose and sialic acid categories pooled across samples.",
    weight = weight,
    layout = layout,
    digits = digits,
    plot_width = plot_width,
    plot_height = plot_height,
    title = title,
    width = width,
    height = height,
    fontsize = fontsize,
    family = family,
    palette = palette
  )
}

#' Step: N-glycan profile
#'
#' Summarize annotated structures in an experiment with `glycan_type = "N"`.
#' Glycoproteomic inputs also require protein and site annotations.
#'
#' This terminal step stores four plots, each prefixed by its node ID:
#'
#' - `n_glycan_type`: proportions of oligomannose, hybrid and complex glycans.
#' - `n_glycan_core`: core fucosylation and bisecting GlcNAc.
#' - `n_glycan_antennae`: distribution of antenna counts.
#' - `n_glycan_branch_motifs`: branch motif frequencies. A glycan can
#'   contribute to several motif bars.
#'
#' Abundance weighting requires raw, linear-scale abundances.
#'
#' @seealso [glyvis::plot_n_core_pie()], [glyvis::plot_n_branch_pie()],
#'   [glyvis::plot_n_branch_bar()], [glyvis::plot_n_type_pie()].
#'
#' @inheritParams glyvis::plot_n_type_pie
#' @param label Show values above branch motif bars. The three pies use
#'   `layout` and `digits` for their annotations.
#' @param plot_width Export width in inches. By default (`NULL`), the pies
#'   use four inches and the branch motif plot widens as needed.
#' @param plot_height Export height in inches.
#' @template step-route
#' @examples
#' blueprint(step_plot_n_glycan_profile(layout = "key", digits = 0L, label = FALSE))
#' @export
step_plot_n_glycan_profile <- function(
  .upstream = NULL,
  ...,
  weight = "equal",
  layout = "auto",
  digits = 1L,
  label = TRUE,
  plot_width = NULL,
  plot_height = 4,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  pie_args <- list(layout = layout, digits = digits)
  explanations <- c(
    type = "N-glycan types pooled across samples.",
    core = "Core fucosylation and bisecting GlcNAc in annotated N-glycans.",
    antennae = "Number of antennae on annotated N-glycans.",
    branch_motifs = "Branch motif frequencies in annotated N-glycans."
  )
  .step_glycan_plot(
    .upstream = .upstream,
    signature = .step_signature(match.call()),
    name = "n_glycan_profile",
    step_label = "N-glycan profile",
    plots = list(
      type = glyvis::plot_n_type_pie,
      core = glyvis::plot_n_core_pie,
      antennae = glyvis::plot_n_branch_pie,
      branch_motifs = glyvis::plot_n_branch_bar
    ),
    plot_args = list(
      type = pie_args,
      core = pie_args,
      antennae = pie_args,
      branch_motifs = list(label = label)
    ),
    glycan_type = "N",
    plot_names = paste0("n_glycan_", names(explanations)),
    auto_width_plots = "n_glycan_branch_motifs",
    explanation = explanations,
    weight = weight,
    plot_width = plot_width,
    plot_height = plot_height,
    title = title,
    width = width,
    height = height,
    fontsize = fontsize,
    family = family,
    palette = palette
  )
}

#' Step: O-GalNAc core profile
#'
#' Summarize O-GalNAc structures in an experiment with `glycan_type` set to
#' `"O"` or `"O-GalNAc"`. Other O-glycan types are not supported.
#' Proportions use the structures matching the selected cores. Glycoproteomic
#' inputs also require protein and site annotations.
#'
#' This terminal step stores one plot in the result under
#' `<node>__o_glycan_profile`. Abundance weighting requires raw, linear-scale
#' abundances.
#' @seealso [glyvis::plot_o_type_pie()]
#'
#' @inheritParams glyvis::plot_o_type_pie
#' @param plot_width,plot_height Export dimensions in inches. Omitted dimensions
#'   start at 4 inches and expand to fit the core annotations.
#' @template step-route
#' @examples
#' blueprint(step_plot_o_glycan_profile(core_set = "8cores"))
#' @export
step_plot_o_glycan_profile <- function(
  .upstream = NULL,
  ...,
  core_set = "4cores",
  weight = "equal",
  layout = "auto",
  digits = 1L,
  plot_width = 4,
  plot_height = 4,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_choice(core_set, c("4cores", "8cores"))
  auto_size <- c(missing(plot_width), missing(plot_height))
  .step_glycan_plot(
    .upstream = .upstream,
    signature = .step_signature(match.call()),
    name = "o_glycan_profile",
    step_label = "O-GalNAc core profile",
    plots = list(.plot_o_galnac_profile),
    auto_size = auto_size,
    glycan_type = c("O", "O-GalNAc"),
    core_set = core_set,
    layout = layout,
    digits = digits,
    explanation = paste(
      "O-GalNAc core distribution for",
      core_set,
      "across samples."
    ),
    weight = weight,
    plot_width = plot_width,
    plot_height = plot_height,
    title = title,
    width = width,
    height = height,
    fontsize = fontsize,
    family = family,
    palette = palette
  )
}

.plot_o_galnac_profile <- function(exp, ...) {
  if (identical(.get_glycan_type(exp), "O-GalNAc")) {
    # glyvis accepts only "O". Change the local copy.
    S4Vectors::metadata(exp)[["glycan_type"]] <- "O"
  }
  glyvis::plot_o_type_pie(exp, ...)
}

#' Step: Annotated structures per composition
#'
#' Count distinct annotated structures within each composition across samples,
#' proteins and sites. Each eligible row needs both `glycan_composition` and
#' `glycan_structure`. When structures are inferred, the counts describe
#' candidate annotations and cannot establish how many isomers were measured.
#'
#' This terminal step stores one plot in the result under
#' `<node>__isomers_per_comp`. Abundance weighting requires raw, linear-scale
#' abundances.
#' @seealso [glyvis::plot_isomers_per_comp()]
#'
#' @inheritParams glyvis::plot_isomers_per_comp
#' @param plot_width,plot_height Export width and height in inches.
#' @template step-route
#' @examples
#' blueprint(step_plot_isomers_per_comp())
#' @export
step_plot_isomers_per_comp <- function(
  .upstream = NULL,
  ...,
  weight = "equal",
  label = TRUE,
  plot_width = 4,
  plot_height = 4,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  .step_glycan_plot(
    .upstream = .upstream,
    signature = .step_signature(match.call()),
    name = "isomers_per_comp",
    step_label = "Annotated structures per composition",
    plots = list(glyvis::plot_isomers_per_comp),
    annotations = c("glycan_composition", "glycan_structure"),
    site_specific = FALSE,
    packages = if (identical(weight, "abundance")) "glydet",
    explanation = "Distinct annotated structures per composition. Inferred structures represent candidate isomers.",
    weight = weight,
    label = label,
    plot_width = plot_width,
    plot_height = plot_height,
    title = title,
    width = width,
    height = height,
    fontsize = fontsize,
    family = family,
    palette = palette
  )
}

#' Step: Top ten N-glycans
#'
#' Rank up to ten N-glycan structures in a glycoproteomics experiment with
#' `glycan_type = "N"`, `glycan_structure`, `protein` and `protein_site`.
#' The mirrored bars rank glycans independently with and without oligomannose.
#' Equal weighting counts distinct site-specific glycoforms.
#'
#' This terminal step stores one plot in the result under
#' `<node>__top_n_glycans`. Abundance weighting requires raw, linear-scale
#' abundances.
#' @seealso [glyvis::plot_top10_bar()]
#'
#' @inheritParams glyvis::plot_top10_bar
#' @param plot_width,plot_height Export dimensions in inches. Omitted dimensions
#'   start at 4 inches and expand to fit both rankings and their cartoons.
#' @template step-route
#' @examples
#' blueprint(step_plot_top_n_glycans())
#' @export
step_plot_top_n_glycans <- function(
  .upstream = NULL,
  ...,
  weight = "equal",
  label = NULL,
  plot_width = 4,
  plot_height = 4,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  auto_size <- c(missing(plot_width), missing(plot_height))
  .step_glycan_plot(
    .upstream = .upstream,
    signature = .step_signature(match.call()),
    name = "top_n_glycans",
    step_label = "Top ten N-glycans",
    plots = list(glyvis::plot_top10_bar),
    auto_size = auto_size,
    glycan_type = "N",
    proteomics_only = TRUE,
    explanation = "Top ten N-glycans ranked independently with and without oligomannose.",
    weight = weight,
    label = label,
    plot_width = plot_width,
    plot_height = plot_height,
    title = title,
    width = width,
    height = height,
    fontsize = fontsize,
    family = family,
    palette = palette
  )
}

.step_glycan_plot <- function(
  .upstream,
  signature,
  name,
  step_label,
  plots,
  explanation,
  weight,
  plot_width,
  plot_height,
  ...,
  plot_names = name,
  plot_args = NULL,
  auto_size = c(FALSE, FALSE),
  auto_width_plots = character(),
  annotations = "glycan_structure",
  glycan_type = NULL,
  site_specific = TRUE,
  proteomics_only = FALSE,
  packages = c("glydet", "glydraw", "glymotif", "glyparse", "glyrepr")
) {
  checkmate::assert_choice(weight, c("equal", "abundance"))
  checkmate::assert_number(
    plot_width,
    lower = .Machine$double.eps,
    finite = TRUE,
    null.ok = length(auto_width_plots) > 0L
  )
  checkmate::assert_number(
    plot_height,
    lower = .Machine$double.eps,
    finite = TRUE
  )
  step(
    .upstream = .upstream,
    id = paste0("plot_", name),
    label = step_label,
    signature = signature,
    connected = .exp_port(),
    packages = c("glyvis", packages),
    condition = function(ctx) {
      .condition_glycan_plot(
        ctx_get_data(ctx, "exp"),
        annotations,
        glycan_type,
        site_specific,
        proteomics_only
      )
    },
    run = function(ctx) {
      exp <- ctx_get_data(ctx, "exp")
      for (i in seq_along(plot_names)) {
        p <- rlang::exec(
          plots[[i]],
          exp,
          weight = weight,
          ...,
          !!!plot_args[[i]]
        )
        auto <- auto_size
        if (is.null(plot_width) && plot_names[[i]] %in% auto_width_plots) {
          auto[[1L]] <- TRUE
        }
        ctx <- .add_glyvis_plot(
          ctx,
          plot_names[[i]],
          p,
          explanation[[i]],
          width = plot_width %||% 4,
          height = plot_height,
          auto_size = auto
        )
      }
      ctx
    }
  )
}

# N-glycan profile steps saved by write_blueprint() still call this helper.
.glycan_plot_export_width <- function(plot, minimum) {
  max(minimum, .glyvis_plot_size(plot)$width)
}

.condition_glycan_plot <- function(
  exp,
  annotations,
  glycan_type,
  site_specific,
  proteomics_only
) {
  proteomics <- inherits(exp, "GlycoproteomicSE")
  if (proteomics_only && !proteomics) {
    return(list(
      check = FALSE,
      reason = "requires a glycoproteomics experiment"
    ))
  }
  if (!proteomics && !inherits(exp, "GlycomicSE")) {
    return(list(
      check = FALSE,
      reason = "requires a glycomics or glycoproteomics experiment"
    ))
  }
  if (
    !is.null(glycan_type) &&
      !any(vapply(glycan_type, identical, logical(1), .get_glycan_type(exp)))
  ) {
    return(list(
      check = FALSE,
      reason = paste(
        "requires glycan_type =",
        paste(glycan_type, collapse = " or ")
      )
    ))
  }

  info <- .get_var_info(exp)
  if (proteomics && site_specific) {
    annotations <- c(annotations, "protein", "protein_site")
  }
  missing <- setdiff(annotations, names(info))
  if (length(missing)) {
    return(list(
      check = FALSE,
      reason = paste(
        "missing row annotations:",
        paste(missing, collapse = ", ")
      )
    ))
  }
  present <- lapply(info[annotations], function(x) {
    value <- as.character(x)
    !is.na(x) & !is.na(value) & nzchar(trimws(value))
  })
  if (!any(Reduce(`&`, present))) {
    return(list(
      check = FALSE,
      reason = paste(
        "no rows annotated with",
        paste(annotations, collapse = ", ")
      )
    ))
  }
  list(check = TRUE, reason = NULL)
}
