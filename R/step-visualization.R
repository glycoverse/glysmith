#' Step: Heatmap
#'
#' Create a heatmap plot using `glyvis::plot_heatmap()`.
#' The heatmap visualizes expression values across samples.
#' The upstream step supplies the experiment.
#'
#' @param plot_width,plot_height Export dimensions in inches. Omitted dimensions
#'   start at 7 inches and expand to fit the matrix, labels and legends.
#'
#' @inheritParams glyvis::plot_heatmap
#' @template step-route
#' @examples
#' step_heatmap(cluster_cols = FALSE, show_rownames = TRUE)
#' step_heatmap(annotation_col = "group", raster = FALSE)
#' @seealso [glyvis::plot_heatmap()]
#' @export
step_heatmap <- function(
  .upstream = NULL,
  ...,
  plot_width = 7,
  plot_height = 7,
  scale = "row",
  cluster_rows = TRUE,
  cluster_cols = TRUE,
  row_cluster_tree = TRUE,
  col_cluster_tree = TRUE,
  show_rownames = FALSE,
  show_colnames = NULL,
  annotation_col = NULL,
  annotation_palette = NULL,
  raster = NULL,
  na_col = "#C2C9CF",
  log_transform = NULL,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  signature <- .step_signature(match.call())

  plot_name <- "heatmap"
  label <- "Heatmap"
  auto_size <- c(missing(plot_width), missing(plot_height))

  step(
    .upstream = .upstream,
    id = "heatmap",
    connected = .exp_port(),
    label = label,
    run = function(ctx) {
      .run_heatmap(
        ctx,
        plot_name = plot_name,
        plot_width = plot_width,
        plot_height = plot_height,
        auto_size = auto_size,
        scale = scale,
        cluster_rows = cluster_rows,
        cluster_cols = cluster_cols,
        row_cluster_tree = row_cluster_tree,
        col_cluster_tree = col_cluster_tree,
        show_rownames = show_rownames,
        show_colnames = show_colnames,
        annotation_col = annotation_col,
        annotation_palette = annotation_palette,
        raster = raster,
        na_col = na_col,
        log_transform = log_transform,
        title = title,
        width = width,
        height = height,
        fontsize = fontsize,
        family = family,
        palette = palette
      )
    },
    packages = "glyvis",
    signature = signature
  )
}

#' Run heatmap plotting
#'
#' @param ctx Analysis context.
#' @param plot_name Plot identifier.
#' @param plot_width Plot width in inches.
#' @param plot_height Plot height in inches.
#' @param ... Additional arguments passed to [glyvis::plot_heatmap()].
#' @param auto_size Whether the export width and height can expand.
#'
#' @returns Updated analysis context.
#' @noRd
.run_heatmap <- function(
  ctx,
  plot_name,
  plot_width,
  plot_height,
  ...,
  auto_size = c(FALSE, FALSE)
) {
  exp <- ctx$data$exp
  p <- glyvis::plot_heatmap(exp, ...)
  .add_glyvis_plot(
    ctx,
    plot_name,
    p,
    paste0("Heatmap of the input experiment."),
    width = plot_width,
    height = plot_height,
    auto_size = auto_size
  )
}

# A glyvis panel has fixed physical dimensions. Include axes, annotations
# and legends in the page size, leaving explicit export dimensions alone.
.add_glyvis_plot <- function(
  ctx,
  id,
  p,
  explanation,
  width,
  height,
  auto_size
) {
  if (any(auto_size)) {
    size <- .glyvis_plot_size(p)
    if (auto_size[[1L]]) {
      width <- max(width, size$width)
    }
    if (auto_size[[2L]]) {
      height <- max(height, size$height)
    }
  }
  ctx_add_plot(ctx, id, p, explanation, width, height)
}

.glyvis_plot_size <- function(plot) {
  if (grDevices::dev.cur() == 1L) {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
  }
  layout <- ggplot2::ggplotGrob(plot)
  # Match the clearance and padding used by tidyplots::save_plot().
  pad <- grid::unit(1, "mm")
  list(
    width = grid::convertWidth(sum(layout$widths) + pad, "inches", TRUE) * 1.1,
    height = grid::convertHeight(sum(layout$heights) + pad, "inches", TRUE) *
      1.1
  )
}

#' Step: Plot the glycosite profile
#'
#' Plot two count distributions for the current glycoproteomics experiment
#' (`exp`), pooling annotations across samples. Glycomics inputs skip this step.
#'
#' @details
#' - `glycans_per_site` counts sites by the number of distinct glycans observed
#'   at each protein and site position, using [glyvis::plot_glycans_per_site()].
#' - `sites_per_protein` counts proteins by the number of distinct glycosylation
#'   sites observed on each protein, using [glyvis::plot_sites_per_protein()].
#'
#' @inheritParams glyvis::plot_glycans_per_site
#' @param plot_width,plot_height Export width and height of each plot in inches.
#' @template step-route
#' @examples
#' bp <- blueprint(step_plot_glycosite_profile())
#' if (rlang::is_installed("glyvis", version = "0.11.0")) {
#'   result <- forge_analysis(glyexp::real_experiment, bp)
#'   cast_plot(result, "node_1__glycans_per_site")
#'   cast_plot(result, "node_1__sites_per_protein")
#' }
#' @export
step_plot_glycosite_profile <- function(
  .upstream = NULL,
  ...,
  glycan_col = NULL,
  plot_width = 4,
  plot_height = 4,
  weight = "equal",
  label = TRUE,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  step(
    .upstream = .upstream,
    id = "plot_glycosite_profile",
    connected = .exp_port(),
    label = "Glycosite profile",
    packages = c("glyvis", if (identical(weight, "abundance")) "glydet"),
    condition = function(ctx) {
      list(
        check = inherits(ctx_get_data(ctx, "exp"), "GlycoproteomicSE"),
        reason = "glycosite profiles require a glycoproteomics experiment"
      )
    },
    run = function(ctx) {
      exp <- ctx_get_data(ctx, "exp")
      ctx |>
        ctx_add_plot(
          "glycans_per_site",
          glyvis::plot_glycans_per_site(
            exp,
            glycan_col = glycan_col,
            weight = weight,
            label = label,
            title = title,
            width = width,
            height = height,
            fontsize = fontsize,
            family = family,
            palette = palette
          ),
          if (weight == "abundance") {
            "Pooled glycoform abundance by glycan count per site."
          } else {
            "Number of sites carrying each observed number of distinct glycans."
          },
          width = plot_width,
          height = plot_height
        ) |>
        ctx_add_plot(
          "sites_per_protein",
          glyvis::plot_sites_per_protein(
            exp,
            weight = weight,
            label = label,
            title = title,
            width = width,
            height = height,
            fontsize = fontsize,
            family = family,
            palette = palette
          ),
          if (weight == "abundance") {
            "Pooled glycoform abundance by site count per protein."
          } else {
            "Number of proteins carrying each observed number of glycosylation sites."
          },
          width = plot_width,
          height = plot_height
        )
    },
    signature = .step_signature(match.call())
  )
}

#' Step: Logo Plot
#'
#' Create a logo plot for glycosylation sites using `glyvis::plot_logo()`.
#' The logo plot visualizes the amino acid sequence patterns around glycosylation sites.
#' This step is only applicable for glycoproteomics experiments.
#' The upstream step supplies the experiment.
#'
#' @param plot_width Width of the plot in inches. Default is 5.
#' @param plot_height Height of the plot in inches. Default is 3.
#' @inheritParams glyvis::plot_logo
#'
#' @template step-route
#' @examples
#' step_logo()
#' step_logo(fasta = "proteins.fasta")
#' @seealso [glyvis::plot_logo()]
#' @export
step_logo <- function(
  .upstream = NULL,
  ...,
  n_aa = 5L,
  fasta = NULL,
  plot_width = 5,
  plot_height = 3,
  tax_id = 9606L,
  logo_args = list(),
  show_legend = TRUE,
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  signature <- .step_signature(match.call())

  plot_name <- "logo"
  label <- "Logo plot"

  step(
    .upstream = .upstream,
    id = "logo",
    connected = .exp_port(),
    label = label,
    condition = function(ctx) {
      .condition_logo(ctx)
    },
    run = function(ctx) {
      .run_logo(
        ctx,
        plot_name = plot_name,
        n_aa = n_aa,
        fasta = fasta,
        plot_width = plot_width,
        plot_height = plot_height,
        tax_id = tax_id,
        logo_args = logo_args,
        show_legend = show_legend,
        title = title,
        width = width,
        height = height,
        fontsize = fontsize,
        family = family,
        palette = palette
      )
    },
    packages = c("glyvis", "ggseqlogo", "UniProt.ws"),
    signature = signature
  )
}

#' Check whether logo plotting should run
#'
#' @param ctx Analysis context.
#'
#' @returns A list with `check` and `reason`.
#' @noRd
.condition_logo <- function(ctx) {
  exp <- ctx$data$exp
  if (.get_exp_type(exp) != "glycoproteomics") {
    return(list(
      check = FALSE,
      reason = "logo plot is only applicable for glycoproteomics experiments"
    ))
  }
  list(check = TRUE, reason = NULL)
}

#' Run logo plotting
#'
#' @param ctx Analysis context.
#' @param plot_name Plot identifier.
#' @inheritParams step_logo
#'
#' @returns Updated analysis context.
#' @noRd
.run_logo <- function(
  ctx,
  plot_name,
  n_aa,
  fasta,
  plot_width,
  plot_height,
  ...
) {
  exp <- ctx$data$exp
  p <- glyvis::plot_logo(exp, n_aa = n_aa, fasta = fasta, ...)
  ctx_add_plot(
    ctx,
    plot_name,
    p,
    paste0("Logo plot of glycosylation sites for the input experiment."),
    width = plot_width,
    height = plot_height
  )
}

#' Step: Significant Variables Boxplot
#'
#' Create boxplots for the most significant variables from DEA analysis using
#' `glyvis::plot_boxplot()`. The function selects the top `n_top` variables with
#' the lowest adjusted p-values (raw p-values when adjustment is disabled)
#' and plots their expression values by sample group.
#' The upstream step supplies the experiment.
#'
#' @param n_top Number of top significant variables to plot.
#'   Must be between 1 and 25 (inclusive).
#'   Default is 25.
#' @param panel_width,panel_height Space to reserve per panel on the export
#'   page, in inches. The page expands to fit the rendered panels and axes,
#'   subject to the minimum and maximum dimensions below.
#' @param min_width Minimum plot width in inches. Default is 5.
#' @param min_height Minimum plot height in inches. Default is 3.
#' @param max_width Maximum plot width in inches. Default is 14.
#' @param max_height Maximum plot height in inches. Default is 12.
#'
#' @inheritParams glyvis::plot_boxplot
#' @template step-route
#' @examples
#' step_sig_boxplot()
#' step_sig_boxplot(n_top = 12, point_position = "overlay")
#' @seealso [glyvis::plot_boxplot()]
#' @export
step_sig_boxplot <- function(
  .upstream = NULL,
  ...,
  n_top = 25,
  panel_width = 1.5,
  panel_height = 1.2,
  min_width = 5,
  min_height = 3,
  max_width = 14,
  max_height = 12,
  ncol = NULL,
  label_width = 24,
  scales = "free_y",
  log_transform = NULL,
  points = TRUE,
  point_position = "beside",
  title = NULL,
  width = NULL,
  height = NULL,
  fontsize = 9,
  family = "sans",
  palette = NULL
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_int(n_top, lower = 1L, upper = 25L)
  checkmate::assert_number(panel_width, lower = 0.5)
  checkmate::assert_number(panel_height, lower = 0.5)
  checkmate::assert_number(min_width, lower = 1)
  checkmate::assert_number(min_height, lower = 1)
  checkmate::assert_number(max_width, lower = 1)
  checkmate::assert_number(max_height, lower = 1)
  signature <- .step_signature(match.call())

  plot_name <- "sig_boxplot"
  label <- "Significant variables boxplot"

  step(
    .upstream = .upstream,
    id = "sig_boxplot",
    connected = list(accepts = "filtered_exp"),
    label = label,
    run = function(ctx) {
      .run_sig_boxplot(
        ctx,
        plot_name = plot_name,
        n_top = n_top,
        panel_width = panel_width,
        panel_height = panel_height,
        min_width = min_width,
        min_height = min_height,
        max_width = max_width,
        max_height = max_height,
        ncol = ncol,
        label_width = label_width,
        scales = scales,
        log_transform = log_transform,
        points = points,
        point_position = point_position,
        title = title,
        width = width,
        height = height,
        fontsize = fontsize,
        family = family,
        palette = palette
      )
    },
    packages = c("glystats", "glyvis"),
    signature = signature
  )
}

#' Run significant-variable boxplotting
#'
#' @param ctx Analysis context.
#' @param plot_name Plot identifier.
#' @inheritParams step_sig_boxplot
#'
#' @returns Updated analysis context.
#' @noRd
.run_sig_boxplot <- function(
  ctx,
  plot_name,
  n_top,
  panel_width,
  panel_height,
  min_width,
  min_height,
  max_width,
  max_height,
  ncol = NULL,
  ...
) {
  exp <- ctx$data$exp
  n_vars <- nrow(exp)

  if (nrow(exp) > n_top) {
    dea_res <- ctx$data$dea_res
    tidy_res <- .get_sig_boxplot_tidy_result(dea_res)

    if (!is.null(ctx$term) && inherits(dea_res, "glystats_linear_model_res")) {
      tidy_res <- tidy_res[tidy_res$term == ctx$term, , drop = FALSE]
    }
    id_col <- .stats_id_column(dea_res)
    if (isTRUE(dea_res$identifiers$variable$generated)) {
      cli::cli_abort(
        "Ranking a filtered boxplot requires unique fitted variable names."
      )
    }
    tidy_res <- dplyr::filter(tidy_res, .data[[id_col]] %in% rownames(exp))
    p_col <- if ("p_adj" %in% names(tidy_res)) "p_adj" else "p_val"
    top_vars <- tidy_res |>
      dplyr::arrange(.data[[p_col]]) |>
      dplyr::distinct(.data[[id_col]], .keep_all = TRUE) |>
      dplyr::slice_head(n = min(n_top, 25)) |>
      dplyr::pull(dplyr::all_of(id_col))

    exp <- .filter_variables(exp, top_vars)
    n_vars <- length(top_vars)
  }

  p <- glyvis::plot_boxplot(exp, group_col = ctx$group_col, ncol = ncol, ...)

  dims <- .calc_boxplot_dims(
    n_vars,
    .glyvis_plot_size(p),
    panel_width,
    panel_height,
    min_width,
    min_height,
    max_width,
    max_height,
    ncol = ncol
  )

  ctx_add_plot(
    ctx,
    plot_name,
    p,
    paste0("Boxplot of significant variables from the input experiment."),
    width = dims$width,
    height = dims$height
  )
}

#' Calculate dynamic plot dimensions for boxplot based on number of panels
#'
#' @param n_vars Number of variables (panels) to plot.
#' @param size Measured dimensions of the complete plot in inches.
#' @param panel_width Width of each panel in inches.
#' @param panel_height Height of each panel in inches.
#' @param min_width Minimum plot width in inches.
#' @param min_height Minimum plot height in inches.
#' @param max_width Maximum plot width in inches.
#' @param max_height Maximum plot height in inches.
#'
#' @return List with `width` and `height` elements.
#' @noRd
.calc_boxplot_dims <- function(
  n_vars,
  size,
  panel_width,
  panel_height,
  min_width,
  min_height,
  max_width,
  max_height,
  ncol = NULL
) {
  # Calculate optimal ncol to make the plot roughly square per panel
  ncol <- ncol %||% ceiling(sqrt(n_vars))
  nrow <- ceiling(n_vars / ncol)

  # Allow for fixed-size facets in addition to the requested panel spacing.
  width <- max(ncol * panel_width + 1.5, size$width)
  height <- max(nrow * panel_height + 2, size$height)

  # Apply constraints
  width <- max(min_width, min(width, max_width))
  height <- max(min_height, min(height, max_height))

  list(width = width, height = height)
}

#' Get DEA result table used to rank significant boxplot variables
#'
#' @param dea_res A glystats differential-analysis result object.
#'
#' @returns A tidy result table.
#' @noRd
.get_sig_boxplot_tidy_result <- function(dea_res) {
  if (
    inherits(
      dea_res,
      c("glystats_anova_res", "glystats_ancova_res", "glystats_kruskal_res")
    )
  ) {
    return(glystats::get_tidy_result(dea_res, which = "main_test"))
  }

  glystats::get_tidy_result(dea_res)
}

#' Step: Draw Glycan Structures
#'
#' Draw SNFG cartoon grids for all unique non-missing glycan structures in an
#' experiment using [glydraw::draw_cartoons()].
#'
#' @details
#' Unique non-missing values are extracted from the `glycan_structure` column of
#' variable metadata in first-seen order. If there are no `glycan_structure`
#' values or all values are `NA`, this step is skipped.
#'
#' When the number of unique structures exceeds `max_n` (or `nrow * ncol` when
#' both `nrow` and `ncol` are provided), structures are paginated across multiple
#' plots:
#' - Single page: stored as plot `glycans`.
#' - Multiple pages: stored as plots `glycans_1`, `glycans_2`, ...
#'
#' @param max_n Maximum number of glycan structures drawn per plot page.
#'   Must be a positive integer. Default is `36L`.
#' @param nrow,ncol Positive integer numbers of rows and columns passed to
#'   [glydraw::draw_cartoons()]. When both are supplied and `nrow * ncol < max_n`,
#'   each page holds at most `nrow * ncol` structures.
#' @param plot_width,plot_height Optional export width and height in inches.
#'   Default `NULL` preserves the native cartoon grid aspect ratio when saving
#'   via [quench_result()].
#'
#' @param layout Optional layout override, `"SNFG"` or `"linear"`. By default
#'   preserve the selected `style`.
#' @param auto_size When only one export dimension is set, calculate the
#'   other from the native cartoon aspect ratio. With neither dimension set,
#'   `TRUE` uses native sizing and `FALSE` uses the global export dimensions.
#' @inheritParams glydraw::draw_cartoons
#' @template step-route
#' @examples
#' step_draw_glycans()
#' bp <- blueprint(step_draw_glycans())
#' if (rlang::is_installed("glydraw", version = "0.10.0")) {
#'   result <- forge_analysis(glyexp::real_experiment2[1:4, ], bp)
#'   cast_plot(result, "node_1__glycans")
#' }
#' @seealso [glydraw::draw_cartoons()]
#' @export
step_draw_glycans <- function(
  .upstream = NULL,
  ...,
  max_n = 36L,
  nrow = NULL,
  ncol = NULL,
  plot_width = NULL,
  plot_height = NULL,
  show_linkage = TRUE,
  orient = "left",
  highlight = NULL,
  style = glydraw::style_glydraw(),
  red_end = NULL,
  layout = NULL,
  auto_size = TRUE
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  checkmate::assert_choice(layout, c("SNFG", "linear"), null.ok = TRUE)
  checkmate::assert_flag(auto_size)
  checkmate::assert_count(max_n, positive = TRUE)
  checkmate::assert_count(nrow, positive = TRUE, null.ok = TRUE)
  checkmate::assert_count(ncol, positive = TRUE, null.ok = TRUE)
  checkmate::assert_number(
    plot_width,
    lower = 0.1,
    finite = TRUE,
    null.ok = TRUE
  )
  checkmate::assert_number(
    plot_height,
    lower = 0.1,
    finite = TRUE,
    null.ok = TRUE
  )
  signature <- .step_signature(match.call())

  step(
    .upstream = .upstream,
    id = "draw_glycans",
    connected = .exp_port(),
    label = "Draw glycan structures",
    condition = .condition_draw_glycans,
    run = function(ctx) {
      .run_draw_glycans(
        ctx,
        max_n = max_n,
        nrow = nrow,
        ncol = ncol,
        plot_width = plot_width,
        plot_height = plot_height,
        show_linkage = show_linkage,
        orient = orient,
        highlight = highlight,
        style = if (is.null(layout)) {
          style
        } else {
          utils::modifyList(style, list(layout = layout))
        },
        auto_size = auto_size,
        red_end = red_end
      )
    },
    packages = "glydraw",
    signature = signature
  )
}

#' Extract unique non-missing glycan structures from an experiment
#'
#' @param exp A glyco `SummarizedExperiment` object.
#'
#' @returns A vector of unique non-missing glycan structures in first-seen order.
#' @noRd
.extract_unique_glycan_structures <- function(exp) {
  structures <- .get_var_info(exp)[["glycan_structure"]]
  keep <- !is.na(structures)
  if (is.character(structures)) {
    keep <- keep & nzchar(trimws(structures))
  }
  unique(structures[keep])
}

#' Check whether glycan cartoon drawing should run
#'
#' @param ctx Analysis context.
#'
#' @returns A list with `check` and `reason`.
#' @noRd
.condition_draw_glycans <- function(ctx) {
  exp <- ctx_get_data(ctx, "exp")
  if (!.has_glycan_structure(exp)) {
    return(list(
      check = FALSE,
      reason = "glycan structures are not available in the experiment"
    ))
  }
  if (length(.extract_unique_glycan_structures(exp)) == 0L) {
    return(list(
      check = FALSE,
      reason = "no non-missing glycan structures are available in the experiment"
    ))
  }
  list(check = TRUE, reason = NULL)
}

#' Run glycan cartoon drawing
#'
#' @param ctx Analysis context.
#' @inheritParams step_draw_glycans
#'
#' @returns Updated analysis context.
#' @noRd
.run_draw_glycans <- function(
  ctx,
  max_n,
  nrow,
  ncol,
  plot_width,
  plot_height,
  auto_size = TRUE,
  ...
) {
  exp <- ctx_get_data(ctx, "exp")
  structures <- .extract_unique_glycan_structures(exp)
  n <- length(structures)

  page_size <- max_n
  if (!is.null(nrow) && !is.null(ncol)) {
    page_size <- min(page_size, nrow * ncol)
  }

  starts <- seq.int(1L, n, by = page_size)
  n_pages <- length(starts)

  for (i in seq_len(n_pages)) {
    idx_start <- starts[[i]]
    idx_end <- min(idx_start + page_size - 1L, n)
    chunk <- structures[seq.int(idx_start, idx_end)]
    p <- glydraw::draw_cartoons(
      chunk,
      nrow = nrow,
      ncol = ncol,
      max_n = page_size,
      ...
    )
    width <- plot_width
    height <- plot_height
    size <- attr(p, "glydraw_size_px")
    if (auto_size && xor(is.null(width), is.null(height)) && !is.null(size)) {
      ratio <- size[["width"]] / size[["height"]]
      if (is.null(width)) width <- height * ratio else height <- width / ratio
    }
    if (n_pages == 1L) {
      plot_id <- "glycans"
      desc <- sprintf(
        "SNFG cartoon grid of %d unique glycan %s in the input experiment.",
        n,
        if (n == 1L) "structure" else "structures"
      )
    } else {
      plot_id <- paste0("glycans_", i)
      desc <- sprintf(
        "SNFG cartoon grid of unique glycan structures %d-%d of %d (page %d of %d).",
        idx_start,
        idx_end,
        n,
        i,
        n_pages
      )
    }
    ctx <- ctx_add_plot(
      ctx,
      plot_id,
      p,
      desc,
      width = width,
      height = height
    )
    if (!auto_size) ctx$plots[[plot_id]]$auto_size <- FALSE
  }
  ctx
}
