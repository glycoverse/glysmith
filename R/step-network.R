#' Reconstruct one biosynthesis network across all input glycans
#'
#' Combine all unique non-missing glycan structures across proteins, sites
#' and samples in one directed graph. The `biosynthesis_network` data object
#' is an igraph. The `biosynthesis_nodes`, `biosynthesis_edges` and
#' `biosynthesis_features` tables link intermediates, reactions and input
#' variables. The feature table keeps the original structure and links it to
#' each matching target node. When known enzyme rules resolve a generic sugar
#' to a more specific residue, `match_type` is `"compatible"`. Multiple possible
#' targets produce multiple rows for that input feature.
#' Unsupported or unreachable structures remain visible as targets
#' without an inferred pathway. Rows missing structures appear only in the
#' feature table. If all structures are missing the step is skipped.
#'
#' @param method Use `"virtual"` for structure-driven paths with
#'   [glyenzy::trace_biosynthesis_virtual()] or `"known"` for the human
#'   enzyme rules in [glyenzy::trace_biosynthesis()]. Virtual edges indicate
#'   structural possibilities. Neither method establishes activity or flux.
#' @param max_virtual_steps Maximum virtual fallback steps in known-enzyme
#'   tracing. The default zero limits inference to curated reactions.
#' @inheritParams glyenzy::trace_biosynthesis
#' @param annotate_enzymes Annotate virtual edges with candidate enzymes.
#' @param plot Use glycan cartoons for small single-root graphs and a compact
#'   overview otherwise (`"auto"`), request `"cartoons"` or `"overview"`
#'   explicitly, or select `"none"` for tables and the graph only.
#' @param show_enzyme,show_linkage Show reaction labels or linkage annotations
#'   on the cartoon plot.
#' @param plot_width,plot_height Figure dimensions in inches.
#' @template step-route
#' @examples
#' blueprint(step_biosynthesis_network())
#' blueprint(step_biosynthesis_network(method = "known", max_virtual_steps = 1))
#' @export
step_biosynthesis_network <- function(
  .upstream = NULL,
  ...,
  method = c("virtual", "known"),
  enzymes = NULL,
  max_steps = NULL,
  max_virtual_steps = 0L,
  annotate_enzymes = FALSE,
  plot = c("auto", "cartoons", "overview", "none"),
  show_enzyme = TRUE,
  show_linkage = FALSE,
  plot_width = 12,
  plot_height = 9
) {
  .check_step_upstream(.upstream, sys.call())
  rlang::check_dots_empty()
  method <- rlang::arg_match(method)
  plot <- rlang::arg_match(plot)
  checkmate::assert_int(max_steps, lower = 1L, null.ok = TRUE)
  checkmate::assert_int(max_virtual_steps, lower = 0L)
  checkmate::assert_flag(annotate_enzymes)
  if (method == "virtual" && (!is.null(max_steps) || max_virtual_steps > 0)) {
    cli::cli_abort("Step limits apply only to known-enzyme tracing.")
  }
  if (method == "known" && annotate_enzymes) {
    cli::cli_abort("Known-enzyme tracing already provides enzyme annotations.")
  }
  if (method == "virtual" && !is.null(enzymes) && !annotate_enzymes) {
    cli::cli_abort(
      "Set {.arg annotate_enzymes} to TRUE to use {.arg enzymes} with virtual tracing."
    )
  }
  args <- if (method == "virtual") {
    list(enzymes = enzymes, annotate_enzymes = annotate_enzymes)
  } else {
    list(
      enzymes = enzymes,
      max_steps = max_steps,
      max_virtual_steps = max_virtual_steps
    )
  }
  step(
    .upstream = .upstream,
    id = "biosynthesis_network",
    label = "Glycan biosynthesis network",
    signature = .step_signature(match.call()),
    condition = .condition_draw_glycans,
    packages = c(
      "glyenzy",
      "glymotif",
      "glyrepr",
      "igraph",
      if (plot %in% c("auto", "cartoons")) c("glydraw", "ggraph")
    ),
    run = function(ctx) {
      exp <- ctx$data$exp
      targets <- .extract_unique_glycan_structures(exp)
      network <- .biosynthesis_graph(targets, method, args)
      net <- network$graph
      nodes <- tibble::as_tibble(igraph::as_data_frame(net, what = "vertices"))
      edges <- tibble::as_tibble(igraph::as_data_frame(net, what = "edges"))
      if ("enzymes" %in% names(edges)) {
        edges$enzymes <- vapply(
          edges$enzymes,
          paste,
          collapse = " / ",
          FUN.VALUE = character(1)
        )
      }
      structures <- .get_var_info(exp)$glycan_structure
      features <- tibble::tibble(
        .variable = rownames(exp) %||% as.character(seq_len(nrow(exp))),
        structure = as.character(structures)
      ) |>
        dplyr::left_join(
          network$targets,
          by = "structure",
          relationship = "many-to-many"
        )
      features$status[is.na(features$node)] <- "missing"
      ctx <- ctx |>
        ctx_add_data("biosynthesis_network", net) |>
        ctx_add_table(
          "biosynthesis_nodes",
          nodes,
          "All target and intermediate glycans in the network."
        ) |>
        ctx_add_table(
          "biosynthesis_edges",
          edges,
          "Directed reactions, virtual status and candidate enzymes."
        ) |>
        ctx_add_table(
          "biosynthesis_features",
          features,
          "Input features mapped to target nodes."
        )
      if (plot == "none") {
        return(ctx)
      }
      cartoons <- plot %in%
        c("auto", "cartoons") &&
        (plot == "cartoons" || nrow(nodes) <= 40L) &&
        igraph::is_connected(net, mode = "weak") &&
        igraph::is_dag(net) &&
        sum(igraph::degree(net, mode = "in") == 0) == 1L &&
        !any(nodes$status == "unsupported")
      if (plot == "cartoons" && !cartoons) {
        cli::cli_warn(
          "Cartoons require a single supported rooted DAG. Drawing the complete overview."
        )
      }
      p <- if (cartoons) {
        ggplot2::autoplot(
          net,
          width = plot_width,
          height = plot_height,
          show_enzyme = show_enzyme,
          show_linkage = show_linkage
        )
      } else {
        .network_overview(net, nodes, edges)
      }
      ctx_add_plot(
        ctx,
        "biosynthesis_network",
        p,
        "One inferred network for all annotated input glycans.",
        plot_width,
        plot_height
      )
    },
    report = function(x) {
      nodes <- x$tables$biosynthesis_nodes
      features <- x$tables$biosynthesis_features
      sprintf(
        "One %s network covers %d unique target structures and %d reactions. %d targets lack a resolved path and %d input rows lack structures. Inferred paths do not establish biological activity.",
        method,
        length(unique(features$structure[features$status != "missing"])),
        nrow(x$tables$biosynthesis_edges),
        sum(nodes$status %in% c("unsupported", "unreachable")),
        sum(features$status == "missing")
      )
    }
  )
}

# glyenzy requires compatible resolutions and fails a whole multi-target
# search if a path is missing. Split only those failures, then union shared
# vertices and edges by their canonical structure names.
.trace_targets <- function(targets, trace, args) {
  net <- tryCatch(rlang::exec(trace, targets, !!!args), error = function(e) {
    if (
      !grepl(
        paste(
          "No synthesis path found",
          "Only sulfate substituents are supported",
          "Cannot decide the starting point",
          "No enzymes are predicted to contribute",
          sep = "|"
        ),
        conditionMessage(e)
      )
    ) {
      stop(e)
    }
    NULL
  })
  if (!is.null(net)) {
    return(list(list(graph = net, matches = .network_matches(net, targets))))
  }
  n <- length(targets)
  if (n == 1L) {
    return(list())
  }
  left <- seq_len(n %/% 2L)
  c(
    .trace_targets(targets[left], trace, args),
    .trace_targets(targets[-left], trace, args)
  )
}

# Known enzyme rules may replace generic residues with more specific ones.
# Match only the target vertices from this search, never unrelated precursors.
.network_matches <- function(net, targets) {
  vertices <- igraph::vertex_attr(net, "name")
  candidates <- vertices[igraph::vertex_attr(net, "target")]
  inputs <- as.character(targets)
  exact <- intersect(inputs, candidates)
  result <- tibble::tibble(structure = exact, name = exact)
  resolved <- setdiff(candidates, inputs)
  if (!length(resolved)) {
    return(result)
  }

  structures <- glyrepr::as_glycan_structure(resolved)
  compatible <- lapply(seq_along(targets), function(i) {
    matches <- glymotif::have_motif(
      structures,
      targets[i],
      alignment = "whole",
      mode = "lenient"
    )
    tibble::tibble(structure = inputs[i], name = resolved[which(matches)])
  })
  dplyr::bind_rows(result, compatible)
}

.biosynthesis_graph <- function(targets, method, args) {
  trace <- switch(
    method,
    virtual = glyenzy::trace_biosynthesis_virtual,
    known = glyenzy::trace_biosynthesis
  )
  type <- glyrepr::get_mono_type(targets)
  level <- glyrepr::get_structure_level(targets)
  ok <- type %in%
    c("generic", "concrete") &
    level %in% c("intact", "topological") &
    !glyrepr::has_floating_parts(targets) &
    !glyrepr::has_floating_substituents(targets)
  groups <- split(which(ok), paste(type[ok], level[ok]))
  searches <- list()
  for (idx in groups) {
    searches <- c(searches, .trace_targets(targets[idx], trace, args))
  }
  names_in <- as.character(targets)
  networks <- lapply(searches, "[[", "graph")
  matches <- dplyr::bind_rows(
    tibble::tibble(structure = character(), name = character()),
    lapply(searches, "[[", "matches")
  )
  mapping <- dplyr::left_join(
    tibble::tibble(structure = names_in),
    matches,
    by = "structure"
  )
  mapping$name <- dplyr::coalesce(mapping$name, mapping$structure)
  reached <- unique(unlist(
    lapply(networks, igraph::vertex_attr, name = "name"),
    use.names = FALSE
  ))
  keys <- unique(c(mapping$name, reached))
  is_target <- keys %in% mapping$name
  nodes <- tibble::tibble(
    name = keys,
    node = seq_along(keys),
    target = is_target,
    status = ifelse(
      !is_target,
      "intermediate",
      ifelse(keys %in% reached, "target", "unreachable")
    )
  )
  nodes$status[match(names_in[!ok], keys)] <- "unsupported"
  unresolved <- sum(is_target & !keys %in% reached)
  if (unresolved > 0L) {
    cli::cli_warn(
      "Retained {unresolved} target{?s} without inferred paths. See the biosynthesis node table."
    )
  }
  edges <- tibble::tibble(
    from = character(),
    to = character(),
    enzyme = character(),
    is_virtual = logical(),
    step = integer(),
    enzymes = list()
  )
  with_edges <- Filter(function(net) igraph::ecount(net) > 0L, networks)
  edges <- dplyr::bind_rows(edges, lapply(with_edges, igraph::as_data_frame))
  edges <- dplyr::distinct(edges, .data$from, .data$to, .keep_all = TRUE)
  graph <- igraph::graph_from_data_frame(
    edges[setdiff(names(edges), "enzymes")],
    directed = TRUE,
    vertices = nodes
  )
  graph <- igraph::set_edge_attr(graph, "enzymes", value = edges$enzymes)
  class(graph) <- c(
    if (method == "virtual") "glyenzy_virtual_biosynthesis_network",
    "glyenzy_biosynthesis_network",
    class(graph)
  )
  index <- match(mapping$name, nodes$name)
  mapping$node <- nodes$node[index]
  mapping$status <- nodes$status[index]
  mapping$match_type <- ifelse(
    mapping$status == "target",
    ifelse(mapping$structure == mapping$name, "exact", "compatible"),
    NA_character_
  )
  mapping$name <- NULL
  list(graph = graph, targets = mapping)
}

.network_overview <- function(graph, nodes, edges) {
  xy <- if (!nrow(edges)) {
    cbind(seq_len(nrow(nodes)), 0)
  } else {
    igraph::layout_with_sugiyama(graph)$layout
  }
  nodes$x <- xy[, 1]
  nodes$y <- xy[, 2]
  nodes$role <- factor(
    nodes$status,
    levels = c("target", "intermediate", "unreachable", "unsupported")
  )
  from <- match(edges$from, nodes$name)
  to <- match(edges$to, nodes$name)
  edges$x <- nodes$x[from]
  edges$y <- nodes$y[from]
  edges$xend <- nodes$x[to]
  edges$yend <- nodes$y[to]
  dense <- nrow(nodes) > 100L
  p <- ggplot2::ggplot(nodes, ggplot2::aes(.data$x, .data$y)) +
    ggplot2::geom_segment(
      data = edges,
      ggplot2::aes(
        xend = .data$xend,
        yend = .data$yend,
        linetype = .data$is_virtual
      ),
      colour = "#4A6279",
      alpha = if (dense) 0.32 else 0.65,
      linewidth = if (dense) 0.28 else 0.42,
      arrow = grid::arrow(length = grid::unit(2, "mm"), type = "closed")
    ) +
    ggplot2::geom_point(
      ggplot2::aes(colour = .data$role, size = .data$target)
    ) +
    ggplot2::scale_size_manual(
      values = c("FALSE" = if (dense) 1.6 else 2, "TRUE" = 2.8),
      guide = "none"
    ) +
    ggplot2::scale_colour_manual(
      values = c(
        target = "#126B76",
        intermediate = "#8298AC",
        unreachable = "#C94F39",
        unsupported = "#B3780D"
      ),
      labels = c(
        target = "Target",
        intermediate = "Intermediate",
        unreachable = "Unreachable",
        unsupported = "Unsupported"
      )
    ) +
    (if (nrow(edges)) {
      ggplot2::scale_linetype_manual(
        values = c("TRUE" = "dashed", "FALSE" = "solid"),
        labels = c("TRUE" = "Virtual", "FALSE" = "Known enzyme")
      )
    }) +
    ggplot2::labs(
      colour = NULL,
      linetype = NULL,
      title = "Glycan biosynthesis network",
      subtitle = sprintf(
        "%d target nodes, %d intermediates and %d reactions",
        sum(nodes$target),
        sum(!nodes$target),
        nrow(edges)
      )
    ) +
    ggplot2::theme_void() +
    ggplot2::theme(
      legend.position = "bottom",
      plot.margin = ggplot2::margin(14, 16, 7, 16),
      plot.title = ggplot2::element_text(
        colour = "#19364B",
        face = "bold",
        size = 15
      ),
      plot.subtitle = ggplot2::element_text(
        colour = "#4A6279",
        margin = ggplot2::margin(3, 0, 10, 0)
      ),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA)
    )
  if (sum(nodes$target) <= 80) {
    # Stagger labels so consecutive targets in a dense layer remain legible.
    targets <- nodes[nodes$target, , drop = FALSE]
    targets <- targets[order(targets$y, targets$x), ]
    targets$align <- ifelse(dense & seq_len(nrow(targets)) %% 2 == 0, 1.9, -0.9)
    p <- p +
      ggplot2::geom_text(
        data = targets,
        ggplot2::aes(label = .data$node, vjust = .data$align),
        colour = "#19364B",
        size = 3,
        check_overlap = TRUE
      )
  }
  p
}
