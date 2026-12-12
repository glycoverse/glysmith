#' Reuse unchanged steps across blueprint runs
#'
#' Pass the same cache to successive [forge_analysis()] calls when editing
#' a blueprint. Each cache holds successful results from the last completed
#' call in memory. Use one cache per analysis in the current R session.
#'
#' @param cache A cache returned by `forge_cache()`.
#'
#' @details
#' Changing the experiment or `group_col` invalidates the whole analysis.
#' Changing a step's settings, including its seed, invalidates that step and
#' its descendants. Route names and node numbers can change between runs.
#' A cache hit reuses the full result, including plots, reports and logs.
#' Check `result$meta$nodes[[id]]$cached` to see which steps were reused.
#'
#' The cache supports experiments with in-memory matrix assays. It checks
#' the contents of the protein file used by [step_adjust_protein()].
#' Enrichment, logo plots, t-SNE, UMAP, PLS-DA and OPLS-DA run again on
#' each call. Steps with untracked settings, such as a custom function in
#' a filter, and their descendants also run again. For filters, prefer
#' simple comparisons and inject external values with `!!`.
#'
#' Clear the cache after changing global options or other external resources
#' that affect your analysis. Clearing it releases its references to the
#' previous results. Results you have saved separately remain available.
#'
#' @returns `forge_cache()` returns a `glysmith_cache` object.
#'   `clear_cache()` empties it and returns `NULL` invisibly.
#' @examples
#' cache <- forge_cache()
#' exp <- glyexp::real_experiment2
#' first <- blueprint(step_filter_col(NULL, group == "H"))
#' second <- blueprint(first |> step_filter_row(!is.na(glycan_structure)))
#' a <- forge_analysis(exp, first, cache = cache)
#' b <- forge_analysis(exp, second, cache = cache)
#' b$meta$nodes$node_1$cached
#' clear_cache(cache)
#' @export
forge_cache <- function() {
  cache <- new.env(parent = emptyenv())
  class(cache) <- "glysmith_cache"
  cache$owner <- Sys.getpid()
  cache$busy <- FALSE
  cache$entries <- list()
  cache
}

#' @rdname forge_cache
#' @export
clear_cache <- function(cache) {
  .check_cache(cache)
  cache$entries <- list()
  cache$root <- NULL
  invisible(NULL)
}

.check_cache <- function(cache) {
  if (!is.environment(cache) || !inherits(cache, "glysmith_cache")) {
    cli::cli_abort("{.arg cache} must be created by {.fn forge_cache}.")
  }
  if (!identical(cache$owner, Sys.getpid())) {
    cli::cli_abort("This cache belongs to a different R session.")
  }
  if (cache$busy) {
    cli::cli_abort("This cache is already in use.")
  }
}

#' @export
print.glysmith_cache <- function(x, ...) {
  cat(sprintf("<glysmith_cache> %d stored results\n", length(x$entries)))
  invisible(x)
}

# Match a node only after matching its parent. A miss invalidates the
# entire subtree, even when the new output happens to equal the old one.
.cache_lookup <- function(cache, nodes, exp, group_col) {
  results <- list(root = list(output = list(exp = exp)))
  if (is.null(cache)) {
    return(results)
  }

  # A serialized delayed assay can describe a file without its contents.
  assays <- SummarizedExperiment::assays(exp, withDimnames = FALSE)
  if (!all(vapply(assays, is.matrix, logical(1)))) {
    return(results)
  }
  results$root$key <- rlang::hash(list(exp, group_col, RNGkind()))
  if (!length(cache$entries) || !identical(cache$root, results$root$key)) {
    return(results)
  }

  for (node in nodes) {
    parent <- results[[node$parent]]
    if (is.null(parent$key)) {
      next
    }
    key <- .cache_key(node$step, parent)
    if (!is.null(key)) results[[node$id]] <- cache$entries[[key]]
  }
  results
}

# Replace the previous run as a unit. Interrupted runs leave it intact,
# and obsolete branches cannot accumulate as the blueprint is edited.
.cache_save <- function(cache, results) {
  entries <- list()
  for (res in results[names(results) != "root"]) {
    if (!is.null(res$key)) entries[[res$key]] <- res
  }
  cache$root <- results$root$key
  cache$entries <- entries
}
