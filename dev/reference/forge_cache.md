# Reuse unchanged steps across blueprint runs

Pass the same cache to successive
[`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md)
calls when editing a blueprint. Each cache holds successful results from
the last completed call in memory. Use one cache per analysis in the
current R session.

## Usage

``` r
forge_cache()

clear_cache(cache)
```

## Arguments

- cache:

  A cache returned by `forge_cache()`.

## Value

`forge_cache()` returns a `glysmith_cache` object. `clear_cache()`
empties it and returns `NULL` invisibly.

## Details

Changing the experiment or `group_col` invalidates the whole analysis.
Changing a step's settings, including its seed, invalidates that step
and its descendants. Route names and node numbers can change between
runs. A cache hit reuses the full result, including plots, reports and
logs. Check `result$meta$nodes[[id]]$cached` to see which steps were
reused.

The cache supports experiments with in-memory matrix assays. It checks
the contents of the protein file used by
[`step_adjust_protein()`](https://glycoverse.github.io/glysmith/dev/reference/step_adjust_protein.md).
Enrichment, logo plots, t-SNE, UMAP, PLS-DA and OPLS-DA run again on
each call. Steps with untracked settings, such as a custom function in a
filter, and their descendants also run again. For filters, prefer simple
comparisons and inject external values with `!!`.

Clear the cache after changing global options or other external
resources that affect your analysis. Clearing it releases its references
to the previous results. Results you have saved separately remain
available.

## Examples

``` r
cache <- forge_cache()
exp <- glyexp::real_experiment2
first <- blueprint(step_filter_col(NULL, group == "H"))
second <- blueprint(first |> step_filter_row(!is.na(glycan_structure)))
a <- forge_analysis(exp, first, cache = cache)
b <- forge_analysis(exp, second, cache = cache)
b$meta$nodes$node_1$cached
#> [1] TRUE
clear_cache(cache)
```
