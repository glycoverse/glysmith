# Aggregate glycoproteomic measurements into a pseudo-glycome

Return a GlycomicSE for an entire glycoproteomic experiment or a single
site.
[`glyexp::as_pseudo_glycome()`](https://glycoverse.github.io/glyexp/reference/as_pseudo_glycome.html)
groups by structure when available and by composition otherwise.
Peptide-specific ionization affects the estimates. The `pseudo_glycome`
table contains the aggregated abundances.

## Usage

``` r
step_pseudo_glycome(
  .upstream = NULL,
  ...,
  aggr_method = c("sum", "mean", "median"),
  glycosite = NULL
)
```

## Arguments

- .upstream:

  The route supplying input to this step, usually passed by `|>`. Omit
  it for the first step of a route. At the top level this step receives
  the experiment supplied to
  [`forge_analysis()`](https://glycoverse.github.io/glysmith/dev/reference/forge_analysis.md).
  In a
  [`fork()`](https://glycoverse.github.io/glysmith/dev/reference/fork.md)
  or [`br()`](https://glycoverse.github.io/glysmith/dev/reference/br.md)
  branch it receives the output of the branch's upstream route.

- ...:

  Must be empty. Supply analysis options by their exact names.

- aggr_method:

  Aggregation method to use. One of "sum", "mean", or "median". Default
  is "sum". Note that glycopeptides can have different ionization
  efficiencies, so none of these methods are technically rigorous.

- glycosite:

  A named list specifying one glycosite for a
  [`GlycoproteomicSE()`](https://glycoverse.github.io/glyexp/reference/GlycoproteomicSE.html),
  with scalar `protein` and `protein_site` values. Defaults to `NULL`,
  which includes all glycosites.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_pseudo_glycome(aggr_method = "sum") |> step_pca())
#> Blueprint (root accepts exp)
#> └─ node_1  step_pseudo_glycome(aggr_method = "sum") (exp)
#>   └─ node_2  step_pca() (terminal)
```
