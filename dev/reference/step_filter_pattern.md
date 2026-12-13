# Select features by template correlation

Return the original experiment restricted to passing rows. Missing
correlations and missing requested p-values are excluded.

## Usage

``` r
step_filter_pattern(
  .upstream = NULL,
  ...,
  cor_cutoff = 0.7,
  direction = c("both", "positive", "negative"),
  p_adj_cutoff = 0.05,
  p_val_cutoff = NULL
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

- cor_cutoff:

  Minimum absolute correlation, from 0 to 1.

- direction:

  Keep either sign, only positive or only negative correlations.

- p_adj_cutoff, p_val_cutoff:

  Maximum adjusted or raw p-value. Set either cutoff to `NULL` to
  disable it.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_pattern_hunter(template = c(H = 0, C = 1)) |>
  step_filter_pattern(direction = "negative"))
#> Blueprint (root accepts exp)
#> └─ node_1  step_pattern_hunter(template = c(H = 0, C = 1)) (pattern)
#>   └─ node_2  step_filter_pattern(direction = "negative") (filtered_exp)
```
