# Retain selected clusters or map units

Filter the original rows or columns along the fitted axis, keeping input
order. Profiles without assignments are excluded.

## Usage

``` r
step_filter_cluster(.upstream = NULL, ..., clusters = 1L, k = NULL)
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

- clusters:

  Positive integer cluster or map-unit identifiers.

- k:

  Hierarchical tree cut, required if several cuts were fitted.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_hclust(k_values = 3) |> step_filter_cluster(clusters = 2))
#> Blueprint (root accepts exp)
#> └─ node_1  step_hclust(k_values = 3) (cluster)
#>   └─ node_2  step_filter_cluster(clusters = 2) (exp)
```
