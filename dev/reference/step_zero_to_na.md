# Convert zero abundances to missing values

Apply
[`glyclean::zero_to_na()`](https://glycoverse.github.io/glyclean/reference/zero_to_na.html)
to the active experiment before filtering or imputing measurements
encoded as zero.

## Usage

``` r
step_zero_to_na(.upstream = NULL, ...)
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

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(
  step_zero_to_na() |>
  step_remove(method = "rare") |>
  step_impute(method = "min_prob")
)
#> Blueprint (root accepts exp)
#> └─ node_1  step_zero_to_na() (exp)
#>   └─ node_2  step_remove(method = "rare") (exp)
#>     └─ node_3  step_impute(method = "min_prob") (exp)
```
