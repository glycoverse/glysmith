# Normalize sample abundances

Use
[`glyclean::auto_normalize()`](https://glycoverse.github.io/glyclean/reference/auto_normalize.html)
or select a `normalize_*` function by its suffix. The step updates the
active experiment (`exp`). Each cleaning step saves its input with its
node ID and the suffix `__raw_exp`.

## Usage

``` r
step_normalize(
  .upstream = NULL,
  ...,
  method = c("auto", "median", "median_abs", "median_quotient", "total_area", "quantile",
    "loessf", "loesscyc", "rlr", "rlrma", "rlrmacyc", "vsn"),
  by = NULL,
  n_iter = 3,
  seed = 123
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

- method:

  Use `"auto"` to choose by experiment type, or select `"median"`,
  `"median_abs"`, `"median_quotient"`, `"total_area"`, `"quantile"`,
  `"loessf"`, `"loesscyc"`, `"rlr"`, `"rlrma"`, `"rlrmacyc"` or `"vsn"`.

- by:

  Grouping column or vector for median quotient, quantile, loess, robust
  regression and VSN normalization.

- n_iter:

  Number of cycles for `rlrmacyc`.

- seed:

  Random seed for VSN.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(
  step_normalize(method = "median_quotient", by = "group") |>
  step_pca()
)
#> Blueprint (root accepts exp)
#> └─ node_1  step_normalize(method = "median_quotient", by = "group") (exp)
#>   └─ node_2  step_pca() (terminal)
```
