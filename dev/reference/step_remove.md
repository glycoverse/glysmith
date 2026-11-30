# Filter features by abundance or missingness

Use
[`glyclean::auto_remove()`](https://glycoverse.github.io/glyclean/reference/auto_remove.html)
or select a `remove_*` function by its suffix. Chain filters in the
order in which their criteria should apply.

## Usage

``` r
step_remove(
  .upstream = NULL,
  ...,
  method = c("auto", "rare", "constant", "low_var", "low_cv", "low_expr"),
  preset = "discovery",
  group_col = "group",
  prop = NULL,
  n = NULL,
  by = NULL,
  strict = FALSE,
  min_n = NULL,
  var_cutoff = 0,
  cv_cutoff = 0,
  percentile = 0.05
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

  Filtering method. Use `"auto"` for a preset, `"rare"` for missingness,
  `"constant"` for invariant features, or `"low_var"`, `"low_cv"` and
  `"low_expr"` for variance, coefficient of variation and abundance
  thresholds.

- preset:

  Removal preset for automatic filtering.

- group_col:

  Grouping column for automatic filtering.

- prop, n, min_n:

  Missing proportion, missing count or minimum observed count for
  `rare`.

- by, strict:

  Group assignments and whether any group can trigger removal for manual
  filters.

- var_cutoff:

  Variance cutoff for `low_var`.

- cv_cutoff:

  Coefficient of variation cutoff for `low_cv`.

- percentile:

  Expression percentile for `low_expr`.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(
  step_remove(method = "rare", prop = 0.4) |>
  step_remove(method = "constant")
)
#> Blueprint (root accepts exp)
#> └─ node_1  step_remove(method = "rare", prop = 0.4) (exp)
#>   └─ node_2  step_remove(method = "constant") (exp)
```
