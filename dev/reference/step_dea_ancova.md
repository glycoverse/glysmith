# Differential analysis using ANCOVA

Fit
[`glystats::gly_ancova()`](https://glycoverse.github.io/glystats/reference/gly_ancova.html)
to the incoming experiment. Connect
[`step_filter_sig_vars()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_sig_vars.md)
to select variables or attach a compatible plot.

## Usage

``` r
step_dea_ancova(
  .upstream = NULL,
  ...,
  p_adj_method = "BH",
  filter_p_adj_cutoff = 0.05,
  filter_p_val_cutoff = NULL,
  filter_fc_cutoff = NULL,
  filter_on = "main_test",
  filter_comparison = NULL,
  group_col = "group",
  add_info = TRUE,
  log_transform = NULL,
  covariate_cols = NULL,
  contrasts = NULL,
  subset = NULL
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

- p_adj_method:

  A character string specifying the method to adjust p-values. See
  `p.adjust.methods` for available methods. Default is "BH". If NULL, no
  adjustment is performed.

- filter_p_adj_cutoff, filter_p_val_cutoff, filter_fc_cutoff:

  Default adjusted p-value, raw p-value and fold-change cutoffs for
  downstream filters.

- filter_on:

  Default test to select in a downstream filter, either `"main_test"` or
  `"post_hoc_test"`.

- filter_comparison:

  Default comparison for the post-hoc filter.

- group_col:

  A character string specifying the column name of the grouping variable
  in the sample information. Default is `"group"`.

- add_info:

  A logical value. If TRUE (default), variable information from the
  experiment will be added to the result tibble. If FALSE, only the
  statistical results are returned.

- log_transform:

  `NULL` (default) uses `metadata(exp)$scale` to avoid logging data
  twice. `TRUE` requests the method's log transformation for raw data;
  if the input is already on `"log"`, `"log2"`, `"log10"`, or `"logx"`,
  it warns and uses the supplied values unchanged. `FALSE` always uses
  the supplied values unchanged. This argument must be named when it
  follows `...`.

- covariate_cols:

  A character vector specifying column names in sample information to
  include as covariates. At least one covariate must be provided.

- contrasts:

  Optional character vector selecting post-hoc comparisons to report,
  e.g. `"H_vs_C"` compares C to reference H. The form `"H-C"` is also
  accepted when group names contain no hyphens. The omnibus test uses
  all groups, and post-hoc p-values retain the all-pairs adjustment. Raw
  post-hoc results contain all comparisons. By default all pairs are
  reported. A named list is passed to
  [`stats::aov()`](https://rdrr.io/r/stats/aov.html) for factor contrast
  coding.

- subset:

  Optional logical or integer index selecting samples in input order.
  Selection precedes subject matching, model fitting, post-hoc tests,
  and effect-size and fold-change calculations.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(
  step_dea_ancova(covariate_cols = c("age", "sex")) |>
  step_filter_sig_vars()
)
#> Blueprint (root accepts exp)
#> └─ node_1  step_dea_ancova(covariate_cols = c("age", "sex")) (omnibus)
#>   └─ node_2  step_filter_sig_vars() (filtered_exp)
```
