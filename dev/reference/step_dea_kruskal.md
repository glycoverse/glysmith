# Differential analysis using the Kruskal-Wallis test

Fit
[`glystats::gly_kruskal()`](https://glycoverse.github.io/glystats/reference/gly_kruskal.html)
to the incoming experiment. Connect
[`step_filter_sig_vars()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_sig_vars.md)
to select variables or attach a compatible plot.

## Usage

``` r
step_dea_kruskal(
  .upstream = NULL,
  p_adj_method = "BH",
  filter_p_adj_cutoff = 0.05,
  filter_p_val_cutoff = NULL,
  filter_fc_cutoff = NULL,
  filter_on = "main_test",
  filter_comparison = NULL,
  ...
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

- ...:

  Additional arguments passed to
  [`glystats::gly_kruskal()`](https://glycoverse.github.io/glystats/reference/gly_kruskal.html).

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(
  step_dea_kruskal() |>
  step_filter_sig_vars()
)
#> Blueprint (root accepts exp)
#> └─ node_1  step_dea_kruskal() (omnibus)
#>   └─ node_2  step_filter_sig_vars() (filtered_exp)
```
