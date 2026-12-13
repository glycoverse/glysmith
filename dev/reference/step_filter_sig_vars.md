# Filter the experiment used for a differential fit

In a connected blueprint, attach this step to a differential analysis.
Multiple filters can consume one fit with different cutoffs. A
successful filter can return an experiment with zero rows.

## Usage

``` r
step_filter_sig_vars(
  .upstream = NULL,
  ...,
  p_adj_cutoff = 0.05,
  p_val_cutoff = NULL,
  fc_cutoff = NULL,
  on = "main_test",
  comparison = NULL,
  term = NULL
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

- p_adj_cutoff:

  The threshold for p-adjusted values. Default is 0.05.

- p_val_cutoff:

  The threshold for p-values. We don't recommend using this. Default is
  NULL. If you insist to use it, please set `p_adj_cutoff` to NULL.

- fc_cutoff:

  The threshold for fold changes. Only positive value is needed. For
  example, `2` means fold change \> 2 or \< 1/2. Explicit `NULL`
  disables fold-change filtering for every scale. When omitted, the
  default is `2` for glycoproteomics comparisons with available fold
  changes and `NULL` otherwise. When `metadata(exp)$exp_type` is absent,
  the `GlycoproteomicSE` class identifies glycoproteomics input. For
  `"logx"` results, a non-`NULL` cutoff warns and is ignored because
  original-abundance fold changes are unavailable; filtering uses only
  the selected significance cutoff. Raw-scale
  [`gly_limma()`](https://glycoverse.github.io/glystats/reference/gly_limma.html)
  results and other
  [`gly_linear_model()`](https://glycoverse.github.io/glystats/reference/gly_linear_model.html)
  results reject non-`NULL` cutoffs.

- on:

  (For
  [`gly_anova()`](https://glycoverse.github.io/glystats/reference/gly_anova.html)
  and
  [`gly_kruskal()`](https://glycoverse.github.io/glystats/reference/gly_kruskal.html)
  results only) "main_test" or "post_hoc_test". Should the filter be
  applied on the main test results or the post-hoc test results? Default
  is "main_test". If "post_hoc_test", please set a `comparison` value.

- comparison:

  (For
  [`gly_anova()`](https://glycoverse.github.io/glystats/reference/gly_anova.html),
  [`gly_kruskal()`](https://glycoverse.github.io/glystats/reference/gly_kruskal.html),
  and
  [`gly_limma()`](https://glycoverse.github.io/glystats/reference/gly_limma.html)
  results only) Specifies which comparison to filter on. A string with
  the format "group1_vs_group2". For
  [`gly_anova()`](https://glycoverse.github.io/glystats/reference/gly_anova.html)
  and
  [`gly_kruskal()`](https://glycoverse.github.io/glystats/reference/gly_kruskal.html)
  results, `comparison` is only used when `on` is "post_hoc_test". If
  not provided, filtering will be performed on the main test results for
  [`gly_anova()`](https://glycoverse.github.io/glystats/reference/gly_anova.html)
  and
  [`gly_kruskal()`](https://glycoverse.github.io/glystats/reference/gly_kruskal.html),
  and variables will be kept if they are significant in any comparison
  for
  [`gly_limma()`](https://glycoverse.github.io/glystats/reference/gly_limma.html).

- term:

  (For
  [`gly_linear_model()`](https://glycoverse.github.io/glystats/reference/gly_linear_model.html)
  results only) A coefficient or contrast name to filter on. If `NULL`,
  variables significant for any reported term are retained.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_dea_anova() |> step_filter_sig_vars())
#> Blueprint (root accepts exp)
#> └─ node_1  step_dea_anova() (omnibus)
#>   └─ node_2  step_filter_sig_vars() (filtered_exp)
```
