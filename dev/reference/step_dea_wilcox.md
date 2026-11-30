# Differential analysis using the Wilcoxon test

Fit
[`glystats::gly_wilcox()`](https://glycoverse.github.io/glystats/reference/gly_wilcox.html)
to the incoming experiment. Connect
[`step_filter_sig_vars()`](https://glycoverse.github.io/glysmith/dev/reference/step_filter_sig_vars.md)
to select variables or attach a compatible plot.

## Usage

``` r
step_dea_wilcox(
  .upstream = NULL,
  ...,
  p_adj_method = "BH",
  ref_group = NULL,
  filter_p_adj_cutoff = 0.05,
  filter_p_val_cutoff = NULL,
  filter_fc_cutoff = NULL,
  group_col = "group",
  add_info = TRUE,
  log_transform = NULL,
  subject_col = NULL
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

- ref_group:

  A character string specifying the reference group. If NULL (default),
  the first level of the group factor is used as the reference.

- filter_p_adj_cutoff, filter_p_val_cutoff, filter_fc_cutoff:

  Default adjusted p-value, raw p-value and fold-change cutoffs for
  downstream filters.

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

- subject_col:

  An optional character string naming the subject identifier column in
  sample information. When supplied, samples are matched by subject and
  a paired Wilcoxon signed-rank test is performed.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(
  step_dea_wilcox() |>
  step_filter_sig_vars()
)
#> Blueprint (root accepts exp)
#> └─ node_1  step_dea_wilcox() (contrast)
#>   └─ node_2  step_filter_sig_vars() (filtered_exp)
```
