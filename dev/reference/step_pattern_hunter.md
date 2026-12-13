# Find abundance profiles that follow a group template

Correlate each feature with a numeric score assigned to each sample by
group. The `pattern_hunter` table includes correlations in both
directions. The `pattern_trends` plot compares group means on the input
scale in the order of the template names. It shows the strongest
absolute correlations.

## Usage

``` r
step_pattern_hunter(
  .upstream = NULL,
  ...,
  template = NULL,
  group_col = "group",
  method = "pearson",
  p_adj_method = "BH",
  add_info = TRUE,
  log_transform = NULL,
  n_top = 9L,
  plot_width = 8,
  plot_height = 6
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

- template:

  A named numeric vector with one finite score for each observed group
  in `group_col`. Names must match the group labels exactly. Groups may
  share a score. At least two distinct scores are required.

- group_col:

  Name of the sample metadata column containing the group labels. Each
  sample must have a non-missing, non-empty label.

- method:

  Correlation coefficient, one of `"pearson"` (default), `"spearman"`,
  or `"kendall"`.

- p_adj_method:

  A character string specifying the method to adjust p-values. See
  `p.adjust.methods` for available methods. Default is "BH". If NULL, no
  adjustment is performed.

- add_info:

  Whether to include variable annotations in the tidy result.

- log_transform:

  `NULL` (default) uses `metadata(exp)$scale` to avoid logging data
  twice. `TRUE` requests the method's log transformation for raw data;
  if the input is already on `"log"`, `"log2"`, `"log10"`, or `"logx"`,
  it warns and uses the supplied values unchanged. `FALSE` always uses
  the supplied values unchanged. This argument must be named when it
  follows `...`.

- n_top:

  Number of trends to show. Set to zero to omit the plot.

- plot_width, plot_height:

  Plot dimensions in inches.

## Value

A `glysmith_step` when `.upstream` is `NULL`, or a route with this step
connected to its upstream.

## Examples

``` r
blueprint(step_pattern_hunter(template = c(A = 0, B = 1, C = 2)) |>
  step_filter_pattern(cor_cutoff = 0.7) |> step_heatmap())
#> Blueprint (root accepts exp)
#> └─ node_1  step_pattern_hunter(template = c(A = 0, B = 1, C = 2)) (pattern)
#>   └─ node_2  step_filter_pattern(cor_cutoff = 0.7) (filtered_exp)
#>     └─ node_3  step_heatmap() (terminal)
```
